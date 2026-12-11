{-# LANGUAGE RecordWildCards #-}

-- | On-disk storage for the cross-checkout module build cache.
--
-- == Concurrency protocol
--
-- Deliberately the same shape as @Distribution.Client.Store@, for the same
-- reasons, and with the same guarantees:
--
-- * An entry, once created, is /immutable/. That makes the read side trivial
--   and lock-free: if the entry directory exists, its content is complete.
--
-- * The write side therefore finishes by atomically @rename@-ing a fully
--   formed directory into place. Losing that race is not an error: the loser
--   discards its own copy and reuses the winner's entry.
--
-- * Writers serialise on a per-entry lock file between the "does it exist"
--   re-check and the rename.
--
--   Honest note on what the lock buys: correctness comes from the atomic
--   rename plus the catch-all around population, /not/ from the lock. If two
--   writers both reach the rename, one wins and the other's @renameDirectory@
--   fails (POSIX refuses to rename onto a non-empty directory); that failure
--   is caught and reported as @UseExistingEntry@, so the loser reuses the
--   winner's entry either way. Verified by mutation: with the lock removed,
--   the two-process test still passes. The lock is therefore an optimisation
--   and a clarity aid -- it avoids a wasted rename and a swallowed exception
--   on the common concurrent path -- not the safety mechanism. It is kept
--   because the alternative (relying on rename-failure semantics) is a
--   platform detail that is easy to get wrong and hard to test.
--
-- Note the lock is an OS advisory file lock (@hLock@/@hTryLock@), which is
-- /per process/. Two threads in one process share the holder, so in-process
-- concurrency is safe by the atomic rename alone; the cross-process case is
-- what the lock is for.
--
-- == Degradation
--
-- Nothing in this module may throw because the cache is unusable. A cache hit
-- is an optimisation; if the root is missing, read-only, or is not a
-- directory at all, reads report a miss and writes are skipped. The cache
-- never fails a build.
module Distribution.Utils.ModuleCache.Store
  ( -- * Layout
    StoreLayout (..)
  , defaultStoreLayout
  , entryDir
  , entryDirRelative
  , entryManifestPath
  , incomingDir

    -- * Reading
  , entryExists
  , readManifest

    -- * Writing
  , populateEntry
  , populateEntryWith
  , PopulateOutcome (..)
  ) where

import Prelude ()
import Distribution.Compat.Prelude

import Control.Exception (try)
import qualified Data.ByteString.Lazy as LBS
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , renameDirectory
  )
import System.FilePath ((</>))

import Distribution.Simple.Utils (withFileLock, withTempDirectory)
import Distribution.Utils.ModuleCache
import Distribution.Verbosity (Verbosity)

-- | Where the module cache lives.
newtype StoreLayout = StoreLayout
  { storeRoot :: FilePath
  -- ^ The cache root, e.g. @~/.local/state/cabal/module-cache@.
  }
  deriving (Eq, Show, Generic)

defaultStoreLayout :: FilePath -> StoreLayout
defaultStoreLayout = StoreLayout

-- | Directory of one component's cache entry.
--
-- The on-disk name is derived only from the key, so it never embeds the cache
-- root or a source path: two checkouts of one tree address the same entry.
entryDir :: StoreLayout -> String -> FilePath
entryDir StoreLayout{..} key = storeRoot </> key

-- | The entry's location relative to the store root. This is what must be
-- identical across checkouts, and what 'entryDir' is built from.
entryDirRelative :: StoreLayout -> String -> FilePath
entryDirRelative _layout key = key

entryManifestPath :: StoreLayout -> String -> FilePath
entryManifestPath layout key = entryDir layout key </> "manifest"

-- | Where partially-written entries live before being renamed into place.
incomingDir :: StoreLayout -> FilePath
incomingDir StoreLayout{..} = storeRoot </> "incoming"

-------------------------------------------------------------------------------
-- Reading
-------------------------------------------------------------------------------

-- | Is there a complete entry for this key?
--
-- An unusable root is a miss. We do not create anything on the read path.
entryExists :: StoreLayout -> String -> IO Bool
entryExists layout key = do
  r <- try (doesDirectoryExist (entryDir layout key))
  pure (either (\e -> const False (e :: IOException)) id r)

-- | Read an entry's manifest.
--
-- @Nothing@ covers every failure mode: no entry, unreadable manifest, a
-- manifest from another Cabal version, or a manifest whose paths would escape
-- the entry. Any of these is a miss; none may fail a build.
readManifest :: StoreLayout -> String -> IO (Maybe Manifest)
readManifest layout key = do
  let path = entryManifestPath layout key
  readable <- try (doesFileExist path)
  case readable of
    Left (_ :: IOException) -> pure Nothing
    Right False -> pure Nothing
    Right True -> do
      bytes <- try (LBS.readFile path)
      case bytes of
        Left (_ :: IOException) -> pure Nothing
        Right bs -> do
          decoded <- decodeManifest bs
          pure (decoded >>= validateManifest)

-------------------------------------------------------------------------------
-- Writing
-------------------------------------------------------------------------------

-- | Whether a populate created the entry or found one already present.
data PopulateOutcome
  = UseNewEntry
  | UseExistingEntry
  deriving (Eq, Show)

-- | Publish a cache entry.
--
-- @writePayload@ is handed a fresh directory and is expected to write the
-- entry's files there.
--
-- Protocol (see the module comment): write into a temp directory, take the
-- per-entry lock, re-check existence, then atomically rename. A writer that
-- finds the entry already present discards its own copy and reuses.
populateEntry
  :: StoreLayout
  -> Verbosity
  -- ^ verbosity, for the lock's wait message
  -> String
  -- ^ entry key
  -> (FilePath -> IO ())
  -- ^ payload writer, given a fresh directory to fill
  -> Manifest
  -> IO PopulateOutcome
populateEntry layout verbosity key writePayload manifest =
  -- Discard the writer's own manifest and publish the caller's.
  populateEntryWith layout verbosity key $ \tmpDir -> do
    writePayload tmpDir
    pure manifest

-- | Like 'populateEntry', but the payload writer /returns/ the manifest that
-- describes what it actually wrote.
--
-- This is the honest variant: the manifest is built from the files that
-- really landed in the temp directory, so a partially failed copy cannot
-- publish an entry promising artifacts it does not contain. The store writes
-- whatever manifest it is given, unmodified, as the last step before the
-- atomic rename.
populateEntryWith
  :: StoreLayout
  -> Verbosity
  -> String
  -> (FilePath -> IO Manifest)
  -> IO PopulateOutcome
populateEntryWith layout verbosity key writePayload = do
  result <-
    try $ do
      createDirectoryIfMissing True (incomingDir layout)
      withTempDirectory (incomingDir layout) "new" $ \tmpDir -> do
        manifest <- writePayload tmpDir
        -- The manifest is written last, inside the temp dir, so a truncated
        -- temp directory can never be mistaken for a complete entry.
        LBS.writeFile (tmpDir </> "manifest") (encodeManifest manifest)
        withFileLock verbosity (lockPath key) waitMsg $ do
          exists <- try (doesDirectoryExist finalDir)
          case exists of
            Right True -> pure UseExistingEntry
            Left (_ :: IOException) -> pure UseExistingEntry
            Right False -> do
              renameDirectory tmpDir finalDir
              pure UseNewEntry
  case result of
    Left (_ :: SomeException) -> pure UseExistingEntry
    Right outcome -> pure outcome
  where
    finalDir = entryDir layout key
    lockPath k = incomingDir layout </> (k ++ ".lock")
    waitMsg =
      "Waiting for file lock on module cache entry " ++ key

_oldPopulateEntry
  :: StoreLayout
  -> Verbosity
  -> String
  -> (FilePath -> IO ())
  -> Manifest
  -> IO PopulateOutcome
_oldPopulateEntry layout verbosity key writePayload manifest = do
  result <-
    try $ do
      createDirectoryIfMissing True (incomingDir layout)
      withTempDirectory (incomingDir layout) "new" $ \tmpDir -> do
        writePayload tmpDir
        -- The manifest is written last, inside the temp dir, so a truncated
        -- temp directory can never be mistaken for a complete entry.
        LBS.writeFile (tmpDir </> "manifest") (encodeManifest manifest)
        withFileLock verbosity (lockPath key) waitMsg $ do
          exists <- try (doesDirectoryExist finalDir)
          case exists of
            Right True -> pure UseExistingEntry
            -- An unreadable root cannot be used; treat it as losing the race
            -- so we do not publish into a broken store.
            Left (_ :: IOException) -> pure UseExistingEntry
            Right False -> do
              renameDirectory tmpDir finalDir
              pure UseNewEntry
  case result of
    Left (_ :: SomeException) -> pure UseExistingEntry
    Right outcome -> pure outcome
  where
    finalDir = entryDir layout key
    lockPath k = incomingDir layout </> (k ++ ".lock")
    waitMsg =
      "Waiting for file lock on module cache entry " ++ key

-- The lock file is intentionally left in place after use: removing it would
-- reintroduce the classic open/remove race where two processes end up holding
-- locks on different inodes. @incoming/@ is not read by any lookup path.
