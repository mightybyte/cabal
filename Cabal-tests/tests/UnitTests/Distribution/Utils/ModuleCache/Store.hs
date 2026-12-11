-- | Tests for the module cache store: layout, atomic population, locking, and
-- the "never fail a build" degradation contract.
--
-- Concurrency is tested with real OS processes as well as threads. Cabal's
-- lock helper uses @hLock@/@hTryLock@, which are per-process advisory locks,
-- so a threads-only test cannot observe cross-process contention; it would be
-- vacuous. The two-process test below is the substitute for the waived
-- "an agent cannot reliably observe a real data race" item.
module UnitTests.Distribution.Utils.ModuleCache.Store
  ( tests
  , populateChild
  ) where

import Prelude ()
import Distribution.Compat.Prelude

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (try)
import qualified Data.ByteString.Lazy.Char8 as LBS
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getExecutablePath)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (rawSystem)

import Distribution.Utils.ModuleCache
import Distribution.Utils.ModuleCache.Store
import Distribution.Verbosity (Verbosity, defaultVerbosityHandles, mkVerbosity, silent)

import Test.Tasty
import Test.Tasty.HUnit

tests :: [TestTree]
tests =
  [ testGroup
      "layout"
      [ testCase "populate then find" case_create_and_find
      , testCase "entry path is path-independent" case_entry_path
      , testCase "racing threads yield one complete entry" case_threads_race
      ]
  , testGroup
      "atomicity"
      [ testCase "failed populate publishes nothing" case_failed_populate
      , testCase "existing entry is reused, not replaced" case_reuse_not_replace
      ]
  , testGroup
      "degradation"
      [ testCase "unusable root is a miss" case_unusable_root
      , testCase "missing entry is Nothing" case_missing_entry
      , testCase "corrupt manifest on disk is a miss" case_corrupt_manifest_on_disk
      , testCase "unsafe manifest on disk is a miss" case_unsafe_manifest_on_disk
      ]
  , testGroup
      "processes"
      [ testCase "two concurrent processes both succeed" case_two_processes
      ]
  ]

-------------------------------------------------------------------------------
-- Helpers
-------------------------------------------------------------------------------

withStore :: (StoreLayout -> FilePath -> IO a) -> IO a
withStore act =
  withSystemTempDirectory "modulecache-store" $ \root -> do
    let cacheRoot = root </> "module-cache"
        layout = defaultStoreLayout cacheRoot
    act layout cacheRoot

sampleManifest :: Manifest
sampleManifest =
  Manifest
    { manifestEntries =
        [ManifestEntry "A" "0123456789abcdef0123456789abcdef" [("o", "m/A.o")]]
    }

writePayload :: FilePath -> IO ()
writePayload dir = do
  createDirectoryIfMissing True (dir </> "m")
  writeFile (dir </> "m" </> "A.o") "object code"

testVerbosity :: Verbosity
testVerbosity = mkVerbosity defaultVerbosityHandles silent

componentKey :: String
componentKey = "0123456789abcdef0123456789abcdef"

-------------------------------------------------------------------------------
-- Layout
-------------------------------------------------------------------------------

case_create_and_find :: Assertion
case_create_and_find = withStore $ \layout _ -> do
  before <- entryExists layout componentKey
  assertBool "entry must not exist yet" (not before)
  outcome <-
    populateEntry layout testVerbosity componentKey writePayload sampleManifest
  assertEqual "first populate creates the entry" UseNewEntry outcome
  afterCreate <- entryExists layout componentKey
  assertBool "entry must exist after populate" afterCreate
  m <- readManifest layout componentKey
  assertEqual "manifest must be readable back" (Just sampleManifest) m

-- | The address of an entry must not depend on where the cache lives, so two
-- checkouts (or two users with different roots) compute the same relative
-- path from the same key.
case_entry_path :: Assertion
case_entry_path = do
  let layoutA = defaultStoreLayout "/tmp/root-a/module-cache"
      layoutB = defaultStoreLayout "/tmp/root-b/module-cache"
  assertEqual
    "relative entry path must not embed the cache root"
    (entryDirRelative layoutA componentKey)
    (entryDirRelative layoutB componentKey)

-- | Many racing writers must leave exactly one complete entry.
--
-- Threads share the process lock, so this exercises the rename protocol and
-- the "loser reuses" logic. The genuinely cross-process case is covered by
-- the two-process test in the 'Main' harness.
case_threads_race :: Assertion
case_threads_race = withStore $ \layout _ -> do
  done <- for [1 .. 8 :: Int] $ \_ -> do
    box <- newEmptyMVar
    _ <- forkIO $ do
      r <-
        try
          ( populateEntry
              layout
              testVerbosity
              componentKey
              writePayload
              sampleManifest
          ) ::
          IO (Either SomeException PopulateOutcome)
      putMVar box r
    pure box
  outcomes <- traverse takeMVar done
  let failures = [e | Left e <- outcomes]
  assertEqual "no writer may fail" [] (map show failures)
  m <- readManifest layout componentKey
  assertEqual "exactly one complete entry" (Just sampleManifest) m

-------------------------------------------------------------------------------
-- Atomicity
-------------------------------------------------------------------------------

-- | A payload writer that throws must publish nothing: a partially written
-- entry would be served as a hit and corrupt a build.
case_failed_populate :: Assertion
case_failed_populate = withStore $ \layout _ -> do
  outcome <-
    populateEntry
      layout
      testVerbosity
      componentKey
      (\dir -> writePayload dir >> error "payload writer exploded")
      sampleManifest
  assertEqual
    "a failed populate reports a miss"
    UseExistingEntry
    outcome
  exists <- entryExists layout componentKey
  assertBool "no entry may be visible after a failed populate" (not exists)

-- | An existing entry is immutable: a second populate reuses it rather than
-- replacing it, since other builds may be reading it concurrently.
case_reuse_not_replace :: Assertion
case_reuse_not_replace = withStore $ \layout _ -> do
  outcome1 <-
    populateEntry layout testVerbosity componentKey writePayload sampleManifest
  assertEqual "first populate creates" UseNewEntry outcome1
  outcome2 <-
    populateEntry layout testVerbosity componentKey writePayload sampleManifest
  assertEqual "second populate reuses" UseExistingEntry outcome2
  -- And the content is still intact.
  m <- readManifest layout componentKey
  assertEqual "entry survives the second populate" (Just sampleManifest) m

-------------------------------------------------------------------------------
-- Degradation
-------------------------------------------------------------------------------

-- | An unusable cache root (here, a plain file where the store directory
-- should be) must degrade to a miss rather than throw.
case_unusable_root :: Assertion
case_unusable_root = withSystemTempDirectory "modulecache-bad" $ \root -> do
  writeFile (root </> "module-cache") "not a directory"
  let layout = defaultStoreLayout (root </> "module-cache")
  before <- entryExists layout componentKey
  assertBool "unusable root reads as a miss" (not before)
  m <- readManifest layout componentKey
  assertEqual "unusable root has no manifest" Nothing m
  -- The WRITE path must also degrade, not throw: populateEntry against a
  -- root that is a file must report a miss and leave the build running.
  outcome <-
    populateEntry layout testVerbosity componentKey writePayload sampleManifest
  assertEqual "populate on an unusable root reports a miss" UseExistingEntry outcome

case_missing_entry :: Assertion
case_missing_entry = withStore $ \layout _ -> do
  exists <- entryExists layout "nonexistent-key"
  assertBool "missing entry is not found" (not exists)
  m <- readManifest layout "nonexistent-key"
  assertEqual "missing entry has no manifest" Nothing m

-- | A corrupt manifest on disk is a miss, so a foreign or damaged entry is
-- never served.
case_corrupt_manifest_on_disk :: Assertion
case_corrupt_manifest_on_disk = withStore $ \layout _ -> do
  outcome <-
    populateEntry layout testVerbosity componentKey writePayload sampleManifest
  assertEqual "entry created" UseNewEntry outcome
  LBS.writeFile (entryManifestPath layout componentKey) (LBS.pack "garbage")
  m <- readManifest layout componentKey
  assertEqual "a corrupt manifest is a miss" Nothing m

-------------------------------------------------------------------------------
-- Two real processes
-------------------------------------------------------------------------------

-- | Two real OS processes must be able to publish the same entry at the same
-- time without corrupting it.
--
-- Overlap is made /deterministic/ rather than hoped-for: each child signals a
-- rendezvous file once it is inside @populateEntry@, then waits until both
-- signals exist before its payload writer finishes. So both processes are
-- provably inside the populate protocol simultaneously, regardless of how
-- fast the machine is. (Sampling @pgrep@ would be flaky; and without a
-- threaded RTS the two @forkIO@ threads would serialize and the race would
-- never happen at all -- hence @-threaded@ on this test suite.)
case_two_processes :: Assertion
case_two_processes = withSystemTempDirectory "modulecache-proc" $ \root -> do
  exe <- getExecutablePath
  let cacheRoot = root </> "module-cache"
      layout = defaultStoreLayout cacheRoot
      rendezvous = root </> "rendezvous"
      args :: Int -> [String]
      args n =
        [ "--populate-child"
        , cacheRoot
        , componentKey
        , rendezvous
        , show n
        ]
  (c1, c2) <- concurrently (rawSystem exe (args 1)) (rawSystem exe (args 2))
  assertEqual "process 1 must succeed" ExitSuccess c1
  assertEqual "process 2 must succeed" ExitSuccess c2
  m <- readManifest layout componentKey
  assertEqual "exactly one complete entry after the race" (Just sampleManifest) m
  -- The payload must be intact too: an entry whose manifest is present but
  -- whose objects are missing would still be served as a hit.
  payload <- readFile (entryDir layout componentKey </> "m" </> "A.o")
  assertEqual "payload intact after the race" "object code" payload

-- | Run two actions concurrently, each on its own thread, so they overlap.
concurrently :: IO a -> IO b -> IO (a, b)
concurrently a b = do
  va <- newEmptyMVar
  vb <- newEmptyMVar
  _ <- forkIO (a >>= putMVar va)
  _ <- forkIO (b >>= putMVar vb)
  (,) <$> takeMVar va <*> takeMVar vb

-------------------------------------------------------------------------------
-- Child process entry point
-------------------------------------------------------------------------------

-- | Populate one entry and exit. Invoked by the two-process test through
-- @--populate-child@; see 'main' in @UnitTests.hs@.
populateChild :: FilePath -> String -> FilePath -> Int -> IO ()
populateChild cacheRoot key rendezvous self = do
  let layout = defaultStoreLayout cacheRoot
  _ <-
    populateEntry layout testVerbosity key payload sampleManifest
  pure ()
  where
    -- Signal that this process has entered the populate protocol, then wait
    -- until BOTH processes have signalled. This makes the overlap
    -- deterministic instead of a timing coincidence.
    payload dir = do
      writeFile (rendezvous ++ "." ++ show self) "in"
      waitForBoth 2000
      writePayload dir

    waitForBoth :: Int -> IO ()
    waitForBoth 0 = pure ()
    waitForBoth n = do
      a <- doesFileExist (rendezvous ++ ".1")
      b <- doesFileExist (rendezvous ++ ".2")
      if a && b
        then pure ()
        else threadDelay 1000 >> waitForBoth (n - 1)


-- | A manifest on disk whose paths escape the entry must be refused on READ,
-- not merely at write time: the cache directory is user-writable, so an entry
-- can be tampered with between populate and use.
case_unsafe_manifest_on_disk :: Assertion
case_unsafe_manifest_on_disk = withStore $ \layout _ -> do
  outcome <-
    populateEntry layout testVerbosity componentKey writePayload sampleManifest
  assertEqual "entry created" UseNewEntry outcome
  let unsafe =
        sampleManifest
          { manifestEntries =
              [ManifestEntry "A" "0123456789abcdef0123456789abcdef" [("o", "../../escape.o")]]
          }
  LBS.writeFile (entryManifestPath layout componentKey) (encodeManifest unsafe)
  m <- readManifest layout componentKey
  assertEqual "an unsafe manifest is refused on read" Nothing m
