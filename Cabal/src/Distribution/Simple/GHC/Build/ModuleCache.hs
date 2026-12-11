{-# LANGUAGE RecordWildCards #-}

-- | Materialising cached module artifacts into a component's build directory,
-- just before GHC is invoked.
--
-- == Why this is a "populate then let GHC decide" cache
--
-- Cabal does not compile modules individually: 'buildHaskellModules' invokes
-- GHC once per build way in @--make@ mode with /all/ of a component's modules,
-- and GHC's own recompilation checker decides what to rebuild. So this module
-- never tries to replace the compiler driver. It only puts correct files on
-- disk, in the right mtime order, before GHC runs. GHC then skips whatever it
-- finds valid.
--
-- That is also why a wrong cache key cannot corrupt a build: GHC's @.hi@
-- interface fingerprints are an independent check, so a stale artifact is
-- simply recompiled. A too-narrow key costs time, never correctness.
--
-- == The mtime step
--
-- Restored artifacts carry the timestamps they had in the checkout they were
-- produced in, which are almost always older than the @autogen@ files Cabal
-- has just written (in particular @cabal_macros.h@). GHC's checker is
-- mtime-based, so without intervention every restored object looks stale and
-- the cache never hits. We therefore set the mtime of each restored file to
-- \"now\", after those autogen files were written. This is the single most
-- load-bearing step in the feature.
--
-- == Exclusions
--
-- Components the cache cannot vouch for are skipped entirely; see
-- 'exclusionReason'. The bar is constraint 1 of the requirements: never a
-- wrong build.
module Distribution.Simple.GHC.Build.ModuleCache
  ( -- * Flags
    ModuleCacheFlags (..)
  , defaultModuleCacheFlags

    -- * Keys
  , ModuleKeyContext (..)
  , moduleKeyFor

    -- * Restoring
  , RestoreResult (..)
  , restoreModules

    -- * Exclusions
  , ExclusionReason (..)
  , exclusionReason
  , preprocessedSourceExcluded
  ) where

import Prelude ()
import Control.Exception (try)
import Distribution.Compat.Prelude

import qualified Data.ByteString as BS
import Distribution.ModuleName (ModuleName)
import qualified Distribution.ModuleName as ModuleName
import Distribution.PackageDescription (BuildInfo)
import qualified Distribution.PackageDescription as PD
import Distribution.Simple.Utils (debug)
import Distribution.Utils.ModuleCache
import Distribution.Utils.ModuleCache.Store
import Distribution.Utils.Path hiding ((</>))
import Distribution.Verbosity (Verbosity)
import Distribution.Pretty (prettyShow)
import Language.Haskell.Extension (Extension (EnableExtension), KnownExtension (QuasiQuotes, TemplateHaskell))

import qualified Data.Text as Text
import Data.Time.Clock (getCurrentTime)
import System.Directory
  ( copyFileWithMetadata
  , createDirectoryIfMissing
  , doesFileExist
  , setModificationTime
  )
import System.FilePath (takeDirectory, takeExtension, (</>))

-- | How the module cache should behave for this invocation.
--
-- Not persisted in @setup-config@: it arrives through 'BuildFlags', which
-- cabal-install constructs per invocation.
data ModuleCacheFlags = ModuleCacheFlags
  { moduleCacheEnabled :: Bool
  , moduleCacheRoot :: FilePath
  -- ^ Resolved cache root.
  }
  deriving (Eq, Show, Read, Generic)

instance Binary ModuleCacheFlags
instance Structured ModuleCacheFlags

defaultModuleCacheFlags :: ModuleCacheFlags
defaultModuleCacheFlags = ModuleCacheFlags False ""

-------------------------------------------------------------------------------
-- Keys
-------------------------------------------------------------------------------

-- | The per-component inputs that every module's key depends on.
data ModuleKeyContext = ModuleKeyContext
  { mkcComponent :: String
  -- ^ Component identity, e.g. @p-1.0/lib:p@. Keeps a library and an
  -- executable containing a module of the same name apart.
  , mkcCompilerId :: String
  , mkcCompilerAbiTag :: String
  , mkcInstallDirs :: [(String, FilePath)]
  -- ^ Prefix and install subdirectories. These reach compiled output through
  -- the generated @Paths_@ module, which embeds them as absolute strings.
  , mkcOptions :: [String]
  , mkcDependencies :: [String]
  , mkcWays :: [WayTag]
  }

-- | Compute one module's cache key from its actual source bytes.
moduleKeyFor :: ModuleKeyContext -> ModuleName -> FilePath -> BS.ByteString -> String
moduleKeyFor ModuleKeyContext{..} m relSrc bytes =
  renderModuleKey $
    hashModule
      defaultModuleKeyInputs
        { mkiModuleName = prettyShow m
        , mkiSourceFile = makeSymbolicPath relSrc
        , mkiSourceBytes = bytes
        , mkiWays = mkcWays
        , mkiCompilerId = mkcCompilerId
        , mkiCompilerAbiTag = mkcCompilerAbiTag
        , mkiInstallDirs = mkcInstallDirs
        , mkiComponent = mkcComponent
        , mkiOptions = mkcOptions
        , mkiDependencies = mkcDependencies
        }

-------------------------------------------------------------------------------
-- Restoring
-------------------------------------------------------------------------------

newtype RestoreResult = RestoreResult
  { restoredModules :: [ModuleName]
  -- ^ Modules whose artifacts were materialised. GHC may still recompile some
  -- of them if a dependency's interface changed.
  }
  deriving (Show)

-- | Restore whatever can be restored for this component.
--
-- @resolveSource@ maps a module to @(packageRelativePath, absolutePath)@, or
-- @Nothing@ if the module has no source file (e.g. an autogen module). The
-- absolute path is used to read the bytes; the relative path goes into the key
-- so that the key is location-independent.
--
-- Every failure is a miss: this function never throws because the cache is
-- unusable.
restoreModules
  :: Verbosity
  -> StoreLayout
  -> String
  -- ^ component key
  -> ModuleKeyContext
  -> FilePath
  -- ^ component build directory (where GHC will look for artifacts)
  -> (ModuleName -> IO (Maybe (FilePath, FilePath)))
  -> [ModuleName]
  -> IO RestoreResult
restoreModules verbosity layout componentKey kctx outDir resolveSource modules = do
  mm <- readManifest layout componentKey
  case mm of
    Nothing -> pure (RestoreResult [])
    Just manifest -> do
      restored <- fmap catMaybes . for modules $ \m -> do
        r <- try (restoreOne manifest m)
        case r of
          Left (_ :: SomeException) -> pure Nothing
          Right ok -> pure (if ok then Just m else Nothing)
      debug verbosity $
        "module cache: restored "
          ++ show (length restored)
          ++ " module(s) from cache"
      pure (RestoreResult restored)
  where
    restoreOne manifest m = do
      msrc <- resolveSource m
      case msrc of
        Nothing -> pure False
        Just (relSrc, absSrc) -> do
          exists <- doesFileExist absSrc
          if not exists
            then pure False
            else do
              bytes <- BS.readFile absSrc
              let key = moduleKeyFor kctx m relSrc bytes
              case find ((== key) . meKey) (manifestEntries manifest) of
                Nothing -> pure False
                Just entry -> copyArtifacts m entry

    copyArtifacts m ManifestEntry{..} = do
      results <- for meFiles $ \(suffix, relPath) -> do
        let src = entryDir layout componentKey </> relPath
            -- Destinations mirror the module's layout under the build dir,
            -- which is where GHC looks: <out>/<Module/Path>.<suffix>
            dst = outDir </> ModuleName.toFilePath m <.> suffix
        -- A hierarchical module's artifact lives in a subdirectory
        -- (MyLib/Core.o); without creating it the copy fails with ENOENT and
        -- the module silently never restores.
        createDirectoryIfMissing True (takeDirectory dst)
        copyAndTouch src dst
      pure (or results)

-- | Copy one artifact and stamp it with the current time.
--
-- The mtime matters: restored files otherwise look older than the @autogen@
-- headers Cabal just wrote, and GHC's mtime-based checker would then rebuild
-- everything, making the cache useless. Copy failures are misses.
copyAndTouch :: FilePath -> FilePath -> IO Bool
copyAndTouch src dst = do
  r <- try $ do
    -- Copy with metadata so the destination starts with the source's mtime.
    -- That is the realistic case (a cache entry made by an older build), and
    -- it is what step 2 below has to correct.
    copyFileWithMetadata src dst
    -- Step 2: stamp it "now". Restored artifacts must be newer than the
    -- autogen files Cabal has just written, or GHC's mtime-based checker
    -- rebuilds everything and the cache never hits.
    now <- getCurrentTime
    setModificationTime dst now
  case r of
    -- Any copy failure is a miss: a cache hit is an optimisation, and the
    -- build is correct without it.
    Left (_ :: IOException) -> pure False
    Right () -> pure True

-------------------------------------------------------------------------------
-- Exclusions
-------------------------------------------------------------------------------

-- | Why a component is not eligible for the cache.
data ExclusionReason
  = ExcludedTemplateHaskell
  | ExcludedPreprocessor String
  | ExcludedCppIncludes
  deriving (Eq, Show)

-- | Should this component be skipped? @Nothing@ means eligible.
--
-- Deliberately conservative. Everything here is a case where compiled output
-- can depend on something the cache key does not capture, and the feature is
-- user-level with no per-package opt-out, so the decision cannot be left to
-- the user.
exclusionReason :: BuildInfo -> Maybe ExclusionReason
exclusionReason bi
  | usesTHOrQQ = Just ExcludedTemplateHaskell
  | hasCppIncludes = Just ExcludedCppIncludes
  | otherwise = Nothing
  where
    usesTHOrQQ =
      any
        (`elem` [EnableExtension TemplateHaskell, EnableExtension QuasiQuotes])
        (allBuildInfoExtensions bi)

    -- A header brought in via CPP can change output without changing any
    -- module source, so a source-only key cannot see it. Cover the separated
    -- (@-I dir@) and joined (@-Idir@) spellings, plus the include-dirs and
    -- includes fields, which Cabal also renders as -I.
    hasCppIncludes =
      any isIncludeOpt (map Text.unpack (PD.cppOptions bi))
        || not (null (PD.includeDirs bi))
        || not (null (PD.includes bi))
    isIncludeOpt o = o == "-include" || o == "-I" || take 2 o == "-I"

    allBuildInfoExtensions b =
      PD.usedExtensions b ++ PD.otherExtensions b

-- | Are any of the component's source files preprocessed (@.hsc@, @.chs@,
-- @.x@, @.y@, ...)?
--
-- These cannot be seen from 'BuildInfo': Cabal discovers them by looking for
-- those files alongside the module path (see @PreProcess.knownSuffixHandlers@),
-- so the caller passes the candidate files it actually found. A preprocessor
-- can read anything, so any match excludes the whole component.
preprocessedSourceExcluded :: [FilePath] -> Maybe ExclusionReason
preprocessedSourceExcluded files
  | any preprocessed files = Just (ExcludedPreprocessor "preprocessed source")
  | otherwise = Nothing
  where
    preprocessed f =
      takeExtension f
        `elem` [".hsc", ".chs", ".x", ".y", ".ly", ".cpphs"]
