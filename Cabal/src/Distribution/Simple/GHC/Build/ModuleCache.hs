{-# LANGUAGE DataKinds #-}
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

    -- * Populating and counting
  , populateModuleCache
  , snapshotArtifacts
  , ArtifactSnapshot
  , classifyOutcomes
  , ModuleOutcome (..)
  , PopulationSummary (..)
  , summariseOutcomes

    -- * Reporting
  , RestoreReport (..)
  , reportRestore

    -- * Wiring
  , ModuleCacheContext (..)
  , mkModuleCacheContext
  , moduleCacheFlagsFromBuildFlags

    -- * Exclusions
  , ExclusionReason (..)
  , exclusionReason
  , preprocessedSourceExcluded
  ) where

import Prelude ()
import Control.Exception (try)
import Distribution.Compat.Prelude

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Distribution.ModuleName (ModuleName)
import qualified Distribution.ModuleName as ModuleName
import Distribution.PackageDescription (BuildInfo)
import Distribution.Simple.Build.Inputs (PreBuildComponentInputs (..), buildBI, buildComponent, buildCompiler)
import Distribution.Simple.BuildWay (BuildWay (..))
import Distribution.Simple.Setup.Build (BuildFlags (..))
import Distribution.Simple.Flag (flagToMaybe, fromFlagOrDefault)
import Distribution.Simple.InstallDirs (fromPathTemplate)
import Distribution.Compiler (CompilerFlavor (GHC))
import Distribution.Simple.Compiler (compilerAbiTag, compilerId)
import Distribution.Simple.LocalBuildInfo (LocalBuildInfo (installDirTemplates), mbWorkDirLBI)
import Distribution.Types.Component (componentName)
import qualified Distribution.PackageDescription as PD
import Distribution.Simple.Utils (debug, ordNub, warn)
import Distribution.Utils.ModuleCache
import Distribution.Utils.ModuleCache.Store
import Distribution.Utils.Path (CWD, Build, FileOrDir (Dir, File), Pkg, SymbolicPath, getSymbolicPath, makeSymbolicPath)
import System.FilePath ((</>))
import Distribution.Verbosity (Verbosity)
import Distribution.Pretty (prettyShow)
import Language.Haskell.Extension (Extension (EnableExtension), KnownExtension (QuasiQuotes, TemplateHaskell))

import qualified Data.Text as Text
import qualified Distribution.Simple.InstallDirs as InstallDirs
import Data.Time.Clock (addUTCTime, diffTimeToPicoseconds, getCurrentTime, utctDayTime)
import System.Environment (lookupEnv)
import System.Directory
  ( copyFileWithMetadata
  , removeFile
  , createDirectoryIfMissing
  , doesFileExist
  , getFileSize
  , getModificationTime
  , setModificationTime
  )
import System.FilePath (dropExtension, takeDirectory, takeExtension, (<.>))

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
    -- Step 2: stamp it.
    --
    -- Two orderings matter, and both were found the hard way:
    --
    -- 1. Restored artifacts must be newer than the autogen files Cabal just
    --    wrote, or GHC's mtime-based checker rebuilds everything and the
    --    cache never hits.
    --
    -- 2. An object must be strictly newer than its own interface. GHC reports
    --    "Missing object file" for an object that is not newer than the .hi
    --    it belongs to (reproducible with plain ghc: copy .o/.hi/.dyn_o/.dyn_hi
    --    and touch them all at once, and GHC refuses to reuse them). So
    --    interfaces are stamped at T0 and objects at T0+1s.
    now <- getCurrentTime
    let isInterface = takeExtension dst `elem` [".hi", ".dyn_hi", ".p_hi", ".p_dyn_hi"]
        stamp = if isInterface then now else addUTCTime 1 now
    setModificationTime dst stamp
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

-------------------------------------------------------------------------------
-- Populating and counting
-------------------------------------------------------------------------------

-- | What actually happened to one module.
data ModuleOutcome
  = ModuleFromCache
  -- ^ Restored before GHC ran, and GHC did not recompile it.
  | ModuleCompiled
  -- ^ GHC compiled it: a miss, or a hit whose dependency's interface moved.
  deriving (Eq, Show)

data PopulationSummary = PopulationSummary
  { summaryFromCache :: Int
  , summaryCompiled :: Int
  }
  deriving (Eq, Show)

-- | Count outcomes.
--
-- Invariant: @summaryFromCache + summaryCompiled == length outcomes@.
summariseOutcomes :: [ModuleOutcome] -> PopulationSummary
summariseOutcomes outcomes =
  PopulationSummary
    { summaryFromCache = length [() | ModuleFromCache <- outcomes]
    , summaryCompiled = length [() | ModuleCompiled <- outcomes]
    }

-- | A module's artifacts as they were before GHC ran: suffix to
-- @(size, mtime in nanoseconds)@.
--
-- Size plus mtime distinguishes "GHC rewrote this" from "GHC left it
-- alone", which is the judgement every build system makes. Hashing the bytes
-- would be exact but would read every object twice per build.
type ArtifactSnapshot = Map String (Integer, Integer)

-- | Artifact suffixes GHC emits for one build way.
wayArtifactSuffixes :: WayTag -> [String]
wayArtifactSuffixes way =
  let stem = case way of
        WayStatic -> ""
        WayDyn -> "dyn_"
        WayProf -> "p_"
        WayProfDyn -> "p_dyn_"
   in [stem ++ "o", stem ++ "hi"]

-- | All artifact suffixes for a requested way set.
--
-- GHC builds both static and dynamic artifacts in one pass when it uses
-- @-dynamic-too@, even if only 'StaticWay' was requested. So a static-only
-- build still produces @dyn_o@/@dyn_hi@, and a cache that recorded only
-- @o@/@hi@ would make GHC report \"Missing dynamic object file\" and throw
-- away the restored work.
artifactSuffixesFor :: [WayTag] -> [String]
artifactSuffixesFor ways =
  ordNub (concatMap wayArtifactSuffixes expanded)
  where
    expanded = ways ++ extra
    extra
      | WayStatic `elem` ways = [WayDyn]
      | WayDyn `elem` ways = [WayStatic]
      | otherwise = []

-- | Snapshot a module's artifacts in the build directory.
--
-- Taken immediately after 'restoreModules', so a module that was not restored
-- has no snapshot and is counted as compiled.
snapshotArtifacts
  :: FilePath
  -- ^ component build directory
  -> ModuleKeyContext
  -> ModuleName
  -> IO ArtifactSnapshot
snapshotArtifacts outDir kctx m = do
  entries <- fmap catMaybes . for suffixes $ \suffix -> do
    let path = outDir </> ModuleName.toFilePath m <.> suffix
    r <- try (artifactStamp path)
    pure $ case r of
      Left (_ :: IOException) -> Nothing
      Right stamp -> Just (suffix, stamp)
  pure (Map.fromList entries)
  where
    suffixes = artifactSuffixesFor (mkcWays kctx)

artifactStamp :: FilePath -> IO (Integer, Integer)
artifactStamp path = do
  size <- getFileSize path
  mtime <- getModificationTime path
  -- UTCTime has no Real instance; diffTimeToPicoseconds is exact and avoids
  -- floating point entirely.
  let ns = diffTimeToPicoseconds (utctDayTime mtime) `div` 1000
  pure (size, fromIntegral ns)

-- | Decide each module's outcome by re-reading its artifacts after the build.
--
-- GHC, not us, decides what to recompile, so the only honest source for the
-- hit count is the artifacts themselves: a module whose artifacts still match
-- the pre-build snapshot was reused; anything else was compiled (whether it
-- was a miss, or a hit that GHC recompiled because a dependency moved).
classifyOutcomes
  :: FilePath
  -> ModuleKeyContext
  -> [(ModuleName, ArtifactSnapshot)]
  -> IO [ModuleOutcome]
classifyOutcomes outDir kctx snapshotted =
  for snapshotted $ \(m, before) -> do
    after <- snapshotArtifacts outDir kctx m
    pure $
      if not (Map.null before) && after == before
        then ModuleFromCache
        else ModuleCompiled

-- | Publish this component's artifacts into the cache.
--
-- Called after a successful build only: a failed build must not poison the
-- cache (requirements constraint 8). Modules whose artifacts are not on disk
-- are simply not recorded.
--
-- Any failure is a miss; this never throws because the cache is unusable.
populateModuleCache
  :: Verbosity
  -> StoreLayout
  -> String
  -- ^ component key
  -> ModuleKeyContext
  -> FilePath
  -- ^ component build directory
  -> (ModuleName -> IO (Maybe (FilePath, FilePath)))
  -> [ModuleName]
  -> IO ()
populateModuleCache verbosity layout componentKey kctx outDir resolveSource modules = do
  entries <- fmap catMaybes . for modules $ \m -> do
    r <- try (entryFor m)
    case r of
      Left (_ :: IOException) -> pure Nothing
      Right e -> pure e
  unless (null entries) $
    void $
      populateEntryWith layout verbosity componentKey $ \tmpDir -> do
        written <- fmap concat $ for entries $ \e ->
          fmap catMaybes $ for (meFiles e) $ \(suffix, relPath) -> do
            let from = outDir </> ModuleName.toFilePath (moduleOf e) <.> suffix
                to = tmpDir </> relPath
            r <- try $ do
              createDirectoryIfMissing True (takeDirectory to)
              copyFileWithMetadata from to
              -- copyFileWithMetadata can create the destination and then
              -- fail on metadata, leaving a zero-byte file. Treat a
              -- zero-length artifact as a failed copy: a truncated object
              -- served as a hit would corrupt the build.
              ok <- verifyArtifact from to
              if ok then pure () else ioError (userError ("short copy: " ++ to))
            case r of
              Left (_ :: IOException) -> do
                _ <- try (removeFile to) :: IO (Either IOException ())
                pure Nothing
              Right () -> pure (Just (meModule e, meKey e, (suffix, relPath)))
        -- Only the artifacts that actually landed are recorded, so a failed
        -- copy cannot publish a manifest promising files the entry lacks.
        pure . Manifest $
          [ ManifestEntry m k files
          | m <- ordNub [m | (m, _, _) <- written]
          , let k = fromMaybe "" (listToMaybe [key | (m', key, _) <- written, m' == m])
          , let files = [f | (m', _, f) <- written, m' == m]
          ]
  where
    entryFor m = do
      msrc <- resolveSource m
      case msrc of
        Nothing -> pure Nothing
        Just (relSrc, absSrc) -> do
          present <- doesFileExist absSrc
          if not present
            then pure Nothing
            else do
              let candidates =
                    [ (suffix, "m/" ++ ModuleName.toFilePath m <.> suffix)
                    | suffix <- artifactSuffixesFor (mkcWays kctx)
                    ]
              onDisk <-
                filterM
                  ( \(suffix, _) ->
                      doesFileExist (outDir </> ModuleName.toFilePath m <.> suffix)
                  )
                  candidates
              if null onDisk
                then pure Nothing
                else do
                  bytes <- BS.readFile absSrc
                  pure $
                    Just
                      ManifestEntry
                        { meModule = prettyShow m
                        , meKey = moduleKeyFor kctx m relSrc bytes
                        , meFiles = onDisk
                        }

    -- The entry's artifact paths already encode the module path
    -- ("m/<Module/Path>.<suffix>"), so recover it from there rather than
    -- reparsing meModule.
    moduleOf e =
      fromMaybe (ModuleName.fromString "") $
        listToMaybe
          [ ModuleName.fromString (dropExtension (drop 2 relPath))
          | (_, relPath) <- meFiles e
          ]

-- | Is the destination a faithful copy of the source?
--
-- A size comparison catches the half-written file left behind when
-- copyFileWithMetadata creates the target and then fails. An empty source is
-- legitimate, so both sides must agree.
verifyArtifact :: FilePath -> FilePath -> IO Bool
verifyArtifact from to = do
  srcSize <- getFileSize from
  dstSize <- getFileSize to
  pure (srcSize == dstSize)

-------------------------------------------------------------------------------
-- Reporting
-------------------------------------------------------------------------------

-- | What to tell the user about one component, once the build has finished.
data RestoreReport = RestoreReport
  { reportFromCache :: Int
  -- ^ Modules materialised and not recompiled by GHC.
  , reportCompiled :: Int
  , reportExcluded :: Maybe ExclusionReason
  -- ^ @Just@ when the component was skipped entirely.
  , reportUnusable :: Maybe String
  -- ^ @Just@ when the cache was enabled but could not be used at all. This is
  -- the only signal a user gets for the silent-degradation case, so it is
  -- reported at normal verbosity rather than hidden at @-v2@.
  }

-- | Emit the reporting for one component.
--
-- Levels (the requirements fix these; @--verbose@ is the same level as @-v2@,
-- so there is one threshold, not two):
--
-- * silent: nothing
-- * normal: the \"Restored N modules\" line (only when N > 0), and the
--   unusable-cache warning
-- * verbose: per-module detail and the hit/miss summary, plus exclusion reasons
--
-- Aggregation across components into one line per package happens at the
-- caller, which is the level the requirements name.
reportRestore :: Verbosity -> RestoreReport -> IO ()
reportRestore verbosity r = do
  case reportUnusable r of
    Just why ->
      warn verbosity $
        "Warning: module cache unusable ("
          ++ why
          ++ "); building without it. "
          ++ "Pass --disable-module-cache to silence this."
    Nothing -> pure ()
  case reportExcluded r of
    Just reason ->
      debug verbosity $
        "module cache: component skipped (" ++ explainExclusion reason ++ ")"
    Nothing -> pure ()
  debug verbosity $
    "module cache: "
      ++ show (reportFromCache r)
      ++ " hit, "
      ++ show (reportCompiled r)
      ++ " miss"

-- | Human-readable exclusion reason, for the @-v2@ line.
explainExclusion :: ExclusionReason -> String
explainExclusion reason = case reason of
  ExcludedTemplateHaskell -> "template haskell"
  ExcludedPreprocessor what -> what
  ExcludedCppIncludes -> "cpp includes"

-------------------------------------------------------------------------------
-- Wiring
-------------------------------------------------------------------------------

-- | Everything the build hook needs, assembled once per component.
data ModuleCacheContext = ModuleCacheContext
  { mccLayout :: StoreLayout
  , mccComponentKey :: String
  , mccKeyContext :: ModuleKeyContext
  , mccSourceDirs :: [FilePath]
  , mccWorkDir :: Maybe (SymbolicPath CWD (Dir Pkg))
  }

-- | Build flags to cache flags. Off unless explicitly enabled: an unset flag
-- must behave exactly like today.
moduleCacheFlagsFromBuildFlags :: BuildFlags -> ModuleCacheFlags
moduleCacheFlagsFromBuildFlags flags =
  ModuleCacheFlags
    { moduleCacheEnabled = fromFlagOrDefault False (buildModuleCache flags)
    , -- cabal-install resolves the real path (it owns the Cabal dir layout)
      -- and passes it through BuildFlags. This default keeps the library
      -- usable standalone.
      moduleCacheRoot = fromMaybe "" (flagToMaybe (buildModuleCacheDir flags))
    }

-- | Assemble the per-component context from the build inputs.
mkModuleCacheContext
  :: ModuleCacheFlags
  -> PreBuildComponentInputs
  -> SymbolicPath Pkg (Dir Build)
  -> [BuildWay]
  -> ModuleCacheContext
mkModuleCacheContext flags pbci _targetDir ways =
  ModuleCacheContext
    { mccLayout = defaultStoreLayout (moduleCacheRoot flags)
    , mccComponentKey = key
    , mccKeyContext = keyCtx
    , mccSourceDirs = map getSymbolicPath (PD.hsSourceDirs bi)
    , mccWorkDir = mbWorkDirLBI lbi
    }
  where
    lbi = localBuildInfo pbci
    bi = buildBI pbci
    comp = buildCompiler pbci
    compId = prettyShow (componentName (buildComponent pbci))

    keyCtx =
      ModuleKeyContext
        { mkcComponent = compId
        , mkcCompilerId = prettyShow (compilerId comp)
        , mkcCompilerAbiTag = prettyShow (compilerAbiTag comp)
        , mkcInstallDirs =
            [ ("prefix", fromPathTemplate (InstallDirs.prefix tmpl))
            ]
        , mkcOptions =
            map Text.unpack (PD.hcOptions GHC bi)
              ++ map Text.unpack (PD.cppOptions bi)
              ++ map show (PD.usedExtensions bi)
        , mkcDependencies = []
        , mkcWays = map toWayTag ways
        }

    tmpl = installDirTemplates lbi

    key =
      hashComponent
        defaultComponentKeyInputs
          { ckiComponent = compId
          , ckiCompilerId = prettyShow (compilerId comp)
          , ckiCompilerAbiTag = prettyShow (compilerAbiTag comp)
          , ckiConfig = mkcOptions keyCtx
          }

    toWayTag w = case w of
      StaticWay -> WayStatic
      DynWay -> WayDyn
      ProfWay -> WayProf
      ProfDynWay -> WayProfDyn
