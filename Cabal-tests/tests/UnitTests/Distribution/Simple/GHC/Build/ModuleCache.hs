-- | Tests for the restore hook: materialising cached artifacts into a
-- component build directory, and the exclusions that keep the cache sound.
module UnitTests.Distribution.Simple.GHC.Build.ModuleCache
  ( tests
  ) where

import Prelude ()
import Distribution.Compat.Prelude

import qualified Data.ByteString.Char8 as BS
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Data.Time.Clock (addUTCTime, getCurrentTime)
import Distribution.ModuleName (ModuleName)
import qualified Distribution.ModuleName as ModuleName
import Distribution.PackageDescription (BuildInfo)
import qualified Distribution.PackageDescription as PD
import Distribution.Simple.GHC.Build.ModuleCache
import Distribution.Utils.ModuleCache
import Distribution.Utils.Path (makeSymbolicPath)
import Distribution.Utils.ModuleCache.Store
import Distribution.Verbosity (Verbosity, defaultVerbosityHandles, mkVerbosity, silent)
import Language.Haskell.Extension
  ( Extension (EnableExtension)
  , KnownExtension (QuasiQuotes, TemplateHaskell)
  )

import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getFileSize
  , getModificationTime
  , getPermissions
  , setModificationTime
  , setOwnerReadable
  , setPermissions
  )
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import Test.Tasty
import Test.Tasty.HUnit

tests :: [TestTree]
tests =
  [ testGroup
      "restore"
      [ testCase "restores a matching module" case_restore_hit
      , testCase "misses when the source changed" case_restore_content_change
      , testCase "misses when there is no entry" case_restore_no_entry
      , testCase "restored artifacts are newer than autogen" case_restore_mtime
      , testCase "location independence end to end" case_restore_two_roots
      , testCase "restores only the modules that match" case_restore_partial
      , testCase "restores a hierarchical module" case_restore_hierarchical
      ]
  , testGroup
      "populate"
      [ testCase "populate then restore round trip" case_populate_roundtrip
      , testCase "populate records only artifacts on disk" case_populate_partial
      , testCase "populate of nothing writes nothing" case_populate_empty
      , testCase "a failed copy is not recorded" case_populate_copy_failure
      , testCase "populate then restore a hierarchical module" case_populate_hier
      ]
  , testGroup
      "counting"
      [ testCase "untouched artifacts count as from cache" case_count_reused
      , testCase "rewritten artifacts count as compiled" case_count_recompiled
      , testCase "summary sums to the module count" case_count_invariant
      , testCase "no snapshot counts as compiled" case_count_no_snapshot
      ]
  , testGroup
      "exclusions"
      [ testCase "declared Template Haskell is excluded" case_exclude_th
      , testCase "QuasiQuotes is excluded" case_exclude_qq
      , testCase "CPP include is excluded" case_exclude_cpp_include
      , testCase "joined -I is excluded" case_exclude_joined_I
      , testCase "include-dirs is excluded" case_exclude_include_dirs
      , testCase "preprocessed source is excluded" case_exclude_hsc
      , testCase "plain component is eligible" case_eligible
      ]
  ]

-------------------------------------------------------------------------------
-- Fixture
-------------------------------------------------------------------------------

testVerbosity :: Verbosity
testVerbosity = mkVerbosity defaultVerbosityHandles silent

keyCtx :: ModuleKeyContext
keyCtx =
  ModuleKeyContext
    { mkcComponent = "p-1.0/lib:p"
    , mkcCompilerId = "ghc-9.12.4"
    , mkcCompilerAbiTag = "ghc-9.12.4-inplace"
    , mkcInstallDirs = [("prefix", "/usr/local")]
    , mkcOptions = ["-O1"]
    , mkcDependencies = ["base"]
    , mkcWays = [WayStatic]
    }

componentKey :: String
componentKey = "0123456789abcdef0123456789abcdef"

moduleA :: ModuleName
moduleA = ModuleName.fromString "A"

relSource :: FilePath
relSource = "src" </> "A.hs"

srcContents :: String
srcContents = "module A where\na = 1\n"

-- | Create a package checkout containing @src/A.hs@.
withPkg :: (FilePath -> IO a) -> IO a
withPkg act = withSystemTempDirectory "modulecache-w4" $ \root -> do
  createDirectoryIfMissing True (root </> "src")
  writeFile (root </> relSource) srcContents
  act root

-- | The manifest a previous build would have written for this content.
manifestFor :: String -> Manifest
manifestFor src =
  Manifest
    { manifestEntries =
        [ ManifestEntry
            { meModule = "A"
            , meKey = moduleKeyFor keyCtx moduleA relSource (BS.pack src)
            , meFiles = [("o", "m/A.o"), ("hi", "m/A.hi")]
            }
        ]
    }

-- | Populate a cache entry exactly as a previous build would have.
seedEntry :: StoreLayout -> String -> IO ()
seedEntry layout src = do
  _ <- populateEntry layout testVerbosity componentKey payload (manifestFor src)
  pure ()
  where
    payload dir = do
      createDirectoryIfMissing True (dir </> "m")
      writeFile (dir </> "m" </> "A.o") "OBJ"
      writeFile (dir </> "m" </> "A.hi") "HI"
      -- Backdate, so the entry looks like it was produced by an older build.
      -- Without this the mtime test is vacuous: a fresh copy would already be
      -- newer than the autogen file by accident.
      old <- addUTCTime (-3600) <$> getCurrentTime
      setModificationTime (dir </> "m" </> "A.o") old
      setModificationTime (dir </> "m" </> "A.hi") old

-- | Resolve module @A@ to its source under a checkout root.
resolve :: FilePath -> ModuleName -> IO (Maybe (FilePath, FilePath))
resolve root m
  | m == moduleA = pure (Just (relSource, root </> relSource))
  | otherwise = pure Nothing

-------------------------------------------------------------------------------
-- Restore
-------------------------------------------------------------------------------

case_restore_hit :: Assertion
case_restore_hit = withPkg $ \root -> do
  let layout = defaultStoreLayout (root </> "cache")
      outDir = root </> "build"
  _ <- seedEntry layout srcContents
  createDirectoryIfMissing True outDir
  r <- restoreModules testVerbosity layout componentKey keyCtx outDir (resolve root) [moduleA]
  assertEqual "module restored" [moduleA] (restoredModules r)
  objThere <- doesFileExist (outDir </> "A.o")
  hiThere <- doesFileExist (outDir </> "A.hi")
  assertBool "A.o materialised" objThere
  assertBool "A.hi materialised" hiThere

case_restore_content_change :: Assertion
case_restore_content_change = withPkg $ \root -> do
  let layout = defaultStoreLayout (root </> "cache")
      outDir = root </> "build"
  _ <- seedEntry layout srcContents
  -- The checkout now has different content for the same module.
  writeFile (root </> relSource) "module A where\na = 2\n"
  createDirectoryIfMissing True outDir
  r <- restoreModules testVerbosity layout componentKey keyCtx outDir (resolve root) [moduleA]
  assertEqual "no restore when source changed" [] (restoredModules r)

case_restore_no_entry :: Assertion
case_restore_no_entry = withPkg $ \root -> do
  let layout = defaultStoreLayout (root </> "cache")
      outDir = root </> "build"
  createDirectoryIfMissing True outDir
  r <- restoreModules testVerbosity layout componentKey keyCtx outDir (resolve root) [moduleA]
  assertEqual "no restore without an entry" [] (restoredModules r)

-- | THE property that makes the feature work. Restored artifacts must end up
-- at least as new as the autogen files Cabal has just written, or GHC's
-- mtime-based checker rebuilds everything and the cache never hits.
case_restore_mtime :: Assertion
case_restore_mtime = withPkg $ \root -> do
  let layout = defaultStoreLayout (root </> "cache")
      outDir = root </> "build"
  _ <- seedEntry layout srcContents
  createDirectoryIfMissing True outDir
  -- An autogen header written now, i.e. newer than the cached files were in
  -- the checkout that produced them.
  let autogen = outDir </> "cabal_macros.h"
  writeFile autogen "/* fresh */"
  r <- restoreModules testVerbosity layout componentKey keyCtx outDir (resolve root) [moduleA]
  assertEqual "module restored" [moduleA] (restoredModules r)
  objTime <- getModificationTime (outDir </> "A.o")
  autogenTime <- getModificationTime autogen
  assertBool
    "restored .o must be at least as new as the autogen header"
    (objTime >= autogenTime)

-- | Two separate checkouts of one tree must both restore from a single entry.
-- This is the whole point of the feature, exercised end-to-end through the
-- restore path.
case_restore_two_roots :: Assertion
case_restore_two_roots = withSystemTempDirectory "modulecache-w4-two" $ \base -> do
  let layout = defaultStoreLayout (base </> "cache")
  r1 <- withPkg $ \root -> do
    _ <- seedEntry layout srcContents
    let outDir = root </> "build"
    createDirectoryIfMissing True outDir
    restoreModules testVerbosity layout componentKey keyCtx outDir (resolve root) [moduleA]
  assertEqual "checkout 1 restores" [moduleA] (restoredModules r1)
  r2 <- withPkg $ \root -> do
    let outDir = root </> "build"
    createDirectoryIfMissing True outDir
    restoreModules testVerbosity layout componentKey keyCtx outDir (resolve root) [moduleA]
  assertEqual "checkout 2 restores from the same entry" [moduleA] (restoredModules r2)

case_restore_partial :: Assertion
case_restore_partial = withPkg $ \root -> do
  let layout = defaultStoreLayout (root </> "cache")
      outDir = root </> "build"
      moduleB = fromString "B"
  _ <- seedEntry layout srcContents
  createDirectoryIfMissing True outDir
  r <-
    restoreModules
      testVerbosity
      layout
      componentKey
      keyCtx
      outDir
      (\m -> if m == moduleB then pure Nothing else resolve root m)
      [moduleA, moduleB]
  assertEqual "only the resolvable, matching module restores" [moduleA] (restoredModules r)

-------------------------------------------------------------------------------
-- Exclusions
-------------------------------------------------------------------------------

emptyBI :: BuildInfo
emptyBI = PD.emptyBuildInfo

case_exclude_th :: Assertion
case_exclude_th =
  assertEqual
    "declared TemplateHaskell is excluded"
    (Just ExcludedTemplateHaskell)
    (exclusionReason emptyBI{PD.otherExtensions = [EnableExtension TemplateHaskell]})

case_exclude_qq :: Assertion
case_exclude_qq =
  assertEqual
    "QuasiQuotes is excluded"
    (Just ExcludedTemplateHaskell)
    (exclusionReason emptyBI{PD.otherExtensions = [EnableExtension QuasiQuotes]})

case_exclude_cpp_include :: Assertion
case_exclude_cpp_include =
  assertEqual
    "CPP -include is excluded"
    (Just ExcludedCppIncludes)
    (exclusionReason emptyBI{PD.cppOptions = map Text.pack ["-DFOO=1", "-include", "hdr.h"]})

case_eligible :: Assertion
case_eligible =
  assertEqual
    "a plain component is eligible"
    Nothing
    (exclusionReason emptyBI{PD.cppOptions = map Text.pack ["-DFOO=1"]})

-- | A hierarchical module's artifact lives in a subdirectory that must be
-- created before copying. Without that the copy fails with ENOENT, the miss
-- is swallowed, and the module silently never restores -- the common case,
-- invisible to every flat-module test above.
case_restore_hierarchical :: Assertion
case_restore_hierarchical = withSystemTempDirectory "modulecache-w4-hier" $ \root -> do
  let layout = defaultStoreLayout (root </> "cache")
      outDir = root </> "build"
      hier = ModuleName.fromString "MyLib.Core"
      relSrc = "src" </> "MyLib" </> "Core.hs"
      src = "module MyLib.Core where\nx = 1\n"
  createDirectoryIfMissing True (root </> "src" </> "MyLib")
  writeFile (root </> relSrc) src
  _ <-
    populateEntry layout testVerbosity componentKey payload $
      Manifest
        [ ManifestEntry
            { meModule = "MyLib.Core"
            , meKey = moduleKeyFor keyCtx hier relSrc (BS.pack src)
            , meFiles = [("o", "m/Core.o"), ("hi", "m/Core.hi")]
            }
        ]
  createDirectoryIfMissing True outDir
  r <-
    restoreModules
      testVerbosity
      layout
      componentKey
      keyCtx
      outDir
      (\_ -> pure (Just (relSrc, root </> relSrc)))
      [hier]
  assertEqual "hierarchical module restored" [hier] (restoredModules r)
  there <- doesFileExist (outDir </> "MyLib" </> "Core.o")
  assertBool "artifact placed under MyLib/" there
  where
    payload dir = do
      createDirectoryIfMissing True (dir </> "m")
      writeFile (dir </> "m" </> "Core.o") "OBJ"
      writeFile (dir </> "m" </> "Core.hi") "HI"

-- | The joined spelling @-Idir@ must exclude too, not just bare @-I@.
case_exclude_joined_I :: Assertion
case_exclude_joined_I =
  assertEqual
    "joined -I is excluded"
    (Just ExcludedCppIncludes)
    (exclusionReason emptyBI{PD.cppOptions = map Text.pack ["-I/opt/include"]})

case_exclude_include_dirs :: Assertion
case_exclude_include_dirs =
  assertEqual
    "include-dirs is excluded"
    (Just ExcludedCppIncludes)
    (exclusionReason emptyBI{PD.includeDirs = [makeSymbolicPath "vendor/include"]})

-- | A preprocessed source must exclude the component. This cannot be seen
-- from BuildInfo, so the caller passes the candidate files it found.
case_exclude_hsc :: Assertion
case_exclude_hsc =
  assertEqual
    "preprocessed source is excluded"
    (Just (ExcludedPreprocessor "preprocessed source"))
    (preprocessedSourceExcluded ["src" </> "Foo.hs", "src" </> "Bar.hsc"])

-------------------------------------------------------------------------------
-- Populate
-------------------------------------------------------------------------------

-- | The full cycle a second checkout performs: populate from build dir A, then
-- restore into a fresh build dir B.
case_populate_roundtrip :: Assertion
case_populate_roundtrip = withPkg $ \root -> do
  let layout = defaultStoreLayout (root </> "cache")
      outA = root </> "buildA"
      outB = root </> "buildB"
  createDirectoryIfMissing True outA
  createDirectoryIfMissing True outB
  -- Build dir A has GHC's output for module A.
  writeFile (outA </> "A.o") "OBJ"
  writeFile (outA </> "A.hi") "HI"
  populateModuleCache
    testVerbosity
    layout
    componentKey
    keyCtx
    outA
    (resolve root)
    [moduleA]
  -- Now restore into the fresh build dir B.
  r <- restoreModules testVerbosity layout componentKey keyCtx outB (resolve root) [moduleA]
  assertEqual "restored from the populated entry" [moduleA] (restoredModules r)
  objThere <- doesFileExist (outB </> "A.o")
  assertBool "A.o restored" objThere

-- | Only artifacts that actually exist on disk are recorded, so a partially
-- built component does not publish a manifest promising files it lacks.
case_populate_partial :: Assertion
case_populate_partial = withPkg $ \root -> do
  let layout = defaultStoreLayout (root </> "cache")
      outA = root </> "buildA"
      outB = root </> "buildB"
  createDirectoryIfMissing True outA
  createDirectoryIfMissing True outB
  -- Only the .o exists; the .hi does not.
  writeFile (outA </> "A.o") "OBJ"
  populateModuleCache testVerbosity layout componentKey keyCtx outA (resolve root) [moduleA]
  m <- readManifest layout componentKey
  case m of
    Nothing -> assertFailure "an entry should have been written"
    Just manifest ->
      assertEqual
        "only the artifact that exists is recorded"
        [("o", "m/A.o")]
        (concatMap meFiles (manifestEntries manifest))
  r <- restoreModules testVerbosity layout componentKey keyCtx outB (resolve root) [moduleA]
  assertEqual "the recorded artifact restores" [moduleA] (restoredModules r)

-- | With no artifacts on disk at all, no entry is published.
case_populate_empty :: Assertion
case_populate_empty = withPkg $ \root -> do
  let layout = defaultStoreLayout (root </> "cache")
      outA = root </> "buildA"
  createDirectoryIfMissing True outA
  populateModuleCache testVerbosity layout componentKey keyCtx outA (resolve root) [moduleA]
  m <- readManifest layout componentKey
  assertEqual "no entry when nothing was built" Nothing m

case_populate_hier :: Assertion
case_populate_hier = withSystemTempDirectory "modulecache-w5-hier" $ \root -> do
  let layout = defaultStoreLayout (root </> "cache")
      outA = root </> "buildA"
      outB = root </> "buildB"
      hier = ModuleName.fromString "MyLib.Core"
      relSrc = "src" </> "MyLib" </> "Core.hs"
  createDirectoryIfMissing True (root </> "src" </> "MyLib")
  createDirectoryIfMissing True (outA </> "MyLib")
  createDirectoryIfMissing True outB
  writeFile (root </> relSrc) srcContents
  writeFile (outA </> "MyLib" </> "Core.o") "OBJ"
  writeFile (outA </> "MyLib" </> "Core.hi") "HI"
  let resolve' _ = pure (Just (relSrc, root </> relSrc))
  populateModuleCache testVerbosity layout componentKey keyCtx outA resolve' [hier]
  r <- restoreModules testVerbosity layout componentKey keyCtx outB resolve' [hier]
  assertEqual "hierarchical module round trips" [hier] (restoredModules r)
  there <- doesFileExist (outB </> "MyLib" </> "Core.o")
  assertBool "artifact restored under MyLib/" there

-------------------------------------------------------------------------------
-- Counting
-------------------------------------------------------------------------------

-- | Artifacts unchanged across the build mean GHC genuinely reused them.
case_count_reused :: Assertion
case_count_reused = withPkg $ \root -> do
  let out = root </> "build"
  createDirectoryIfMissing True out
  writeFile (out </> "A.o") "OBJ"
  writeFile (out </> "A.hi") "HI"
  before <- snapshotArtifacts out keyCtx moduleA
  assertBool "snapshot is non-empty" (not (Map.null before))
  outcomes <- classifyOutcomes out keyCtx [(moduleA, before)]
  assertEqual "untouched artifacts count as from cache" [ModuleFromCache] outcomes

-- | If GHC rewrote the artifact, the module was compiled even if it was
-- restored first: a hit whose dependency changed.
case_count_recompiled :: Assertion
case_count_recompiled = withPkg $ \root -> do
  let out = root </> "build"
  createDirectoryIfMissing True out
  writeFile (out </> "A.o") "OBJ"
  writeFile (out </> "A.hi") "HI"
  before <- snapshotArtifacts out keyCtx moduleA
  -- Simulate GHC rewriting the object with different content.
  writeFile (out </> "A.o") "DIFFERENT AND LONGER OBJECT CODE"
  outcomes <- classifyOutcomes out keyCtx [(moduleA, before)]
  assertEqual "rewritten artifacts count as compiled" [ModuleCompiled] outcomes

case_count_invariant :: Assertion
case_count_invariant = do
  let outcomes = [ModuleFromCache, ModuleCompiled, ModuleFromCache]
      s = summariseOutcomes outcomes
  assertEqual "from cache" 2 (summaryFromCache s)
  assertEqual "compiled" 1 (summaryCompiled s)
  assertEqual
    "cache + compiled == total"
    (length outcomes)
    (summaryFromCache s + summaryCompiled s)

-- | A module with no pre-build snapshot was never restored, so it must count
-- as compiled rather than inflating the hit count.
case_count_no_snapshot :: Assertion
case_count_no_snapshot = withPkg $ \root -> do
  let out = root </> "build"
  createDirectoryIfMissing True out
  outcomes <- classifyOutcomes out keyCtx [(moduleA, Map.empty)]
  assertEqual "no snapshot counts as compiled" [ModuleCompiled] outcomes

-- | A copy that fails part-way must not publish a manifest promising the
-- missing artifact: such an entry would be served later as a hit with
-- missing files, and would inflate the hit count.
--
-- Simulated by making one artifact's source unreadable after the scan sees
-- it: we replace the .hi with a directory, so the copy fails.
case_populate_copy_failure :: Assertion
case_populate_copy_failure = withPkg $ \root -> do
  let layout = defaultStoreLayout (root </> "cache")
      outA = root </> "buildA"
  createDirectoryIfMissing True outA
  writeFile (outA </> "A.o") "OBJ"
  writeFile (outA </> "A.hi") "HI"
  -- Make the .hi unreadable so its copy fails while the .o succeeds.
  perms <- getPermissions (outA </> "A.hi")
  setPermissions (outA </> "A.hi") (setOwnerReadable False perms)
  populateModuleCache testVerbosity layout componentKey keyCtx outA (resolve root) [moduleA]
  setPermissions (outA </> "A.hi") perms
  m <- readManifest layout componentKey
  case m of
    -- Publishing nothing is also sound: we could not record the module.
    Nothing -> pure ()
    Just manifest ->
      for_ (concatMap meFiles (manifestEntries manifest)) $ \(_, relPath) -> do
        let path = entryDir layout componentKey </> relPath
        -- A failed copy can leave a zero-byte file behind (the copy creates
        -- the target, then fails on metadata), so existence alone is not
        -- enough: the artifact must be non-empty.
        there <- doesFileExist path
        assertBool ("manifest promises a missing file: " ++ relPath) there
        sz <- if there then getFileSize path else pure 0
        assertBool
          ("manifest promises an empty artifact: " ++ relPath)
          (sz > 0)
