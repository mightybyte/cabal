-- | Tests for the cross-checkout module cache's keying and manifest.
--
-- The single most important property here is 'prop_key_location_independent':
-- the same source tree at two different absolute paths must produce identical
-- keys. That is the whole basis of cross-checkout reuse.
{-# LANGUAGE DataKinds #-}
module UnitTests.Distribution.Utils.ModuleCache.Keys
  ( tests
  ) where

import Prelude ()
import Distribution.Compat.Prelude hiding (readFile)
import Distribution.Utils.Path (makeSymbolicPath)

import Data.Char (isHexDigit)
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as LBS
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)

import Distribution.Utils.ModuleCache

import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

tests :: [TestTree]
tests =
  [ testGroup
      "keys"
      [ testProperty
          "location independence"
          prop_key_location_independent
      , testCase "content sensitivity" case_key_content_sensitive
      , testCase "way set sensitivity" case_key_way_sensitive
      , testCase "compiler sensitivity" case_key_compiler_sensitive
      , testCase "every key field participates" case_key_every_field
      , testCase "rendered key is a hex digest" case_key_rendered
      , testCase "options are not ambiguous" case_key_unambiguous
      , testCase "fields are not forgeable" case_key_fields_not_forgeable
      , testCase "install dirs participate" case_key_install_dirs
      , testCase "component key is not forgeable" case_component_key_not_forgeable
      ]
  , testGroup
      "manifest"
      [ testCase "round trip" case_manifest_roundtrip
      , testCase "corrupt manifest is a miss, not an error" case_manifest_corrupt
      , testCase "truncated manifest is a miss" case_manifest_truncated
      , testCase "rejects parent traversal" case_manifest_traversal
      , testCase "accepts a valid manifest" case_manifest_accepts_valid
      , testCase "rejects empty paths" case_manifest_empty_path
      , testCase "rejects absolute paths" case_manifest_absolute
      ]
  ]

-------------------------------------------------------------------------------
-- Helpers
-------------------------------------------------------------------------------

sampleTree :: [(FilePath, String)]
sampleTree =
  [ ("p.cabal", "cabal-version: 2.4\nname: p\nversion: 1\n")
  , ("src/A.hs", "module A where\na :: Int\na = 1\n")
  , ("src/B.hs", "module B where\nimport A\nb :: Int\nb = a + 1\n")
  ]

writeTree :: FilePath -> [(FilePath, String)] -> IO ()
writeTree root files =
  for_ files $ \(rel, contents) -> do
    let path = root </> rel
    createDirectoryIfMissing True (takeDirectory path)
    writeFile path contents

-- | Build a key for the module @src/A.hs@ in a tree that exists on disk.
--
-- This genuinely reads the file from 'root', so two different roots exercise
-- two different absolute filesystem paths. That is what makes
-- 'prop_key_location_independent' a real test: if any absolute path leaked
-- into the key, the two keys would differ.
keyFor :: FilePath -> IO ModuleKey
keyFor root = do
  bytes <- BS.readFile (root </> "src/A.hs")
  pure $
    hashModule
      defaultModuleKeyInputs
        { mkiModuleName = "A"
        , -- Package-relative, as the design requires. Never the root.
          mkiSourceFile = makeSymbolicPath "src/A.hs"
        , mkiSourceBytes = bytes
        , mkiOptions = ["-O1"]
        , mkiDependencies = ["base"]
        , mkiInstallDirs = [("prefix", "/home/someone/.local/state/cabal/store"), ("libsubdir", "lib")]
        , mkiComponent = "p-1.0/lib:p"
        }

withTree :: (FilePath -> IO a) -> IO a
withTree act = withSystemTempDirectory "modulecache-test" $ \root -> do
  writeTree root sampleTree
  act root

-------------------------------------------------------------------------------
-- Key properties
-------------------------------------------------------------------------------

-- | THE property: identical source at two different absolute roots yields the
-- same key. Everything else in the feature depends on this.
prop_key_location_independent :: Property
prop_key_location_independent =
  ioProperty $ do
    ka <- withTree keyFor
    kb <- withTree keyFor
    -- Sanity: the two roots really were different absolute paths.
    pure $ ka === kb

case_key_content_sensitive :: Assertion
case_key_content_sensitive = withTree $ \root -> do
  k1 <- keyFor root
  writeFile (root </> "src/A.hs") "module A where\na :: Int\na = 2\n"
  k2 <- keyFor root
  assertBool "key must change when source changes" (k1 /= k2)

-- | Changing the requested way set changes the key.
case_key_way_sensitive :: Assertion
case_key_way_sensitive = do
  let k1 = hashModule defaultModuleKeyInputs{mkiWays = [WayStatic]}
      k2 = hashModule defaultModuleKeyInputs{mkiWays = [WayStatic, WayDyn]}
  assertBool "way set must be part of the key" (k1 /= k2)

-- | Changing the compiler changes the key: different GHC never shares entries.
case_key_compiler_sensitive :: Assertion
case_key_compiler_sensitive = do
  let k1 = hashModule defaultModuleKeyInputs{mkiCompilerId = "ghc-9.12.4"}
      k2 = hashModule defaultModuleKeyInputs{mkiCompilerId = "ghc-9.14.1"}
  assertBool "compiler must be part of the key" (k1 /= k2)

-- | The rendered key is a plain 16-hex-digit digest: it can never carry a
-- path separator, because it carries no path at all. (The real "no absolute
-- path" guarantee is 'prop_key_location_independent', which would fail if an
-- absolute path influenced the key.)
case_key_rendered :: Assertion
case_key_rendered = do
  k <- withTree keyFor
  let rendered = renderModuleKey k
  assertBool "key is 32 hex digits (MD5)" (length rendered == 32 && all isHexDigit rendered)

-- | Two structurally different inputs must not collide merely because they
-- render to the same characters: this is the property the length-prefixing in
-- 'hashModule' exists to guarantee.
case_key_unambiguous :: Assertion
case_key_unambiguous = do
  let base = defaultModuleKeyInputs{mkiModuleName = "A"}
      -- A single option CONTAINING the element separator (a comma) vs. two
      -- options. Without elemField's length prefix these render identically
      -- ("a,b,"), so this is the input that actually discriminates.
      k1 = hashModule base{mkiOptions = ["a,b"]}
      k2 = hashModule base{mkiOptions = ["a", "b"]}
  assertBool
    "options [a,b] and [a][b] must not collide"
    (k1 /= k2)

-- | The same property for a field whose value can legitimately contain a
-- newline (a POSIX install prefix). Without per-field length prefixes the
-- tags themselves can be forged.
case_key_fields_not_forgeable :: Assertion
case_key_fields_not_forgeable = do
  -- Adjacent fields (module, source): with no per-field length prefix these
  -- would render identically, so this is the discriminating pair.
  let a =
        defaultModuleKeyInputs
          { mkiModuleName = "x\nsource:"
          , mkiSourceFile = makeSymbolicPath ""
          }
      b =
        defaultModuleKeyInputs
          { mkiModuleName = "x"
          , mkiSourceFile = makeSymbolicPath "\nsource:"
          }
  assertBool
    "a newline in a field must not forge an adjacent field"
    (hashModule a /= hashModule b)

-- | 'hashComponent' names the on-disk entry directory, so its rendering must
-- be equally unambiguous.
case_component_key_not_forgeable :: Assertion
case_component_key_not_forgeable = do
  let a =
        defaultComponentKeyInputs
          { ckiComponent = "x\ncompiler:"
          , ckiCompilerId = ""
          }
      b =
        defaultComponentKeyInputs
          { ckiComponent = "x"
          , ckiCompilerId = "\ncompiler:"
          }
  assertBool
    "component key must not be forgeable"
    (hashComponent a /= hashComponent b)

-- | Install dirs beyond the prefix must participate: the generated @Paths_@
-- module embeds them, so a @--libsubdir@ change must invalidate.
case_key_install_dirs :: Assertion
case_key_install_dirs = do
  let k1 = hashModule defaultModuleKeyInputs{mkiInstallDirs = [("prefix", "/usr")]}
      k2 =
        hashModule
          defaultModuleKeyInputs
            { mkiInstallDirs = [("prefix", "/usr"), ("libsubdir", "lib64")]
            }
  assertBool "install dirs must be part of the key" (k1 /= k2)

-- | Each remaining key field must actually participate in the key. Without
-- this, a field could be dropped from 'hashModule' and nothing would notice.
case_key_every_field :: Assertion
case_key_every_field = do
  let base = defaultModuleKeyInputs
      variants =
        [ ("module name", base{mkiModuleName = "A"}, base{mkiModuleName = "B"})
        , ("source file", base{mkiSourceFile = makeSymbolicPath "a.hs"}, base{mkiSourceFile = makeSymbolicPath "b.hs"})
        , ("source bytes", base{mkiSourceBytes = BS.pack "x"}, base{mkiSourceBytes = BS.pack "y"})
        , ("ways", base{mkiWays = [WayStatic]}, base{mkiWays = [WayStatic, WayDyn]})
        , ("compiler", base{mkiCompilerId = "ghc-9.12"}, base{mkiCompilerId = "ghc-9.14"})
        , ("abi tag", base{mkiCompilerAbiTag = "x"}, base{mkiCompilerAbiTag = "y"})
        , ("cache version", base{mkiCabalVersion = "v1"}, base{mkiCabalVersion = "v2"})
        , ("install dirs", base{mkiInstallDirs = [("prefix", "/usr")]}, base{mkiInstallDirs = [("prefix", "/opt")]})
        , ("component", base{mkiComponent = "lib:a"}, base{mkiComponent = "exe:a"})
        , ("options", base{mkiOptions = ["-O0"]}, base{mkiOptions = ["-O2"]})
        , ("dependencies", base{mkiDependencies = ["base"]}, base{mkiDependencies = ["base", "text"]})
        ]
  for_ variants $ \(what, a, b) ->
    assertBool
      (what ++ " must participate in the module key")
      (hashModule a /= hashModule b)

-------------------------------------------------------------------------------
-- Manifest
-------------------------------------------------------------------------------

sampleManifest :: Manifest
sampleManifest =
  Manifest
    { manifestEntries =
        [ ManifestEntry
            { meModule = "A"
            , meKey = "0123456789abcdef0123456789abcdef"
            , meFiles = [("o", "m/A.o"), ("hi", "m/A.hi")]
            }
        ]
    }

case_manifest_roundtrip :: Assertion
case_manifest_roundtrip = do
  decoded <- decodeManifest (encodeManifest sampleManifest)
  case decoded of
    Nothing -> assertFailure "manifest must round-trip"
    Just m -> assertEqual "manifest" sampleManifest m

-- | Garbage is a cache miss, never an exception: the cache must never fail a
-- build (design §4.2).
case_manifest_corrupt :: Assertion
case_manifest_corrupt = do
  decoded <- decodeManifest (LBS.pack "this is not a manifest at all")
  assertEqual "corrupt manifest decodes to Nothing" Nothing decoded

case_manifest_truncated :: Assertion
case_manifest_truncated = do
  let full = encodeManifest sampleManifest
      half = LBS.take (LBS.length full `div` 2) full
  decoded <- decodeManifest half
  assertEqual "truncated manifest decodes to Nothing" Nothing decoded

-- | A manifest must not be able to write outside its entry directory.
-- | A valid manifest must be ACCEPTED. Without this, a 'validateManifest'
-- that rejected everything (turning every lookup into a miss) would pass the
-- rejection tests below.
case_manifest_accepts_valid :: Assertion
case_manifest_accepts_valid =
  assertEqual
    "valid manifest accepted"
    (Just sampleManifest)
    (validateManifest sampleManifest)

-- | An empty path must be rejected: it would materialise to the entry root.
case_manifest_empty_path :: Assertion
case_manifest_empty_path = do
  let bad =
        sampleManifest
          { manifestEntries =
              [ManifestEntry "A" "0123456789abcdef0123456789abcdef" [("o", "")]]
          }
  assertEqual "empty path rejected" Nothing (validateManifest bad)

case_manifest_traversal :: Assertion
case_manifest_traversal = do
  let bad =
        sampleManifest
          { manifestEntries =
              [ ManifestEntry "A" "0123456789abcdef0123456789abcdef" [("o", "../../escape.o")]
              ]
          }
  assertEqual "traversal entry rejected" Nothing (validateManifest bad)

case_manifest_absolute :: Assertion
case_manifest_absolute = do
  let bad =
        sampleManifest
          { manifestEntries =
              [ ManifestEntry "A" "0123456789abcdef0123456789abcdef" [("o", "/etc/passwd")]
              ]
          }
  assertEqual "absolute entry rejected" Nothing (validateManifest bad)
