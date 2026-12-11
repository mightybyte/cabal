{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RecordWildCards #-}

-- | Keying and manifest for the cross-checkout module build cache.
--
-- This module is deliberately pure: no IO beyond what the caller supplies, no
-- knowledge of GHC. It answers two questions:
--
--   * /may this cached module artifact be reusable here?/ ('ModuleKey')
--   * /what files does this cache entry contain?/ ('Manifest')
--
-- == Why the key is what it is
--
-- The key identifies a single module's compiled output. It deliberately does
-- @not@ include the interfaces of the module's dependencies. Cabal has no
-- module dependency graph (GHC owns it), and does not need one: GHC's @.hi@
-- interface fingerprints independently invalidate dependents on an interface
-- change. Excluding them is what makes per-module hits possible at all; a
-- module whose dependency changed is still a /hit/, and GHC then recompiles it.
--
-- Nothing here may include an absolute path. That is the entire basis of
-- cross-checkout reuse: two copies of one tree must key identically.
--
-- See the design, sections 4.1 and 4.2.
module Distribution.Utils.ModuleCache
  ( -- * Keys
    ModuleKey

    -- ** Constructing and rendering
  , hashModule
  , renderModuleKey
  , ModuleKeyInputs (..)
  , defaultModuleKeyInputs
  , WayTag (..)

    -- ** Component keys
  , hashComponent
  , ComponentKeyInputs (..)
  , defaultComponentKeyInputs

    -- * Manifests
  , Manifest (..)
  , ManifestEntry (..)
  , encodeManifest
  , decodeManifest
  , validateManifest
  ) where

import Prelude ()
import Distribution.Compat.Prelude
import Distribution.Simple.Utils (toUTF8BS)
import Distribution.Utils.Path (FileOrDir (File), Pkg, SymbolicPath, getSymbolicPath, makeSymbolicPath)

import qualified Data.ByteString as BS
import System.FilePath (isAbsolute, splitDirectories, takeDrive)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS

import Distribution.Utils.MD5 (MD5, md5, showMD5)
import Distribution.Utils.Structured
  ( structuredDecodeOrFailIO
  , structuredEncode
  )

-- | A module's cache key. Rendered as a hex digest via 'renderModuleKey'.
type ModuleKey = MD5

renderModuleKey :: ModuleKey -> String
renderModuleKey = showMD5

-- | Build-way tag.
--
-- A local mirror of @Distribution.Simple.BuildWay@ so that this module stays
-- free of a dependency on the build system. The order of constructors is
-- load-bearing only in that it must be stable.
data WayTag
  = WayStatic
  | WayDyn
  | WayProf
  | WayProfDyn
  deriving (Eq, Ord, Show, Read, Enum, Bounded, Generic)

instance Binary WayTag
instance Structured WayTag

-- | Everything that identifies one module's compiled output.
--
-- Every field is deliberately path-free, or is a package-relative path.
data ModuleKeyInputs = ModuleKeyInputs
  { mkiModuleName :: String
  -- ^ The module this artifact belongs to.
  , mkiSourceFile :: SymbolicPath Pkg File
  -- ^ Package-relative source path. Included so that moving a module to a
  -- different file invalidates its entry, but only in relative form.
  , mkiSourceBytes :: BS.ByteString
  -- ^ The module's actual source content.
  , mkiWays :: [WayTag]
  -- ^ Requested build ways. @-dynamic-too@ compiles two ways in one GHC run,
  -- so an entry is keyed by the whole set, not one way.
  , mkiCompilerId :: String
  -- ^ Compiler id, e.g. @ghc-9.12.4@.
  , mkiCompilerAbiTag :: String
  -- ^ ABI tag, distinguishing incompatible ABIs on the same platform.
  , mkiCabalVersion :: String
  -- ^ Bumped when this keying scheme changes, so old entries miss rather than
  -- being misinterpreted.
  , mkiInstallDirs :: [(String, FilePath)]
  -- ^ The configured install directories, as @(name, path)@: prefix, bindir,
  -- libdir, libsubdir, datadir, datasubdir, libexecdir, sysconfdir, ...
  --
  -- These are /not/ source paths, but they must be in the key: the generated
  -- @Paths_@ module embeds them as absolute strings, so a module that inlines
  -- @Paths_p.getDataDir@ would otherwise be served stale after a @--libsubdir@
  -- (or any other install-dir) change. Prefix alone is not enough.
  , mkiComponent :: String
  -- ^ Component identity (e.g. @p-1.0/lib:p@), so lib and exe entries for the
  -- same module name never collide.
  , mkiOptions :: [String]
  -- ^ Declared @hc-options@ / @cpp-options@ / extensions, already rendered.
  , mkiDependencies :: [String]
  -- ^ Declared package dependencies, already rendered.
  }

-- | Sensible empty inputs; tests and callers override what they care about.
defaultModuleKeyInputs :: ModuleKeyInputs
defaultModuleKeyInputs =
  ModuleKeyInputs
    { mkiModuleName = ""
    , mkiSourceFile = makeSymbolicPath ""
    , mkiSourceBytes = BS.empty
    , mkiWays = [WayStatic]
    , mkiCompilerId = ""
    , mkiCompilerAbiTag = ""
    , mkiCabalVersion = moduleCacheKeyVersion
    , mkiInstallDirs = []
    , mkiComponent = ""
    , mkiOptions = []
    , mkiDependencies = []
    }

-- | Bump when the keying scheme changes in a way that must invalidate entries.
moduleCacheKeyVersion :: String
moduleCacheKeyVersion = "module-cache-key-1"

-- | Compute a module's key.
--
-- The input is rendered to a canonical, length-prefixed form before hashing so
-- that, e.g., @options=["ab","c"]@ and @options=["a","bc"]@ differ.
hashModule :: ModuleKeyInputs -> ModuleKey
hashModule ModuleKeyInputs{..} =
  md5 (toUTF8BS (concatMap renderField rendered))
  where
    rendered =
      [ ("module", mkiModuleName)
      , ("source", getSymbolicPath mkiSourceFile)
      , ("srcbytes", BS8.unpack mkiSourceBytes)
      , ("ways", unwords (map show mkiWays))
      , ("compiler", mkiCompilerId)
      , ("abi", mkiCompilerAbiTag)
      , ("cachever", mkiCabalVersion)
      , ("installdirs", concatMap elemField [k ++ "=" ++ v | (k, v) <- mkiInstallDirs])
      , ("component", mkiComponent)
      , ("options", concatMap elemField mkiOptions)
      , ("deps", concatMap elemField mkiDependencies)
      ]

    -- Length-prefix every value so field concatenation is unambiguous.
    renderField :: (String, String) -> String
    renderField (k, v) = k ++ ":" ++ show (length v) ++ ":" ++ v ++ "\n"

    -- Length-prefix each element of a list field as well, so that an element
    -- containing the separator cannot forge an extra element.
    elemField :: String -> String
    elemField v = show (length v) ++ ":" ++ v ++ ","

-- | Everything that identifies a whole component's cache entry.
data ComponentKeyInputs = ComponentKeyInputs
  { ckiComponent :: String
  , ckiCompilerId :: String
  , ckiCompilerAbiTag :: String
  , ckiCabalVersion :: String
  , ckiInstallPrefix :: FilePath
  , ckiConfig :: [String]
  }

defaultComponentKeyInputs :: ComponentKeyInputs
defaultComponentKeyInputs =
  ComponentKeyInputs
    { ckiComponent = ""
    , ckiCompilerId = ""
    , ckiCompilerAbiTag = ""
    , ckiCabalVersion = moduleCacheKeyVersion
    , ckiInstallPrefix = ""
    , ckiConfig = []
    }

-- | Compute a component's key, used as the on-disk entry directory name.
hashComponent :: ComponentKeyInputs -> String
hashComponent ComponentKeyInputs{..} =
  showMD5 . md5 . toUTF8BS $
    concatMap
      renderField
      [ ("component", ckiComponent)
      , ("compiler", ckiCompilerId)
      , ("abi", ckiCompilerAbiTag)
      , ("cachever", ckiCabalVersion)
      , ("prefix", ckiInstallPrefix)
      , ("config", concatMap elemField ckiConfig)
      ]
  where
    renderField (k, v) = k ++ ":" ++ show (length v) ++ ":" ++ v ++ "\n"
    elemField v = show (length v) ++ ":" ++ v ++ ","

-------------------------------------------------------------------------------
-- Manifest
-------------------------------------------------------------------------------

-- | What a cache entry contains: one record per module, naming the artifacts
-- to materialise. All paths are entry-relative.
data Manifest = Manifest
  { manifestEntries :: [ManifestEntry]
  }
  deriving (Eq, Show, Generic)

instance Binary Manifest
instance Structured Manifest

data ManifestEntry = ManifestEntry
  { meModule :: String
  , meKey :: String
  , meFiles :: [(String, FilePath)]
  -- ^ @(suffix, entry-relative path)@ pairs, e.g. @("o", "m/A.o")@.
  }
  deriving (Eq, Show, Generic)

instance Binary ManifestEntry
instance Structured ManifestEntry

encodeManifest :: Manifest -> LBS.ByteString
encodeManifest = structuredEncode

-- | Decode a manifest. A corrupt or truncated manifest is a cache miss
-- (@Nothing@), never an error: the cache must never fail a build.
--
-- Note this must go through 'structuredDecodeOrFailIO', not
-- 'structuredDecode': the latter calls @error@ on a structure-hash mismatch
-- (such as a manifest written by a different Cabal version), which would
-- take down the build.
decodeManifest :: LBS.ByteString -> IO (Maybe Manifest)
decodeManifest bs = either (const Nothing) Just <$> structuredDecodeOrFailIO bs

-- | Reject a manifest whose paths could escape the entry directory.
--
-- This is a safety property, not a convenience: the manifest lives in a
-- user-writable directory, and materialisation must not be able to write
-- outside the cache entry or into @dist-newstyle@ at an attacker-chosen path.
validateManifest :: Manifest -> Maybe Manifest
validateManifest m
  | all entryOk (manifestEntries m) = Just m
  | otherwise = Nothing
  where
    entryOk ManifestEntry{..} = all (safePath . snd) meFiles

    safePath p =
      not (null p)
        && not (isAbsolute p)
        && all (/= "..") (splitDirectories p)
        -- A drive letter (Windows) is also absolute-ish.
        && takeDrive p == ""

