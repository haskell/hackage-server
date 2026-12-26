{-# LANGUAGE TemplateHaskell #-}
module Distribution.Server.Features.Core.Types (
    AddPackageResult(..)
  , VersionUpload(..)
  ) where

import Distribution.Server.Framework.MemSize (MemSize(..), memSize3)
import Distribution.Server.Packages.Types (MetadataRevIx, UploadInfo)

import Distribution.Package (PackageId)

import Control.DeepSeq (NFData(..))
import Data.SafeCopy (base, deriveSafeCopy)

-- | The outcome of adding a package version.
data AddPackageResult
  = PackageAdded
    -- | This package version already exists.
  | PackageVersionExists
    -- | The versions of packages whose name equals this one modulo case are
    -- not the expected ones.
  | PackagesChangedModuloCase
  deriving (Eq, Show)

deriveSafeCopy 0 'base ''AddPackageResult

-- | When and by whom a revision of a package version was uploaded, without
-- its cabal file.
data VersionUpload = VersionUpload {
    versionUploadId       :: !PackageId
    -- | The number of the revision; the original upload is 0.
  , versionUploadRevision :: !MetadataRevIx
  , versionUploadInfo     :: !UploadInfo
  }
  deriving (Eq, Show)

instance MemSize VersionUpload where
  memSize (VersionUpload a b c) = memSize3 a b c

instance NFData VersionUpload where
  rnf (VersionUpload a _ _) = rnf a
