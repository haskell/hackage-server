{-# LANGUAGE RankNTypes #-}

module Distribution.Server.Features.Core.Store
  ( Backend(..)
  , Store(..)
  , RecentPackageVersions(..)
  , AddPackageResult(..)
  , VersionUpload(..)
  , IndexFile(..)
  ) where

import Distribution.Server.Framework (AbstractStateComponent, MemSize(..), memSize2)
import Distribution.Server.Features.Core.Types (AddPackageResult(..), IndexFile(..), VersionUpload(..))
import Distribution.Server.Packages.Index (TarIndexEntry)
import Distribution.Server.Packages.Types
import Distribution.Server.Users.Types (UserId, UserName)
import Distribution.Server.Users.Users (Users)

import Distribution.Package (PackageId, PackageName)

import Control.DeepSeq (NFData(..))
import Control.Monad.Trans (MonadIO)
import Data.Map (Map)
import Data.Time.Clock (UTCTime)

data Backend = Backend {
    backendStore   :: Store
  , backendState   :: [AbstractStateComponent]
    -- | Bring existing state up to date, given a way to get the user
    -- database (only needed by some migrations). Run once at startup,
    -- before the feature is used.
  , backendMigrate :: IO Users -> IO ()
  }

data Store = Store {
    -- | Run an action for each file of the incremental index, in order, all from
    -- the same state of the package database. The index is large, so a backend
    -- should not have all of it in memory at once.
    forIndexFiles          :: forall m. MonadIO m => (IndexFile -> IO ()) -> m ()
    -- | Run an action for the latest revision of every package version, ordered
    -- by name and then by version. The same goes for this.
  , forLatestRevisions     :: forall m. MonadIO m => (PackageId -> MetadataRevision -> IO ()) -> m ()
  , lookupPackageName      :: forall m. MonadIO m => PackageName -> m [PkgInfo]
  , lookupPackageId        :: forall m. MonadIO m => PackageId -> m (Maybe PkgInfo)
    -- | The given packages that exist, with all their versions.
  , lookupPackageNames     :: forall m. MonadIO m => [PackageName] -> m (Map PackageName [PkgInfo])
    -- | Every version of every package whose name equals the given one
    -- ignoring case, including the given name itself if it exists.
  , lookupPackageNameModuloCase :: forall m. MonadIO m => PackageName -> m [PkgInfo]
  , latestPackages         :: forall m. MonadIO m => m [PkgInfo]
    -- | Every package name, in ascending order.
  , allPackageNames        :: forall m. MonadIO m => m [PackageName]
    -- | Every package version, ordered by name and then by version.
  , allPackageIds          :: forall m. MonadIO m => m [PackageId]
    -- | The number of distinct package names, not package versions.
  , countPackages          :: forall m. MonadIO m => m Int
    -- | Package versions whose latest upload or revision is after the first
    -- time and no later than the second.
  , latestUploadsBetween   :: forall m. MonadIO m => UTCTime -> UTCTime -> m [PkgInfo]
    -- | The latest revision of every package version, ordered by name and then
    -- by version.
  , latestRevisions        :: forall m. MonadIO m => m [VersionUpload]
  , recentPackageVersions  :: forall m. MonadIO m => m RecentPackageVersions
    -- | Add a new package version, but only if the versions of packages whose
    -- name equals its name modulo case are exactly the given ones: the ones
    -- the caller checked the upload against.
  , addPackage             :: forall m. MonadIO m => PkgInfo -> UploadInfo -> UserName -> [TarIndexEntry] -> [PackageId] -> m AddPackageResult
  , deletePackage          :: forall m. MonadIO m => PackageId -> m (Maybe PkgInfo)
    -- | Add a revision sent by a mirror client, creating the package version if
    -- it does not exist. Returns the old package info, if any, and the new.
  , addMirroredRevision    :: forall m. MonadIO m => PackageId -> CabalFileText -> UploadInfo -> UserName -> m (Maybe PkgInfo, PkgInfo)
    -- | Add a revision to an existing package version, but only if it has
    -- exactly the given number of revisions: the ones the caller checked the
    -- new revision against. Returns the old and new package info if it did.
  , addPackageRevisionIfLatest :: forall m. MonadIO m => PackageId -> Int -> CabalFileText -> UploadInfo -> UserName -> m (Maybe (PkgInfo, PkgInfo))
  , addPackageTarball      :: forall m. MonadIO m => PackageId -> PkgTarball -> UploadInfo -> m (Maybe (PkgInfo, PkgInfo))
  , setPackageUploader     :: forall m. MonadIO m => PackageId -> UserId -> m (Maybe (PkgInfo, PkgInfo))
  , setPackageUploadTime   :: forall m. MonadIO m => PackageId -> UTCTime -> m (Maybe (PkgInfo, PkgInfo))
  , addOtherIndexEntry     :: forall m. MonadIO m => TarIndexEntry -> m ()
  }

-- | The uploads and revisions that the recent uploads and recent revisions
-- lists show, both read from the same state of the package database.
data RecentPackageVersions = RecentPackageVersions {
    -- | The original upload of every package version, newest first.
    recentPackageVersionsUploads   :: [VersionUpload]
    -- | The latest revision of every package version with more than one,
    -- newest first.
  , recentPackageVersionsRevisions :: [VersionUpload]
  }

instance NFData RecentPackageVersions where
  rnf (RecentPackageVersions uploads revisions) = rnf uploads `seq` rnf revisions

instance MemSize RecentPackageVersions where
  memSize (RecentPackageVersions uploads revisions) = memSize2 uploads revisions
