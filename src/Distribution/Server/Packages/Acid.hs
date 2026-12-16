{-# LANGUAGE TemplateHaskell, TypeFamilies, RecordWildCards #-}
-- The SafeCopy instances here are orphans on purpose: how packages are
-- serialised is part of the acid-state backend, not of the types.
{-# OPTIONS_GHC -Wno-orphans #-}

-- | How acid-state stores 'PkgInfo': its 'SafeCopy' instances, and the older
-- stored forms it migrates from. Nothing outside the acid backend should need
-- this module.
module Distribution.Server.Packages.Acid () where

import Distribution.Server.Prelude

import Distribution.Server.Framework.Instances (PackageIdentifier_v0)
import Distribution.Server.Packages.Types
import Distribution.Server.Users.Types (UserId(..))

import Distribution.Package

import Data.SafeCopy
import Data.Serialize (Serialize)
import Data.Time.Clock (UTCTime(..))
import Data.Time.Calendar (Day(..))
import qualified Data.Serialize as Serialize
import qualified Data.Vector    as Vec

data PkgInfo_v2 = PkgInfo_v2 {
    v2_pkgInfoId            :: !PackageIdentifier,
    v2_pkgMetadataRevisions :: !(Vec.Vector (CabalFileText, OldUploadInfo)),
    v2_pkgTarballRevisions  :: !(Vec.Vector (PkgTarball, OldUploadInfo))
}

data PkgInfo_v1 = PkgInfo_v1 {
    v1_pkgInfoId     :: !PackageIdentifier,
    v1_pkgData       :: !CabalFileText,
    v1_pkgTarball    :: ![(PkgTarball, OldUploadInfo)],
    v1_pkgDataOld    :: ![(CabalFileText, OldUploadInfo)],
    v1_pkgUploadData :: !OldUploadInfo
}

data PkgInfo_v0 = PkgInfo_v0  !PackageIdentifier_v0 !CabalFileText
                              ![(PkgTarball_v0, UploadInfo_v0)]
                              ![(CabalFileText, UploadInfo_v0)]
                              !UploadInfo_v0

-- | How upload info appears in old stored forms of 'PkgInfo'.
type OldUploadInfo = (UTCTime, UserId)

fromOldUploadInfo :: OldUploadInfo -> UploadInfo
fromOldUploadInfo (time, user) = UploadInfo time user

type UploadInfo_v0 = (UTCTime_v0, UserId_v0)

newtype UTCTime_v0 = UTCTime_v0 UTCTime
newtype UserId_v0 = UserId_v0 Int

instance Serialize UTCTime_v0 where
  put (UTCTime_v0 time) = do
    Serialize.put (toModifiedJulianDay $ utctDay time)
    Serialize.put (toRational $ utctDayTime time)
  get = do
    day  <- Serialize.get
    secs <- Serialize.get
    return (UTCTime_v0 (UTCTime (ModifiedJulianDay day) (fromRational secs)))

instance Serialize UserId_v0 where
  put (UserId_v0 x) = Serialize.put x
  get = UserId_v0 <$> Serialize.get


instance SafeCopy  PkgInfo_v0 where
    getCopy = contain Serialize.get
    putCopy = contain . Serialize.put

instance Serialize PkgInfo_v0 where
    put (PkgInfo_v0 a (CabalFileText b) c d e) =
         Serialize.put a
      >> Serialize.put b
      >> Serialize.put c
      >> Serialize.put [ (bs, uinf) | (CabalFileText bs, uinf) <- d ]
      >> Serialize.put e
    get = PkgInfo_v0 <$>
         Serialize.get
     <*> (CabalFileText <$> Serialize.get)
     <*> Serialize.get
     <*> (map (\(bs,uinf) -> (CabalFileText bs, uinf)) <$> Serialize.get)
     <*> Serialize.get

instance Migrate PkgInfo_v1 where
    type MigrateFrom PkgInfo_v1 = PkgInfo_v0
    migrate (PkgInfo_v0 a b c d e) =
      PkgInfo_v1 (migrate a) b
                 [ (migrate (migrate pt), migrateUploadInfo ui) | (pt, ui) <- c ]
                 [ (cf, migrateUploadInfo ui) | (cf, ui) <- d ]
                 (migrateUploadInfo e)
      where
        migrateUploadInfo (UTCTime_v0 ts, UserId_v0 uid) = (ts, UserId uid)

deriveSafeCopy 2 'extension ''PkgInfo_v1

instance Migrate PkgInfo_v2 where
    type MigrateFrom PkgInfo_v2 = PkgInfo_v1
    migrate (PkgInfo_v1 {..}) =
      PkgInfo_v2 {
        v2_pkgInfoId            = v1_pkgInfoId,
        -- This migration was wrong. It put the revisions in the wrong order.
        -- This mistake is corrected in the subsequent migration.
        v2_pkgMetadataRevisions = Vec.fromList ((v1_pkgData, v1_pkgUploadData)
                                                :v1_pkgDataOld),
        v2_pkgTarballRevisions  = Vec.fromList v1_pkgTarball
      }

deriveSafeCopy 3 'extension ''PkgInfo_v2

instance Migrate PkgInfo where
    type MigrateFrom PkgInfo = PkgInfo_v2
    migrate (PkgInfo_v2 {..}) =
      PkgInfo {
        pkgInfoId            = v2_pkgInfoId,
        -- Fix the previous migration that put all the revisions in reverse.
        -- We'll sort by upload time, in case there have been any new
        -- revisions added in the meantime.
        pkgMetadataRevisions = Vec.fromList
                             $ sortBy (comparing (uploadInfoTime . snd))
                             $ map (fmap fromOldUploadInfo)
                             $ Vec.toList v2_pkgMetadataRevisions,
        pkgTarballRevisions  = fmap (fmap fromOldUploadInfo) v2_pkgTarballRevisions
      }

-- | Encoded exactly as the 'OldUploadInfo' tuple it replaced (safecopy's
-- pair instance: version 0, then each field), so stored state and event logs
-- are unchanged.
instance SafeCopy UploadInfo where
    getCopy = contain $ UploadInfo <$> safeGet <*> safeGet
    putCopy (UploadInfo time user) = contain $ safePut time >> safePut user
    errorTypeName _ = "UploadInfo"

deriveSafeCopy 4 'extension ''PkgInfo

