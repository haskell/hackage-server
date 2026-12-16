{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving, DeriveDataTypeable,
             StandaloneDeriving, TemplateHaskell, TypeFamilies,
             RecordWildCards #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  Distribution.Server.Packages.Types
-- Copyright   :  (c) David Himmelstrup 2005
-- License     :  BSD-like
--
-- Maintainer  :  lemmih@gmail.com
-- Stability   :  provisional
-- Portability :  portable
--
-- All data types for the entire cabal-install system gathered here to avoid some .hs-boot files.
-----------------------------------------------------------------------------
module Distribution.Server.Packages.Types where


import Distribution.Server.Framework (FromReqURI(..))
import Distribution.Server.Users.Types (UserId(..))
import Distribution.Server.Framework.BlobStorage (BlobId, BlobId_v0, BlobStorage)
import Distribution.Server.Framework.MemSize
import Distribution.Server.Util.Parse (unpackUTF8Strict)
import Distribution.Server.Features.Security.Orphans ()
import Distribution.Server.Features.Security.MD5
import Distribution.Server.Features.Security.SHA256
import qualified Distribution.Server.Framework.BlobStorage as BlobStorage

import Distribution.Package
         ( PackageIdentifier(..), Package(..) )
import Distribution.PackageDescription
         ( GenericPackageDescription(..))
import Distribution.PackageDescription.Parsec
         ( parseGenericPackageDescription, runParseResult )
import qualified Distribution.Server.Framework.ResponseContentTypes as Resource

import Data.Aeson (ToJSON)
import Data.Serialize (Serialize)
import Data.ByteString (StrictByteString)
import Data.ByteString.Lazy (LazyByteString, fromStrict)
import Data.Time.Clock (UTCTime(..))
import Data.SafeCopy
import qualified Data.ByteString.Lazy as BS.L
import qualified Data.Serialize       as Serialize
import qualified Data.Vector          as Vec

{-------------------------------------------------------------------------------
  Datatypes
-------------------------------------------------------------------------------}

-- | Cabal files are definitely small enough to use a strict ByteString.
-- This eliminates one possible source of issues with lazy IO.
newtype CabalFileText = CabalFileText { cabalFileByteString :: StrictByteString }
  deriving (Eq, MemSize)

-- | The information we keep about a particular version of a package.
--
-- Previous versions of this package name and version may exist as well.
-- We normally disallow re-uploading but may make occasional exceptions.
data PkgInfo = PkgInfo {
    pkgInfoId :: !PackageIdentifier,

    -- | The .cabal file text. This includes all revisions, indexed from the
    -- original vision (revision 0). This is always non-empty.
    --
    pkgMetadataRevisions :: !(Vec.Vector (CabalFileText, UploadInfo)),

    -- | The package .tar.gz file. This includes all revisions but is typically
    -- of length 1. It can be empty (to allow a multi-stage upload process, or
    -- perhaps in future for making an incomplete mirror, e.g. using archives
    -- of just the latest packages). The representation allows multiple versions
    -- but the normal policy is not to allow replacing the tarball.
    --
    pkgTarballRevisions :: !(Vec.Vector (PkgTarball, UploadInfo))

} deriving (Eq, Show)


data BlobInfo = BlobInfo {
    blobInfoId         :: !BlobId,
    blobInfoLength     :: !Int,
    blobInfoHashSHA256 :: !SHA256Digest
} deriving (Eq, Show)

blobInfoHashMD5 :: BlobInfo -> MD5Digest
blobInfoHashMD5 = BlobStorage.blobMd5Digest . blobInfoId

data PkgTarball =
    PkgTarball {
      pkgTarballGz   :: !BlobInfo,
      pkgTarballNoGz :: !BlobId
    }
  -- | Legacy PkgTarball info. Only here for migration purposes (the "proper"
  -- translation from PkgTarball_v1 to this PkgTarball requires access to the blob
  -- store and is therefore not pure.)
  | PkgTarball_v2_v1 PkgTarball_v1
  deriving (Eq, Show)

data PkgTarball_v1 = PkgTarball_v1 {
   v1_pkgTarballGz   :: !BlobId,
   v1_pkgTarballNoGz :: !BlobId
} deriving (Eq, Show)

data PkgTarball_v0 = PkgTarball_v0 !BlobId_v0 !BlobId_v0

-- | When and by whom something was uploaded.
data UploadInfo = UploadInfo
  { uploadInfoTime :: !UTCTime
  , uploadInfoUser :: !UserId
  }
  deriving (Eq, Ord, Show)

data MetadataRevision = MetadataRevision
  { metaRevCabalFile :: CabalFileText
  , metaRevUploadInfo :: UploadInfo
  }
  deriving stock Show

{-------------------------------------------------------------------------------
  MemCopy instances
-------------------------------------------------------------------------------}

instance MemSize PkgInfo where
    memSize (PkgInfo a b c) = memSize3 a b c

instance MemSize UploadInfo where
    memSize (UploadInfo a b) = memSize2 a b

instance MemSize PkgTarball where
    memSize (PkgTarball a b)     = memSize2 a b
    memSize (PkgTarball_v2_v1 a) = memSize a

instance MemSize PkgTarball_v1 where
    memSize (PkgTarball_v1 a b) = memSize2 a b

instance MemSize BlobInfo where
    memSize (BlobInfo a b c) = memSize3 a b c

{-------------------------------------------------------------------------------
  Other instances
-------------------------------------------------------------------------------}

instance Show CabalFileText where
    show cft = "CabalFileText (Data.ByteString.Lazy.Char8.pack (Distribution.Simple.Utils.toUTF8 " ++ show (cabalFileString cft) ++ "))"

instance Package PkgInfo where
    packageId = pkgInfoId

{-------------------------------------------------------------------------------
  Utility
-------------------------------------------------------------------------------}

newtype MetadataRevIx = MetadataRevIx { getMetadataRevIx :: Int }
  deriving newtype (Eq, Ord, Show, MemSize, Read, FromReqURI, ToJSON, Serialize)

instance SafeCopy MetadataRevIx where
    getCopy = contain Serialize.get
    putCopy = contain . Serialize.put
    errorTypeName _ = "MetadataRevIx"

newtype TarballRevIx = TarballRevIx { getTarballRevIx :: Int }
  deriving newtype (Eq, Ord, Show, MemSize, Read, FromReqURI, ToJSON, Serialize)

instance SafeCopy TarballRevIx where
    getCopy = contain Serialize.get
    putCopy = contain . Serialize.put
    errorTypeName _ = "TarballRevIx"

cabalFileString :: CabalFileText -> String
cabalFileString = unpackUTF8Strict . cabalFileByteString

pkgOriginalRevision :: PkgInfo -> MetadataRevision
pkgOriginalRevision = toMetadataRevision . Vec.head . pkgMetadataRevisions

pkgOriginalUploadInfo :: PkgInfo -> UploadInfo
pkgOriginalUploadInfo = metaRevUploadInfo . pkgOriginalRevision

pkgOriginalUploadTime :: PkgInfo -> UTCTime
pkgOriginalUploadTime = uploadInfoTime . pkgOriginalUploadInfo

pkgOriginalUploadUser :: PkgInfo -> UserId
pkgOriginalUploadUser = uploadInfoUser . pkgOriginalUploadInfo

pkgLatestRevision :: PkgInfo -> MetadataRevision
pkgLatestRevision = toMetadataRevision . Vec.last . pkgMetadataRevisions

pkgSpecificRevision :: PkgInfo -> MetadataRevIx -> Maybe MetadataRevision
pkgSpecificRevision pkg (MetadataRevIx revno)
  = fmap toMetadataRevision
  $ pkgMetadataRevisions pkg Vec.!? revno

pkgAllRevisionsCabalFiles :: PkgInfo -> [CabalFileText]
pkgAllRevisionsCabalFiles = fmap fst . Vec.toList . pkgMetadataRevisions

pkgSpecificTarball :: PkgInfo -> TarballRevIx -> Maybe (PkgTarball, UploadInfo)
pkgSpecificTarball pkg (TarballRevIx revno) = pkgTarballRevisions pkg Vec.!? revno

pkgAllTarballs :: PkgInfo -> [(PkgTarball, UploadInfo)]
pkgAllTarballs = Vec.toList . pkgTarballRevisions

pkgAllRevisionsUploadInfos :: PkgInfo -> [UploadInfo]
pkgAllRevisionsUploadInfos = fmap snd . Vec.toList . pkgMetadataRevisions

pkgLatestCabalFileText :: PkgInfo -> CabalFileText
pkgLatestCabalFileText = metaRevCabalFile . pkgLatestRevision

pkgLatestUploadInfo :: PkgInfo -> UploadInfo
pkgLatestUploadInfo = metaRevUploadInfo . pkgLatestRevision

pkgLatestUploadTime :: PkgInfo -> UTCTime
pkgLatestUploadTime = uploadInfoTime . pkgLatestUploadInfo

pkgLatestUploadUser :: PkgInfo -> UserId
pkgLatestUploadUser = uploadInfoUser . pkgLatestUploadInfo

pkgNumRevisions :: PkgInfo -> Int
pkgNumRevisions = Vec.length . pkgMetadataRevisions

pkgMaxRevision :: PkgInfo -> MetadataRevIx
pkgMaxRevision = MetadataRevIx . subtract 1 . pkgNumRevisions

-- | The latest tarball for a package (if any)
--
-- For packages with a @.cabal@ file but no tarball we return 'Nothing'.
-- For other package we return the latest tarball, corresponding upload info
-- and revision number. The revision number will normally be 1, but may be
-- higher if more tarballs were uploaded for this package (on the central
-- Hackage server we disallow this).
pkgLatestTarball :: PkgInfo -> Maybe (PkgTarball, UploadInfo, Int)
pkgLatestTarball pkginfo =
   if Vec.null tarballs
     then Nothing
     else let (tarball, ui) = Vec.last tarballs
          in Just (tarball, ui, Vec.length tarballs - 1)
  where
    tarballs = pkgTarballRevisions pkginfo

-- | The information held in a parsed .cabal file (used by cabal-install)
pkgDesc :: MetadataRevision -> GenericPackageDescription
pkgDesc = either (error . mappend "Internal error: ") id . pkgDescImpl

-- | The information held in a parsed .cabal file, with nicer failure
pkgDescMaybe :: MetadataRevision -> Maybe GenericPackageDescription
pkgDescMaybe = either (const Nothing) Just . pkgDescImpl


-- | The information held in a parsed .cabal file, with nicer failure
pkgDescImpl :: MetadataRevision -> Either String GenericPackageDescription
pkgDescImpl rev =
    case runParseResult $ parseGenericPackageDescription $
         cabalFileByteString $ metaRevCabalFile rev of
      -- We only make PkgInfos with parsable pkgDatas, so if it
      -- doesn't parse then something has gone wrong.
      (_, Left (_, es)) -> Left $ show es
      (_, Right x)     -> Right x


toCabalResource :: MetadataRevision -> Resource.CabalFile
toCabalResource (MetadataRevision fileRev ui) =
  Resource.CabalFile (fromStrict $ cabalFileByteString fileRev) $ uploadInfoTime ui

toMetadataRevision :: (CabalFileText, UploadInfo) -> MetadataRevision
toMetadataRevision = uncurry MetadataRevision

blobInfoFromBS :: BlobId -> LazyByteString -> BlobInfo
blobInfoFromBS blobId bs = BlobInfo {
      blobInfoId         = blobId
    , blobInfoLength     = fromIntegral $ BS.L.length bs
    , blobInfoHashSHA256 = sha256 bs
    }

blobInfoFromId :: BlobStorage -> BlobId -> IO BlobInfo
blobInfoFromId store blobId =
    blobInfoFromBS blobId <$> BlobStorage.fetch store blobId

{-------------------------------------------------------------------------------
  SafeCopy instances & migration
-------------------------------------------------------------------------------}

instance SafeCopy CabalFileText where
  putCopy (CabalFileText bs) = contain $ Serialize.put bs
  getCopy = contain $ CabalFileText <$> Serialize.get

instance SafeCopy PkgTarball_v0 where
    getCopy = contain Serialize.get
    putCopy = contain . Serialize.put

instance Serialize PkgTarball_v0 where
    put (PkgTarball_v0 a b) = Serialize.put a >> Serialize.put b
    get = PkgTarball_v0 <$> Serialize.get <*> Serialize.get

instance Migrate PkgTarball_v1 where
    type MigrateFrom PkgTarball_v1 = PkgTarball_v0
    migrate (PkgTarball_v0 a b) = PkgTarball_v1 (migrate a) (migrate b)

deriveSafeCopy 1 'base ''BlobInfo
deriveSafeCopy 2 'extension ''PkgTarball_v1

instance Migrate PkgTarball where
    type MigrateFrom PkgTarball = PkgTarball_v1
    migrate = PkgTarball_v2_v1

deriveSafeCopy 3 'extension ''PkgTarball

