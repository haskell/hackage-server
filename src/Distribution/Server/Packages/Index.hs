{-# LANGUAGE PatternSynonyms #-}  -- for importing constructors
{-# LANGUAGE TemplateHaskell #-}

module Distribution.Server.Packages.Index (
    TarIndexEntry(..),
    incrementalEntry,
    legacyEntry,
    legacyExtraEntry,
  ) where

import qualified Codec.Archive.Tar       as Tar
import qualified Codec.Archive.Tar.Entry as Tar
import Distribution.Server.Framework.MemSize

import Distribution.Server.Features.Core.Types (IndexFile(..))
import Distribution.Server.Packages.Types
         ( CabalFileText(..), UploadInfo(..), MetadataRevision(..)
         , TarballRevIx, MetadataRevIx )
import Distribution.Server.Packages.Metadata
import Distribution.Server.Users.Types
         ( UserId(..), UserName(..) )

import Distribution.Text
         ( display )
import Distribution.Types.PackageName
import Distribution.Package
         ( PackageId, packageName, packageVersion )
import Data.Time.Clock
         ( UTCTime )
import Data.Time.Clock.POSIX
         ( utcTimeToPOSIXSeconds )
import Data.Int (Int64)
import Data.SafeCopy (base, deriveSafeCopy)

import Data.ByteString.Lazy (LazyByteString, fromStrict)
import System.FilePath.Posix


-- | Entries used to construct the contents of the hackage index tarball
--
data TarIndexEntry =
    -- | Package cabal files
    --
    -- We keep a copy of the UserName because usernames can change (and if they
    -- do, old entries in the index should remain the same); similarly, we
    -- keep a copy of the upload time because the upload time of a package
    -- can also be changed (this is used during mirroring, for instance).
    --
    -- The UTCTime and userName are used as file metadata in the tarball.
    CabalFileEntry !PackageId !MetadataRevIx !UTCTime !UserId !UserName

    -- | Package metadata
    --
    -- We add these whenever a new package tarball is uploaded.
    --
    -- This metadata entry can be for any revision of the packages
    -- (not necessarily the latest) so we need to know the revision number.
    --
    -- Although we do not currently allow to change the upload time for package
    -- tarballs, but I'm not sure why not (TODO) and it's conceivable we may
    -- change this, so we record the original upload time.
  | MetadataEntry !PackageId !TarballRevIx !UTCTime

    -- | Additional entries that we add to the tarball
    --
    -- This is currently used for @preferred-versions@.
  | ExtraEntry !FilePath !LazyByteString !UTCTime
  deriving (Eq, Show)

instance MemSize TarIndexEntry where
  memSize (CabalFileEntry a b c d e) = memSize5 a b c d e
  memSize (MetadataEntry  a b c)   = memSize3 a b c
  memSize (ExtraEntry     a b c)   = memSize3 a b c

deriveSafeCopy 0 'base ''TarIndexEntry

-- | A file of the incremental index as an entry of its tarball. It has the
-- modification time and uploading user from the update log.
incrementalEntry :: IndexFile -> Maybe Tar.Entry
incrementalEntry file = case file of
    IndexCabalFile pkgid time userid username cabalfile ->
      setTimeAndOwner time userid username <$>
        fileEntry (cabalFilePath pkgid) (fromStrict (cabalFileByteString cabalfile))
    IndexPackageMetadata pkgid revision time tarball ->
      let (path, content) = computePkgMetadata pkgid revision tarball
      in setTimeAndOwner time (UserId 0) (UserName "Hackage") <$> fileEntry path content
    IndexExtraFile path time content ->
      setTimeAndOwner time (UserId 0) (UserName "Hackage") <$> fileEntry path content
  where
    setTimeAndOwner time (UserId uid) (UserName username) entry =
      entry {
        Tar.entryTime      = utcToUnixTime time,
        Tar.entryOwnership = Tar.Ownership {
          Tar.ownerName = username,
          Tar.groupName = "Hackage",
          Tar.ownerId = uid,
          Tar.groupId = 0
        }
      }

-- | The latest revision of a package version as an entry of the legacy index
-- tarball, with the current name of the user who uploaded it.
--
-- \"Legacy\" here refers to prior to the introduction of the incremental
-- index. That tarball contains the packages in order of packages\/versions
-- (for better compression), after at most one preferred-version per package
-- (important because of a bug in cabal which would otherwise merge all
-- preferred-versions files for a package), and does not contain the TUF files.
legacyEntry :: (UserId -> UserName) -> PackageId -> MetadataRevision -> Maybe Tar.Entry
legacyEntry userIdToName pkgid (MetadataRevision cabalfile (UploadInfo time userid)) =
    setTimeAndOwner <$> fileEntry (cabalFilePath pkgid) (fromStrict (cabalFileByteString cabalfile))
  where
    setTimeAndOwner entry =
      entry {
        Tar.entryTime      = utcToUnixTime time,
        Tar.entryOwnership = Tar.Ownership {
          Tar.ownerName = display (userIdToName userid),
          Tar.groupName = "Hackage",
          Tar.ownerId = 0,
          Tar.groupId = 0
        }
      }

-- | An extra file as an entry of the legacy index tarball.
legacyExtraEntry :: FilePath -> UTCTime -> LazyByteString -> Maybe Tar.Entry
legacyExtraEntry path time content =
    (\entry -> entry { Tar.entryTime = utcToUnixTime time }) <$> fileEntry path content

fileEntry :: FilePath -> LazyByteString -> Maybe Tar.Entry
fileEntry path content = case Tar.toTarPath False path of
    Left _        -> Nothing
    Right tarPath -> Just (Tar.fileEntry tarPath content)

cabalFilePath :: PackageId -> FilePath
cabalFilePath pkgid = pkgname </> display (packageVersion pkgid) </> pkgname <.> "cabal"
  where
    pkgname = unPackageName (packageName pkgid)

utcToUnixTime :: UTCTime -> Int64
utcToUnixTime = truncate . utcTimeToPOSIXSeconds
