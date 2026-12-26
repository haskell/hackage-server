module Main where

import qualified Codec.Archive.Tar as Tar
import qualified Codec.Archive.Tar.Entry as Tar
import qualified Codec.Compression.GZip as GZip
import Control.Monad (forM_)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString.Lazy.Char8 as BSL8
import Data.Maybe (mapMaybe)
import Data.Time (UTCTime(UTCTime), fromGregorian)
import System.Directory (createDirectory, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import Distribution.Package (PackageIdentifier(..), mkPackageName)
import Distribution.Server.Features.Core.Types (IndexFile(..))
import Distribution.Server.Features.Security.MD5 (md5)
import Distribution.Server.Features.Security.SHA256 (sha256)
import Distribution.Server.Framework.ResponseContentTypes
import Distribution.Server.Packages.Index (incrementalEntry)
import Distribution.Server.Packages.IndexTarballs
import Distribution.Server.Packages.Types
import Distribution.Server.Users.Types (UserId(..), UserName(..))
import Distribution.Version (mkVersion)

import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

time :: UTCTime
time = UTCTime (fromGregorian 2020 1 1) 0

-- | Bytes that hardly compress, so that a lot of output is left at the end
noise :: Int -> BS.ByteString
noise n = fst $ BS.unfoldrN n (\x -> let x' = (x * 1103515245 + 12345) `mod` 2147483648
                                     in Just (fromIntegral (x' `div` 65536), x')) (n :: Int)

indexFiles :: [IndexFile]
indexFiles =
  [ IndexExtraFile "foo/preferred-versions" time (BSL8.pack "old") ] ++
  [ IndexCabalFile (PackageIdentifier (mkPackageName "foo") (mkVersion [v])) time (UserId 1) (UserName "user")
      (CabalFileText (noise (v * 50000)))
  | v <- [1 .. 12] ] ++
  [ IndexExtraFile "foo/preferred-versions" time (BSL8.pack "new") ]

source :: IndexSource
source = IndexSource {
    sourceIndexFiles      = forM_ indexFiles
  , sourceLatestRevisions = \action -> sequence_
      [ action pkgid (MetadataRevision cabalfile (UploadInfo time userid))
      | IndexCabalFile pkgid _ userid _ cabalfile <- indexFiles ]
  , sourceUserIdToName    = const (UserName "renamed")
  }

entriesOf :: BSL.ByteString -> [(FilePath, BSL.ByteString, String)]
entriesOf bytes =
  [ (Tar.entryPath entry, content, Tar.ownerName (Tar.entryOwnership entry))
  | entry <- Tar.foldEntries (:) [] (error . show) (Tar.read bytes)
  , Tar.NormalFile content _ <- [Tar.entryContent entry] ]

allTests :: TestTree
allTests = testGroup "IndexTarballsTest"
  [ testCase "the tarballs are complete" $ withSystemTempDirectory "index" $ \dir -> do
      info <- writeIndexTarballs dir time source
      incrementalTar <- BSL.readFile (tarFile (indexTarballIncremUn info))
      assertEqual "incremental" (Tar.write (mapMaybe incrementalEntry indexFiles)) incrementalTar
      incrementalGz <- BSL.readFile (tarGzFile (indexTarballIncremGz info))
      assertEqual "incremental, compressed" incrementalTar (GZip.decompress incrementalGz)
      legacyGz <- BSL.readFile (tarGzFile (indexTarballLegacyGz info))
      assertEqual "legacy"
        ( ("foo/preferred-versions", BSL8.pack "new", "")
        : [ ("foo/" ++ show v ++ "/foo.cabal", BSL.fromStrict (noise (v * 50000)), "renamed") | v <- [1 .. 12 :: Int] ] )
        (entriesOf (GZip.decompress legacyGz))

  , testCase "the sizes and hashes are right" $ withSystemTempDirectory "index" $ \dir -> do
      info <- writeIndexTarballs dir time source
      let check gz = do
            bytes <- BSL.readFile (tarGzFile gz)
            assertEqual "compressed" (fromIntegral (BSL.length bytes), md5 bytes, sha256 bytes)
                                     (tarGzLength gz, tarGzHashMD5 gz, tarGzHashSHA256 gz)
      check (indexTarballLegacyGz info)
      check (indexTarballIncremGz info)
      let un = indexTarballIncremUn info
      bytes <- BSL.readFile (tarFile un)
      assertEqual "uncompressed" (fromIntegral (BSL.length bytes), md5 bytes, sha256 bytes)
                                 (tarLength un, tarHashMD5 un, tarHashSHA256 un)

  , testCase "the last complete tarballs are found again" $ withSystemTempDirectory "index" $ \dir -> do
      assertEqual "none yet" Nothing . fmap summary =<< readIndexTarballs dir
      _ <- writeIndexTarballs dir time source { sourceIndexFiles = \_ -> return () }
      info <- writeIndexTarballs dir time source
      -- what is left if the server stops while it makes new ones
      createDirectory (dir </> "tmp")
      BS.writeFile (dir </> "tmp" </> "01-index.tar") (BS8.pack "incomplete")
      assertEqual "same as written" (Just (summary info)) . fmap summary =<< readIndexTarballs dir

  , testCase "only the previous tarballs are kept" $ withSystemTempDirectory "index" $ \dir -> do
      forM_ [1 .. 3 :: Int] $ \_ -> writeIndexTarballs dir time source
      assertEqual "directories" 2 . length =<< listDirectory dir
  ]
  where
    summary info =
      let un = indexTarballIncremUn info
      in ( tarFile un, tarLength un, tarHashMD5 un, tarHashSHA256 un, tarModified un
         , tarGzFile (indexTarballIncremGz info), tarGzFile (indexTarballLegacyGz info) )

main :: IO ()
main = defaultMain allTests
