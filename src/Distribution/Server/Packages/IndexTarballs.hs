{-# LANGUAGE BangPatterns #-}
-- | Making the tarballs of the package index, as files on disk.
--
-- They are too large to keep in memory: together they contain every cabal file
-- more than once. So they are written one entry at a time.
--
-- Each time they are made, the three files go in a new directory, which only
-- gets its final name, a number, when it is complete. Along with them goes a
-- file with their sizes and hashes, so that the server can start with the
-- tarballs that are there and does not have to make or read them first.
module Distribution.Server.Packages.IndexTarballs (
    IndexSource(..),
    writeIndexTarballs,
    readIndexTarballs,
  ) where

import Distribution.Server.Features.Core.Types (IndexFile(..))
import Distribution.Server.Features.Security.MD5 (MD5Digest, md5digestFromBS)
import Distribution.Server.Features.Security.SHA256 (SHA256Digest, sha256digestFromBS)
import Distribution.Server.Framework.ResponseContentTypes
import Distribution.Server.Packages.Index
import Distribution.Server.Packages.Types (MetadataRevision)
import Distribution.Server.Users.Types (UserId, UserName)

import Distribution.Package (PackageId)

import qualified Codec.Archive.Tar as Tar
import qualified Codec.Compression.GZip as GZip
import qualified Codec.Compression.Zlib.Internal as ZlibI
import Control.Exception (bracket)
import Control.Monad (forM_, unless, when)
import qualified Crypto.Hash.MD5 as MD5
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BSL
import Data.IORef
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Serialize as Serialize
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import System.Directory
import System.FilePath ((</>))
import System.IO (Handle, IOMode(WriteMode), hClose, openBinaryFile)
import Text.Read (readMaybe)

-- | What the tarballs are made from.
data IndexSource = IndexSource {
    -- | Run an action for each file of the incremental index.
    sourceIndexFiles      :: (IndexFile -> IO ()) -> IO ()
    -- | Run an action for the latest revision of each package version.
  , sourceLatestRevisions :: (PackageId -> MetadataRevision -> IO ()) -> IO ()
  , sourceUserIdToName    :: UserId -> UserName
  }

legacyGzName, incremUnName, incremGzName, infoName :: FilePath
legacyGzName = "00-index.tar.gz"
incremUnName = "01-index.tar"
incremGzName = "01-index.tar.gz"
infoName     = "info"

type FileSummary = (Int, MD5Digest, SHA256Digest)

toIndexTarballInfo :: FilePath -> UTCTime -> FileSummary -> FileSummary -> FileSummary -> IndexTarballInfo
toIndexTarballInfo dir time (legacyLen, legacyMD5, legacySHA) (unLen, unMD5, unSHA) (gzLen, gzMD5, gzSHA) =
    IndexTarballInfo {
      indexTarballLegacyGz = TarballCompressed   (dir </> legacyGzName) legacyLen legacyMD5 legacySHA time
    , indexTarballIncremUn = TarballUncompressed (dir </> incremUnName) unLen     unMD5     unSHA     time
    , indexTarballIncremGz = TarballCompressed   (dir </> incremGzName) gzLen     gzMD5     gzSHA     time
    }

-- | The number and the directory of each complete set of tarballs, oldest first.
listGenerations :: FilePath -> IO [(Int, FilePath)]
listGenerations indexDir = do
    createDirectoryIfMissing True indexDir
    names <- listDirectory indexDir
    return $ sort [ (n, indexDir </> name) | name <- names, Just n <- [readMaybe name] ]

-- | The tarballs that were made last, if there are any.
readIndexTarballs :: FilePath -> IO (Maybe IndexTarballInfo)
readIndexTarballs indexDir = do
    generations <- listGenerations indexDir
    case reverse generations of
      []           -> return Nothing
      (_, dir) : _ -> do
        info <- BS.readFile (dir </> infoName)
        case Serialize.decode info of
          Left _ -> return Nothing -- it has another format
          Right (seconds, legacyGz, incremUn, incremGz) ->
            return $ Just $ toIndexTarballInfo dir
              (posixSecondsToUTCTime (fromRational seconds)) legacyGz incremUn incremGz

-- | Make new tarballs. Those from before the previous time are deleted; the
-- previous ones may still be in the process of being served.
writeIndexTarballs :: FilePath -> UTCTime -> IndexSource -> IO IndexTarballInfo
writeIndexTarballs indexDir time source = do
    old <- listGenerations indexDir
    let number = maximum (0 : map fst old) + 1
        dir    = indexDir </> show number
        tmpDir = indexDir </> "tmp"
    removePathForcibly tmpDir
    createDirectory tmpDir

    -- The legacy tarball only has the last version of each extra file
    extrasRef <- newIORef Map.empty
    (incremUn, incremGz) <-
      withFileSink (tmpDir </> incremUnName) $ \unSink ->
      withFileSink (tmpDir </> incremGzName) $ \gzSink -> do
        -- We use maximum compression here, because the order of the incremental
        -- tarball is less compression friendly.
        compress <- newCompressor GZip.defaultCompressParams { GZip.compressLevel = GZip.bestCompression } gzSink
        writeTar [putSink unSink, putCompressor compress] $ \putEntry ->
          sourceIndexFiles source $ \file -> do
            case file of
              IndexExtraFile path mtime content -> modifyIORef' extrasRef (Map.insert path (mtime, content))
              _ -> return ()
            mapM_ putEntry (incrementalEntry file)
        finishCompressor compress
        (,) <$> sinkSummary unSink <*> sinkSummary gzSink

    legacyGz <-
      withFileSink (tmpDir </> legacyGzName) $ \gzSink -> do
        -- We use the standard compression for the legacy tarball so that it is
        -- identical to what we served before the intro of the incremental tarball.
        compress <- newCompressor GZip.defaultCompressParams gzSink
        extras <- readIORef extrasRef
        writeTar [putCompressor compress] $ \putEntry -> do
          forM_ (Map.toList extras) $ \(path, (mtime, content)) ->
            mapM_ putEntry (legacyExtraEntry path mtime content)
          sourceLatestRevisions source $ \pkgid revision ->
            mapM_ putEntry (legacyEntry (sourceUserIdToName source) pkgid revision)
        finishCompressor compress
        sinkSummary gzSink

    BS.writeFile (tmpDir </> infoName) $
      Serialize.encode (toRational (utcTimeToPOSIXSeconds time), legacyGz, incremUn, incremGz)
    renameDirectory tmpDir dir
    forM_ (drop 1 (reverse old)) $ removePathForcibly . snd
    return $ toIndexTarballInfo dir time legacyGz incremUn incremGz

-- | Write a tarball, given the entries one at a time.
writeTar :: [ByteString -> IO ()] -> ((Tar.Entry -> IO ()) -> IO ()) -> IO ()
writeTar outputs withEntries = do
    withEntries $ \entry -> do
      -- The end of a tarball is marked with two empty blocks
      let tarball = Tar.write [entry]
      put (BSL.toStrict (BSL.take (BSL.length tarball - 1024) tarball))
    put (BS.replicate 1024 0)
  where
    put !bytes = forM_ outputs ($ bytes)

------------------------------------------------------------------------
-- Files, along with their size and hashes
--

data FileSink = FileSink !Handle !(IORef (Int, MD5.Ctx, SHA256.Ctx))

withFileSink :: FilePath -> (FileSink -> IO a) -> IO a
withFileSink path action = bracket (openBinaryFile path WriteMode) hClose $ \h ->
    action . FileSink h =<< newIORef (0, MD5.init, SHA256.init)

putSink :: FileSink -> ByteString -> IO ()
putSink (FileSink h ref) bytes = do
    BS.hPut h bytes
    (len, md5Ctx, sha256Ctx) <- readIORef ref
    let !len'       = len + BS.length bytes
        !md5Ctx'    = MD5.update md5Ctx bytes
        !sha256Ctx' = SHA256.update sha256Ctx bytes
    writeIORef ref (len', md5Ctx', sha256Ctx')

sinkSummary :: FileSink -> IO FileSummary
sinkSummary (FileSink _ ref) = do
    (len, md5Ctx, sha256Ctx) <- readIORef ref
    let !md5Digest    = md5digestFromBS (MD5.finalize md5Ctx)
        !sha256Digest = sha256digestFromBS (SHA256.finalize sha256Ctx)
    return (len, md5Digest, sha256Digest)

------------------------------------------------------------------------
-- Compression
--

data Compressor = Compressor !FileSink !(IORef (ByteString -> IO (ZlibI.CompressStream IO)))

newCompressor :: GZip.CompressParams -> FileSink -> IO Compressor
newCompressor params sink = do
    ref <- newIORef (\_ -> fail "compressor used before its start")
    let compress = Compressor sink ref
    _ <- runCompressor compress (ZlibI.compressIO ZlibI.gzipFormat params)
    return compress

putCompressor :: Compressor -> ByteString -> IO ()
putCompressor compress@(Compressor _ ref) bytes =
    -- An empty input would mean the end
    when (not (BS.null bytes)) $ do
      supply <- readIORef ref
      _ <- runCompressor compress =<< supply bytes
      return ()

finishCompressor :: Compressor -> IO ()
finishCompressor compress@(Compressor _ ref) = do
    supply <- readIORef ref
    atEnd <- runCompressor compress =<< supply BS.empty
    -- It can ask for input a few times more, before all output is written
    unless atEnd $ finishCompressor compress

-- Write the available output, up to where more input is needed or to the end.
-- Returns whether it is at the end.
runCompressor :: Compressor -> ZlibI.CompressStream IO -> IO Bool
runCompressor (Compressor sink ref) = go
  where
    go (ZlibI.CompressInputRequired supply)      = writeIORef ref supply >> return False
    go (ZlibI.CompressOutputAvailable out next)  = putSink sink out >> next >>= go
    go ZlibI.CompressStreamEnd                   = return True
