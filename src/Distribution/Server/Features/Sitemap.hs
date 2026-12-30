{-# LANGUAGE RecordWildCards, NamedFieldPuns, RecursiveDo #-}
{-# LANGUAGE TupleSections #-}

module Distribution.Server.Features.Sitemap (
  SitemapFeature(..)
, initSitemapFeature
  ) where

import Distribution.Server.Framework

import Distribution.Server.Features.Sitemap.Functions

import Distribution.Server.Features.Core
import Distribution.Server.Features.Documentation
import Distribution.Server.Features.Tags

import Distribution.Package
import Distribution.Text (display)
import Distribution.Server.Packages.Types

import qualified Data.Map  as Map
import qualified Data.Text as T
import Data.ByteString.Lazy (ByteString)
import Data.Time.Clock (UTCTime(..), getCurrentTime)
import Data.Time.Calendar (showGregorian)
import Network.URI
import Control.DeepSeq
import Text.Read
import Data.Function (on)
import Data.List (groupBy)
import Data.List.Split
import Distribution.Server.Framework.BlobStorage
import Distribution.Server.Features.TarIndexCache
import qualified Data.TarIndex as Tar
import System.FilePath (takeExtension)

data Sitemap
  = Sitemap
    { sitemapIndex :: XMLResponse
    , sitemaps     :: [XMLResponse]
    }

instance NFData Sitemap where
  rnf (Sitemap i s) = rnf i `seq` rnf s

instance MemSize Sitemap where
  memSize (Sitemap i s) = memSize2 i s

data SitemapFeature = SitemapFeature {
  sitemapFeatureInterface :: HackageFeature
}

instance IsHackageFeature SitemapFeature where
  getFeatureInterface = sitemapFeatureInterface

initSitemapFeature :: ServerEnv
                   -> IO ( CoreFeature
                      -> DocumentationFeature
                      -> TagsFeature
                      -> TarIndexCacheFeature
                      -> IO SitemapFeature)

initSitemapFeature env@ServerEnv{ serverCacheDelay,
                                  serverVerbosity = verbosity} = do
  initTime <- getCurrentTime

  return $ \coref@CoreFeature{..}
            docsCore@DocumentationFeature{..}
            tagsf@TagsFeature{..}
            tarf@TarIndexCacheFeature{..} -> do

    rec let (feature, updateSitemapCache) =
              sitemapFeature env coref docsCore tagsf tarf
                             initTime sitemapCache

        sitemapCache <- newAsyncCacheNF updateSitemapCache
                          defaultAsyncCachePolicy {
                            asyncCacheName         = "sitemap.xml",
                            asyncCacheUpdateDelay  = serverCacheDelay,
                            asyncCacheSyncInit     = False,
                            asyncCacheLogVerbosity = verbosity
                          }

    return feature

sitemapFeature  :: ServerEnv
                -> CoreFeature
                -> DocumentationFeature
                -> TagsFeature
                -> TarIndexCacheFeature
                -> UTCTime
                -> AsyncCache Sitemap
                -> (SitemapFeature, IO Sitemap)
sitemapFeature  ServerEnv{..}
                CoreFeature{..}
                DocumentationFeature{..}
                TagsFeature{..}
                TarIndexCacheFeature{cachedTarIndex}
                initTime
                sitemapCache
  = (SitemapFeature{..}, updateSitemapCache)
  where

    sitemapFeatureInterface = (emptyHackageFeature "sitemap") {
      featureResources  = [ xmlSitemapIndexResource, xmlSitemapResource ]
      , featureState    = []
      , featureDesc     = "Provides sitemap for search engines"
      , featureCaches   =
          [ CacheComponent {
              cacheDesc       = "sitemap",
              getCacheMemSize = memSize <$> readAsyncCache sitemapCache
            }
          ]
      , featurePostInit = do
          syncAsyncCache sitemapCache
          addCronJob serverCron CronJob {
            cronJobName      = "regenerate the cached sitemap",
            cronJobFrequency = DailyJobFrequency,
            cronJobOneShot   = False,
            cronJobAction    = prodAsyncCache sitemapCache "cron"
          }
    }

    xmlSitemapIndexResource :: Resource
    xmlSitemapIndexResource = (resourceAt "/sitemap_index.xml") {
      resourceDesc = [(GET, "The dynamically generated sitemap index, in XML format")]
    , resourceGet = [("xml", serveSitemapIndex)]
    }

    xmlSitemapResource :: Resource
    xmlSitemapResource = (resourceAt "/sitemap/:filename") {
      resourceDesc = [(GET, "The dynamically generated sitemap, in XML format")]
    , resourceGet = [("xml", serveSitemap)]
    }

    serveSitemapIndex :: DynamicPath -> ServerPartE Response
    serveSitemapIndex _ = do
      Sitemap{..} <- liftIO $ readAsyncCache sitemapCache
      cacheControlWithoutETag [Public, maxAgeDays 1]
      return (toResponse sitemapIndex)

    serveSitemap :: DynamicPath -> ServerPartE Response
    serveSitemap dpath =
      case lookup "filename" dpath of
        Just filename
          | [basename, "xml"] <- splitOn "." filename
          , Just i <- readMaybe basename -> do
              Sitemap{..} <- liftIO $ readAsyncCache sitemapCache
              guard (i < length sitemaps)
              cacheControlWithoutETag [Public, maxAgeDays 1]
              return (toResponse (sitemaps !! i))
        _ -> mzero

    -- Generates a list of sitemap entries corresponding to hackage pages, then
    -- builds and returns an XML sitemap.
    updateSitemapCache :: IO Sitemap
    updateSitemapCache = do

      alltags  <- queryTagCounts
      versions <- queryLatestRevisions
      docIndex <- queryDocumentationIndex

      sitemaps <- generateSitemap serverBaseURI pageBuildDate
                                    (map fst alltags)
                                    versions docIndex cachedTarIndex
      let uriScheme i = "/sitemap/" <> show i <> ".xml"
          sitemapIndex = renderSitemapIndex serverBaseURI (map uriScheme [0..(length sitemaps - 1)])
      return $ Sitemap (XMLResponse sitemapIndex) (map XMLResponse sitemaps)

    pageBuildDate :: T.Text
    pageBuildDate = T.pack (showGregorian (utctDay initTime))

generateSitemap :: URI
                -> T.Text
                -> [Tag]
                -> [VersionUpload] -- ^ the latest revision of every version, ordered by name and then version
                -> Map.Map PackageId BlobId
                -> (BlobId -> IO Tar.TarIndex)
                -> IO [ByteString]
generateSitemap serverBaseURI pageBuildDate alltags versions docIndex cachedTarIndex = do
  -- versionedDocSubEntries <- versionedDocSubEntriesIO
  let -- Combine and build sitemap
      allEntries = miscEntries
                ++ tagEntries
                ++ nameEntries
                ++ nameVersEntries
                ++ baseDocEntries
                ++ versionedDocEntries
                -- ++ versionedDocSubEntries
  pure $ renderSitemap serverBaseURI <$> chunksOf 50000 allEntries
  where
    -- Misc. pages
    -- e.g. ["http://myhackage.com/index", ...]
    miscEntries = urlsToSitemapEntries miscPages pageBuildDate Weekly 0.75
    miscPages   =
      [ "/index"
      , "/accounts"
      , "/packages"
      , "/packages/search"
      , "/packages/recent"
      , "/packages/recent/revisions"
      , "/packages/tags"
      , "/packages/names"
      , "/packages/top"
      , "/packages/preferred"
      , "/packages/deprecated"
      , "/packages/candidates"
      , "/packages/uploaders"
      , "/users"
      , "/users/register-request"
      , "/users/password-reset"
      , "/upload"
      , "/api"
      ]

    -- Pages for each individual tag.
    --  tagURLs :: [path :: String]
    --  e.g. ["http://myhackage.com/packages/tag/bsd", ...]
    tagEntries =
      urlsToSitemapEntries
        [ "/packages/tag/" ++  display tag
        | tag <- alltags ]
        pageBuildDate Daily 0.5

    pkgss = groupBy ((==) `on` packageName . versionUploadId) versions
    prefixPkgURI = "/package/"

    --  Unversioned package pages - always redirect to latest version.
    --  names :: [(path :: String, lastMod :: UTCTime)]
    --  e.g. [("http://myhackage.com/packages/mypackage", "2012-04-30..."), ...]
    nameEntries =
      pathsAndDatesToSitemapEntries
        [ ( prefixPkgURI ++ display (packageName (versionUploadId pkg))
          , uploadtime)
        | pkg <- map head pkgss
        , let uploadtime = uploadInfoTime (versionUploadInfo pkg)
        ]
        Daily 1.0

    --  Versioned package pages
    --  nameVers :: [path :: String]
    --  e.g. ["http://myhackage.com/packages/mypackage-1.0.2", ...]
    nameVersEntries =
      urlsToSitemapEntries
        [ prefixPkgURI ++ display (versionUploadId pkg)
        | pkg <- concat pkgss
        ]
        pageBuildDate Monthly 0.25

    --  Unversioned doc pages - always redirect to latest version.
    --  (for packages with valid documentation)
    --  baseDocs :: [path :: String]
    --  e.g. ["http://myhackage.com/packages/mypackage/docs". ...]
    baseDocEntries =
      urlsToSitemapEntries
        [ prefixPkgURI ++ display (packageName (versionUploadId pkg)) ++ "/docs"
        | pkg <- map head pkgss
        , Map.member (versionUploadId pkg) docIndex
        ]
        pageBuildDate Daily 1.0

    -- Versioned doc pages
    --  versionedDocURIs :: [path :: String]
    --  e.g. ["http://myhackage.com/packages/mypackage-1.0.2/docs", ...]
    versionedDocEntries =
      urlsToSitemapEntries
        [ prefixPkgURI ++ display (versionUploadId pkg) ++ "/docs"
        |  pkg <- concat pkgss
        , Map.member (versionUploadId pkg) docIndex
        ]
        pageBuildDate Monthly 0.25

{-
    -- Versioned doc pages in subdirectories
    --  versionedSubDocURIs :: [path :: String]
    --  e.g. ["http://myhackage.com/packages/mypackage-1.0.2/docs/Lib.html", ...]
    versionedDocSubEntriesIO = do
      let pkgs = [ (pkg , blob)
                 | pkg <- concat pkgss
                 , Just blob <- [Map.lookup (packageId pkg) docIndex]
                 ]
      pkgIndices <- traverse (\(pkg, blob) -> (pkg,) <$> cachedTarIndex blob) pkgs
      pure $ urlsToSitemapEntries
        [ prefixPkgURI ++ display (versionUploadId pkg) ++ "/docs" ++ fp
        | (pkg, tarIndex) <- pkgIndices
        , Just tar <- [Tar.lookup tarIndex ""]
        , fp <- entryToPaths "/" tar
        , takeExtension fp == ".html"
        ]
        pageBuildDate Monthly 0.25

    entryToPaths :: FilePath -> Tar.TarIndexEntry -> [FilePath]
    entryToPaths _    (Tar.TarFileEntry _) = []
    entryToPaths base (Tar.TarDir content) = map ((base </>) . fst) content ++
      [ file | (folder, entry) <- content, file <- entryToPaths (base </> folder) entry ]
-}
