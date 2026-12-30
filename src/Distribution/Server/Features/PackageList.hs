{-# LANGUAGE RankNTypes, RecordWildCards, NamedFieldPuns #-}
module Distribution.Server.Features.PackageList (
    ListFeature(..),
    initListFeature,
    PackageItem(..),
    tagHistogram
  ) where

import Distribution.Server.Framework

import Distribution.Server.Features.Core
import Distribution.Server.Features.ReverseDependencies
import Distribution.Server.Features.Votes
import Distribution.Server.Features.DownloadCount
import Distribution.Server.Features.Tags
import Distribution.Server.Features.Users
import Distribution.Server.Features.Upload(UploadFeature(..))
import qualified Distribution.Server.Users.UserIdSet as UserIdSet
import Distribution.Server.Users.Group(UserGroup(..), GroupDescription(..))
import Distribution.Server.Features.PreferredVersions
import Distribution.Server.Features.PreferredVersions.Types (PreferredInfo, emptyPreferredInfo)
import Distribution.Server.Util.CountingMap (cmFind)

import Distribution.Server.Packages.Types
import Distribution.Server.Users.Types

import Distribution.Package
import Distribution.PackageDescription
import Distribution.PackageDescription.Configuration
import Distribution.Pretty (prettyShow)
import Distribution.Types.Version (Version)
import Distribution.Utils.ShortText (fromShortText)

import Control.Concurrent
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (mapMaybe)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Time.Clock (UTCTime(..))


data ListFeature = ListFeature {
    listFeatureInterface :: HackageFeature,

    itemUpdate :: Hook (Set PackageName) (),

    constructItemIndex :: IO (Map PackageName PackageItem),
    makeItemList :: [PackageName] -> IO [PackageItem],
    makeItemMap  :: forall a. Map PackageName a -> IO (Map PackageName (PackageItem, a)),
    getAllLists  :: IO (Map PackageName PackageItem)
}

instance IsHackageFeature ListFeature where
    getFeatureInterface = listFeatureInterface


data PackageItem = PackageItem {
    -- The name of the package
    itemName :: !PackageName,
    -- The tags for this package
    itemTags :: !(Set Tag),
    -- If the package is deprecated, what is it deprecated in favor of
    itemDeprecated :: !(Maybe [PackageName]),
    -- The description of the package from its Cabal file
    itemDesc :: !String,
    -- Maintainer of the package
    itemMaintainer :: [UserName],
    -- Whether the item is in the Haskell Platform
  --itemPlatform :: Bool,
    -- Voting score for the package
    itemVotes :: !Float,
    -- The total number of downloads. (For sorting, not displaying.)
    -- Updated periodically.
    itemDownloads :: !Int,
    -- The number of direct revdeps. (Likewise.)
    -- also: distinguish direct/flat?
    itemRevDepsCount :: !Int,
    -- Whether there's a library here.
    itemHasLibrary :: !Bool,
    -- How many executables (>=0) this package has.
    itemNumExecutables :: !Int,
    -- How many test suites (>=0) this package has.
    itemNumTests :: !Int,
    -- How many benchmarks (>=0) this package has.
    itemNumBenchmarks :: !Int,
    -- Last upload date
    itemLastUpload :: !UTCTime,
    -- Hotness = recent downloads + stars + 2 * no rev deps
    itemHotness :: !Float,
    -- Reference version (non-deprecated highest numbered version)
    itemReferenceVersion :: !String
}

instance MemSize PackageItem where
    memSize (PackageItem a b c d e f g h i j k l _m n o) = memSize11 a b c d e f g h i j (k, l, n, o)


emptyPackageItem :: PackageName -> PackageItem
emptyPackageItem pkg =
  PackageItem {
      itemName = pkg,
      itemTags = Set.empty,
      itemDeprecated = Nothing,
      itemDesc = "",
      itemMaintainer = [],
      itemVotes = 0,
      itemDownloads = 0,
      itemRevDepsCount = 0,
      itemHasLibrary = False,
      itemNumExecutables = 0,
      itemNumTests = 0,
      itemNumBenchmarks = 0,
      itemLastUpload = UTCTime (toEnum 0) 0,
      itemHotness = 0,
      itemReferenceVersion = ""
  }


initListFeature :: ServerEnv
                -> IO (CoreFeature
                    -> ReverseFeature
                    -> DownloadFeature
                    -> VotesFeature
                    -> TagsFeature
                    -> VersionsFeature
                    -> UserFeature
                    -> UploadFeature
                    -> IO ListFeature)
initListFeature _env = do
    itemCache  <- newMemStateWHNF Map.empty
    itemsBuilt <- newIORef False
    itemUpdate <- newHook

    return $ \core@CoreFeature{..}
              revs@ReverseFeature{revDirectCount, reverseHook}
              download
              votesf@VotesFeature{..}
              tagsf@TagsFeature{..}
              versions@VersionsFeature{..}
              users@UserFeature{..}
              uploads@UploadFeature{..} -> do

      let (feature, modifyItem, updateDesc) =
            listFeature core revs download votesf tagsf versions users uploads
                        itemCache itemsBuilt itemUpdate

      registerHookJust packageChangeHook isPackageChangeAny $ \(pkgid, _) ->
        updateDesc (packageName pkgid)

      registerHookJust packageChangeHook isPackageAdd $ \pkg -> do
        let pkgname = packageName . packageId $ pkg
        prefsinfo <- queryGetPreferredInfo pkgname
        pkgs <- queryLookupPackageName pkgname
        let allVersions = packageVersion <$> pkgs
        modifyItem pkgname $ \x ->
            updateReferenceVersion prefsinfo allVersions $
              x
                { itemLastUpload = pkgOriginalUploadTime pkg
                }
        runHook_ itemUpdate (Set.singleton pkgname)

      registerHook groupChangedHook $ \(gd,_,_,_,_) ->
         case fmap (mkPackageName . fst) (groupEntity gd) of
              Just pkgname -> do
                   maintainers <- queryUserGroup (maintainersGroup pkgname)
                   userIdToName <- queryUserNamesFor (UserIdSet.toList maintainers)
                   modifyItem pkgname (\x -> x {itemMaintainer = map userIdToName (UserIdSet.toList maintainers)})
                   runHook_ itemUpdate (Set.singleton pkgname)
              Nothing -> return ()

      registerHook reverseHook $ \pkginfos -> do
          let
            names = Set.fromDistinctAscList $
              map (pkgName . pkgInfoId . NE.head)
                pkginfos
          forM_ names $ \pkgname -> do
              revDirect <- revDirectCount pkgname
              modifyItem pkgname (updateReverseItem revDirect)
          runHook_ itemUpdate names

      registerHook votesUpdated $ \(pkgname, _) -> do
          votes <- pkgNumScore pkgname
          modifyItem pkgname (updateVoteItem votes)
          runHook_ itemUpdate (Set.singleton pkgname)

      registerHook tagsUpdated $ \(pkgs, _) -> do
          pkgTags <- queryTagsForPackages (Set.toList pkgs)
          forM_ (Map.toList pkgTags) $ \(pkgname, tags) ->
              modifyItem pkgname (updateTagItem tags)
          runHook_ itemUpdate pkgs

      registerHook deprecatedHook $ \(pkgname, mpkgs) -> do
          modifyItem pkgname (updateDeprecation mpkgs)
          runHook_ itemUpdate (Set.singleton pkgname)

      registerHook updatePreferredHook $ \(pkgname, prefsinfo) -> do
          pkgs <- queryLookupPackageName pkgname
          let allVersions = packageVersion <$> pkgs
          modifyItem pkgname $ updateReferenceVersion prefsinfo allVersions

      return feature


listFeature :: CoreFeature
            -> ReverseFeature
            -> DownloadFeature
            -> VotesFeature
            -> TagsFeature
            -> VersionsFeature
            -> UserFeature
            -> UploadFeature
            -> MemState (Map PackageName PackageItem)
            -> IORef Bool -- ^ whether that has been filled in yet
            -> Hook (Set PackageName) ()
            -> (ListFeature,
                PackageName -> (PackageItem -> PackageItem) -> IO (),
                PackageName -> IO ())

listFeature CoreFeature{..}
            ReverseFeature{revDirectCount}
            DownloadFeature{..}
            VotesFeature{..}
            TagsFeature{..}
            VersionsFeature{..}
            UserFeature{..}
            UploadFeature{..}
            itemCache itemsBuilt itemUpdate
  = (ListFeature{..}, modifyItem, updateDesc)
  where
    listFeatureInterface = (emptyHackageFeature "list") {
        featurePostInit = do itemsCache
                             void $ forkIO periodicDownloadRefresh
      , featureState    = []
      , featureCaches   = [
            CacheComponent {
              cacheDesc       = "per-package-name summary info",
              getCacheMemSize = memSize <$> readMemState itemCache
            }
          ]
      }
      where itemsCache = do
                items <- constructItemIndex
                writeMemState itemCache items
                writeIORef itemsBuilt True
                -- Pages made of the items may have been cached already
                runHook_ itemUpdate (Map.keysSet items)
            periodicDownloadRefresh = forever $ do
                --FIXME: don't do this if nothing has changed!
                threadDelay (30 * 60 * 1000000) -- 30 minutes
                refreshDownloads

    -- While the server starts, other features compute things like tags for
    -- all packages. There are no items to change yet then, and once there are
    -- they take all of that into account.
    modifyItem pkgname token = do
        built <- readIORef itemsBuilt
        hasItem <- fmap (Map.member pkgname) $ readMemState itemCache
        case hasItem of
            _ | not built -> return ()
            True  -> modifyMemState itemCache $ Map.adjust token pkgname
            False -> do
                pkgs <- queryLookupPackageName pkgname
                case pkgs of
                    [] -> return () --this shouldn't happen
                    _  -> modifyMemState itemCache . uncurry Map.insert =<< constructItem (last pkgs)

    updateDesc pkgname = do
        pkgs <- queryLookupPackageName pkgname
        case pkgs of
           [] -> modifyMemState itemCache (Map.delete pkgname)
           _  -> modifyItem pkgname (updateDescriptionItem $ pkgDesc $ pkgLatestRevision $ last pkgs)
        runHook_ itemUpdate (Set.singleton pkgname)

    refreshDownloads = do
            downs <- recentPackageDownloads
            modifyMemState itemCache $ Map.mapWithKey $ \pkg item ->
              updateDownload (cmFind pkg downs) item
            -- Say all packages were updated here (detecting this is more laborious)
            mainMap <- readMemState itemCache
            runHook_ itemUpdate (Set.fromDistinctAscList $ Map.keys mainMap)

    constructItemIndex :: IO (Map PackageName PackageItem)
    constructItemIndex = do
        latestPackages <- queryLatestPackages
        let pkgnames = map packageName latestPackages
        -- Ask for the data of all packages at once: a query for each package
        -- and kind of data adds up.
        tags        <- queryTagsForPackages pkgnames
        downs       <- recentPackageDownloads
        votes       <- allPkgScores
        deprs       <- queryAllDeprecated
        prefs       <- queryLookupPreferredInfos pkgnames
        maintainers <- queryAllPackageMaintainers
        userIdToName <- queryUserNamesFor (UserIdSet.toList (mconcat (Map.elems maintainers)))
        items <- forM latestPackages $ \pkg -> do
          let pkgname = packageName pkg
          intRevDirectCount <- revDirectCount pkgname
          return $ makeItem pkg
            (Map.findWithDefault Set.empty pkgname tags)
            (cmFind pkgname downs)
            (Map.findWithDefault 0 pkgname votes)
            (Map.lookup pkgname deprs)
            (map userIdToName (UserIdSet.toList (Map.findWithDefault mempty pkgname maintainers)))
            (Map.findWithDefault emptyPreferredInfo pkgname prefs)
            intRevDirectCount
        return $ Map.fromList items

    constructItem :: PkgInfo -> IO (PackageName, PackageItem)
    constructItem pkg = do
        let pkgname = packageName pkg
        intRevDirectCount <- revDirectCount pkgname
        tags  <- queryTagsForPackage pkgname
        downs <- recentPackageDownloads
        votes <- pkgNumScore pkgname
        deprs <- queryGetDeprecatedFor pkgname
        maintainers <- queryUserGroup (maintainersGroup pkgname)
        userIdToName <- queryUserNamesFor (UserIdSet.toList maintainers)
        prefsinfo <- queryGetPreferredInfo pkgname

        return $ makeItem pkg tags (cmFind pkgname downs) votes deprs
          (map userIdToName (UserIdSet.toList maintainers)) prefsinfo intRevDirectCount

    makeItem :: PkgInfo -> Set Tag -> Int -> Float -> Maybe [PackageName] -> [UserName] -> PreferredInfo -> Int
             -> (PackageName, PackageItem)
    makeItem pkg tags downs votes deprs maintainers prefsinfo intRevDirectCount =
        (,) pkgname . updateReferenceVersion prefsinfo [pkgVersion (pkgInfoId pkg)] $ (updateDescriptionItem desc $ emptyPackageItem pkgname) {
            itemTags       = tags
          , itemMaintainer = maintainers
          , itemDeprecated = deprs
          , itemDownloads  = downs
          , itemVotes      = votes
          , itemLastUpload = pkgOriginalUploadTime pkg
          , itemRevDepsCount = intRevDirectCount
          , itemHotness = votes + fromIntegral downs + fromIntegral intRevDirectCount * 2
          }
      where
        pkgname = packageName pkg
        desc = pkgDesc $ pkgLatestRevision pkg

    ------------------------------
    makeItemList :: [PackageName] -> IO [PackageItem]
    makeItemList pkgnames = do
        mainMap <- readMemState itemCache
        return $ mapMaybe (flip Map.lookup mainMap) pkgnames

    makeItemMap :: Map PackageName a -> IO (Map PackageName (PackageItem, a))
    makeItemMap pkgmap = do
        mainMap <- readMemState itemCache
        return $ Map.intersectionWith (,) mainMap pkgmap

    getAllLists :: IO (Map PackageName PackageItem)
    getAllLists = readMemState itemCache

tagHistogram :: [PackageItem] -> Map Tag Int
tagHistogram = Map.fromListWith (+) . map (flip (,) 1) . concatMap (Set.toList . itemTags)

updateDescriptionItem :: GenericPackageDescription -> PackageItem -> PackageItem
updateDescriptionItem genDesc item =
    let desc = flattenPackageDescription genDesc
    in item {
        itemDesc = fromShortText $ synopsis desc,
        -- This checks if the library is buildable. However, since
        -- desc is flattened, we might miss some flags. Perhaps use the
        -- CondTree instead.
        -- itemMaintainer = maintainer desc,
        itemHasLibrary = hasLibs desc,
        itemNumExecutables = length . filter (buildable . buildInfo) $ executables desc,
        itemNumTests = length . filter (buildable . testBuildInfo) $ testSuites desc,
        itemNumBenchmarks = length . filter (buildable . benchmarkBuildInfo) $ benchmarks desc
    }

updateTagItem :: Set Tag -> PackageItem -> PackageItem
updateTagItem tags item =
    item {
        itemTags = tags
    }

updateVoteItem :: Float -> PackageItem -> PackageItem
updateVoteItem score item =
    item {
        itemVotes = score,
        itemHotness = fromIntegral (itemRevDepsCount item) * 2 + score + fromIntegral (itemDownloads item)
    }

updateDeprecation :: Maybe [PackageName] -> PackageItem -> PackageItem
updateDeprecation pkgs item =
    item {
        itemDeprecated = pkgs
    }

updateReferenceVersion :: PreferredInfo -> [Version] -> PackageItem -> PackageItem
updateReferenceVersion prefsinfo allVersions item =
    item {
        itemReferenceVersion =
          case nonDeprecatedVersion of
            [] -> ""
            xs -> prettyShow $ maximum xs
    }
  where
    nonDeprecatedVersion = filter (`notElem` deprecatedVersions prefsinfo) allVersions

updateReverseItem :: Int -> PackageItem -> PackageItem
updateReverseItem revDirectCount item =
    item {
        itemRevDepsCount = revDirectCount,
        itemHotness = fromIntegral revDirectCount * 2 + itemVotes item + fromIntegral (itemDownloads item)
    }

updateDownload :: Int -> PackageItem -> PackageItem
updateDownload count item =
    item {
        itemDownloads = count,
        itemHotness = fromIntegral (itemRevDepsCount item) * 2 + itemVotes item + realToFrac count
    }
