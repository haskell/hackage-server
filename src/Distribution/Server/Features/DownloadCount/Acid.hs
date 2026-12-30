module Distribution.Server.Features.DownloadCount.Acid
  ( acidStore
  ) where

import Distribution.Server.Features.DownloadCount.Backup
import qualified Distribution.Server.Features.DownloadCount.State as State
import qualified Distribution.Server.Features.DownloadCount.Store as Store
import Distribution.Server.Framework

import Data.Time.Clock (getCurrentTime, utctDay)

acidStore :: FilePath -> IO Store.Backend
acidStore stateDir = do
  inMemState <- inMemStateComponent stateDir
  let onDiskState = onDiskStateComponent stateDir
  pure Store.Backend {
      Store.backendStore = Store.Store {
          Store.rollOverDay = \today -> do
            mPrevious <- updateState inMemState (State.RollOverInMemStats today)
            case mPrevious of
              Nothing -> pure False
              Just inMemStats -> liftIO $ do
                -- we can discard the large eventlog by writing a small checkpoint
                abstractStateCheckpoint (abstractAcidStateComponent inMemState)

                -- Write the day's downloads to the log
                State.appendToLog (dcPath stateDir) inMemStats

                -- Update the on-disk statistics. Only the packages downloaded
                -- that day need writing out.
                (onDiskStats, changedPkgs) <- State.updateHistory inMemStats <$> getState onDiskState
                State.writeOnDiskStatsFor (onDiskPath stateDir) changedPkgs onDiskStats
                pure True
        , Store.registerDownloads = \pkgs -> updateState inMemState (State.RegisterDownloads pkgs)
          --TODO: this reads the whole history, rather than updating the
          -- previous result with one day's downloads
        , Store.recentAndTotalDownloads = \firstDay lastDay -> liftIO $
            State.initRecentAndTotalDownloads (firstDay, lastDay) <$> getState onDiskState
        , Store.getDownloadHistory = liftIO $ getState onDiskState
        , Store.putDownloadHistory = liftIO . putState onDiskState
        }
    , Store.backendState = [ abstractAcidStateComponent inMemState
                           , abstractOnDiskStateComponent onDiskState
                           ]
    }

inMemStateComponent :: FilePath -> IO (StateComponent AcidState State.InMemStats)
inMemStateComponent stateDir = do
  initSt <- State.initInMemStats . utctDay <$> getCurrentTime
  st <- openLocalStateFrom (dcPath stateDir </> "inmem") initSt
  return StateComponent {
      stateDesc    = "Today's download counts"
    , stateHandle  = st
    , getState     = query st State.GetInMemStats
    , putState     = update st . State.ReplaceInMemStats
    , backupState  = \_ -> inMemBackup
    , restoreState = inMemRestore
    , resetState   = inMemStateComponent
    }

onDiskStateComponent :: FilePath -> StateComponent OnDiskState State.OnDiskStats
onDiskStateComponent stateDir = StateComponent {
      stateDesc    = "All time download counts"
    , stateHandle  = OnDiskState
    , getState     = State.readOnDiskStats (onDiskPath stateDir)
    , putState     = \onDiskStats -> do
                       --TODO: we should extend the backup system so we can
                       -- write these files out incrementally
                       State.writeOnDiskStats (onDiskPath stateDir) onDiskStats
                       State.reconstructLog (dcPath stateDir) onDiskStats
    , backupState  = \_ -> onDiskBackup
    , restoreState = onDiskRestore
    , resetState   = return . onDiskStateComponent
    }

dcPath :: FilePath -> FilePath
dcPath stateDir = stateDir </> "db" </> "DownloadCount"

onDiskPath :: FilePath -> FilePath
onDiskPath stateDir = dcPath stateDir </> "ondisk"
