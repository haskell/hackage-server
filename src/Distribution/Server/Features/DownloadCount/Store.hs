{-# LANGUAGE RankNTypes #-}

module Distribution.Server.Features.DownloadCount.Store
  ( Backend(..)
  , Store(..)
  ) where

import Distribution.Server.Features.DownloadCount.State (OnDiskStats, RecentDownloads, TotalDownloads)
import Distribution.Server.Framework (AbstractStateComponent)

import Distribution.Package (PackageId)

import Control.Monad.Trans (MonadIO)
import Data.Time.Calendar (Day)

data Backend = Backend {
    backendStore :: Store
  , backendState :: [AbstractStateComponent]
  }

data Store = Store {
    -- | Start counting downloads for the given day, unless already counting
    -- for it. If the day changed, moves the counts of the previous day to the
    -- history. Returns whether it changed.
    rollOverDay           :: forall m. MonadIO m => Day -> m Bool
    -- | Record a batch of downloads: @(package, number of downloads)@ pairs.
  , registerDownloads     :: forall m. MonadIO m => [(PackageId, Int)] -> m ()
    -- | The downloads of each package in the history, first those between the
    -- two days (both included) and then all of them.
  , recentAndTotalDownloads :: forall m. MonadIO m => Day -> Day -> m (RecentDownloads, TotalDownloads)
    -- | The whole history, for export.
  , getDownloadHistory    :: forall m. MonadIO m => m OnDiskStats
    -- | Replace the whole history, for import.
  , putDownloadHistory    :: forall m. MonadIO m => OnDiskStats -> m ()
  }
