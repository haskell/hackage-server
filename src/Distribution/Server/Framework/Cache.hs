module Distribution.Server.Framework.Cache (
    AsyncCache,
    newAsyncCacheNF,
    newAsyncCacheNFFrom,
    newAsyncCacheWHNF,
    AsyncCachePolicy(..),
    defaultAsyncCachePolicy,
    readAsyncCache,
    prodAsyncCache,
    syncAsyncCache,
    asyncCacheUpdatedHook,

    AsyncUpdate,
    newAsyncUpdate,
    asyncUpdate,
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Monad
import Control.Monad.Trans (MonadIO(liftIO))
import Control.DeepSeq (NFData, rnf)
import Control.Exception (SomeException)
import qualified Control.Exception as E
import System.IO.Unsafe (unsafeInterleaveIO)

import Distribution.Server.Framework.Logging
import Distribution.Server.Framework.Hook
import qualified Distribution.Verbosity as Verbosity

-- | An in-memory cache with asynchronous updates.
--
-- Cache reads never block but may get stale results. So it is suitable for
-- cases where updates may be expensive, but where having slightly out of
-- date results is ok.
--
-- The cache is made with the action that calculates the new value.
-- So cache updates just prod the cache to recalculate.
--
-- * Note: this action is run by a background thread, along with the evaluation
--   of its result. The cache is only updated when that is complete. If the
--   action fails then the cache keeps its value.
--
data AsyncCache a = AsyncCache !(AsyncVar a) (IO a)

data AsyncCachePolicy = AsyncCachePolicy {
       -- | To reduce the cost of updating caches when there are lots of
       -- updates going on, we simply wait, that way more updates queue up
       -- and since we only take the last update, then we save computation.
       asyncCacheUpdateDelay :: !Int,

       -- | Usually we want to force the initial value synchronously but some
       -- apps may prefer to let that happen asynchronously (and in parallel)
       -- to speed up app initialisation. But in that case the app has to use
       -- 'syncAsyncCache' to be sure the cache is ready.
       asyncCacheSyncInit    :: !Bool,

       asyncCacheLogVerbosity:: !Verbosity,
       asyncCacheName        :: String
     }

defaultAsyncCachePolicy :: AsyncCachePolicy
defaultAsyncCachePolicy = AsyncCachePolicy 0 True Verbosity.normal "(unnamed)"

newAsyncCacheWHNF :: IO a -> AsyncCachePolicy -> IO (AsyncCache a)
newAsyncCacheWHNF update = newAsyncCache (\x -> seq x ()) update update

newAsyncCacheNF :: NFData a => IO a -> AsyncCachePolicy -> IO (AsyncCache a)
newAsyncCacheNF update = newAsyncCacheNFFrom update update

-- | Like 'newAsyncCacheNF', but with another action to get the initial value.
newAsyncCacheNFFrom :: NFData a => IO a -> IO a -> AsyncCachePolicy -> IO (AsyncCache a)
newAsyncCacheNFFrom = newAsyncCache rnf

newAsyncCache :: (a -> ()) -> IO a -> IO a -> AsyncCachePolicy -> IO (AsyncCache a)
newAsyncCache eval getInitial update (AsyncCachePolicy delay syncForce verbosity logname) = do
  avar <- newAsyncVar delay syncForce verbosity logname eval getInitial
  return (AsyncCache avar update)

readAsyncCache :: MonadIO m => AsyncCache a -> m a
readAsyncCache (AsyncCache avar _) = liftIO $ readAsyncVar avar

prodAsyncCache :: MonadIO m => AsyncCache a -> ProdReason -> m ()
prodAsyncCache (AsyncCache avar update) reason =
    liftIO $ writeAsyncVar avar reason update

-- | Only needed if you use asynchronous initialisation
-- (i.e. ''asyncCacheSyncInit' = False@). Waits until the value in the cache
-- has been evaluated. It has no effect later on since the async cache always
-- has a value available (albeit perhaps a stale one).
syncAsyncCache :: NFData a => AsyncCache a -> IO ()
syncAsyncCache c = readAsyncCache c >>= E.evaluate . rnf >> return ()

-- | Register a hook to be run whenever the cache is actually updated
--
-- One use case for this is defining caches that are dependent on each other
-- (i.e., when cache B should be updated whenever cache A is).
asyncCacheUpdatedHook :: AsyncCache a -> Hook a ()
asyncCacheUpdatedHook (AsyncCache var _) = asyncVarUpdatedHook var

-------------------------------------------------
-- A mutable variable with asynchronous updates
--

type ProdReason = String

data AsyncVar state = AsyncVar !(TChan (ProdReason, IO state))
                               !(TVar state)
                               !(Hook state ())

newAsyncVar :: Int -> Bool -> Verbosity -> String
            -> (state -> ()) -> IO state -> IO (AsyncVar state)
newAsyncVar delay syncForce verbosity logname force getInitial = do

    -- Without syncForce, whoever needs the initial value first computes it
    initial <- if syncForce then getInitial else unsafeInterleaveIO getInitial

    inChan <- atomically newTChan
    outVar <- newTVarIO initial
    hook   <- newHook

    if syncForce
      then logTiming verbosity ("Cache '" ++ logname ++ "' initialised") $
             E.evaluate (force initial)
      else atomically (writeTChan inChan ("initial", return initial))

    let loop = do

          when (delay > 0) (threadDelay delay)

          avail   <- readAllAvailable inChan
          -- We have a series of new values.
          -- We want the last one, skipping all intermediate updates.
          let (reason, getValue) = last avail

          logTiming verbosity ("Cache '" ++ logname ++ "' updated (" ++ reason ++ ")") $ do
            res <- E.try $ do
              value <- getValue
              E.evaluate (force value `seq` value)
            case res of
              Left err -> lognotice verbosity $
                "Cache '" ++ logname ++ "' not updated: " ++ show (err :: SomeException)
              Right val -> do
                atomically (writeTVar outVar val)
                runHook_ hook val

          loop

    void $ forkIO loop
    return (AsyncVar inChan outVar hook)
  where
    -- get a list of all the input states currently queued
    readAllAvailable chan =
      atomically $ do
        x <- readTChan chan -- will block if queue is empty
        readAll [x]         -- will never block, just gets what's available
      where
        readAll xs = do
          empty <- isEmptyTChan chan
          if empty
            then return (reverse xs)
            else do x <- readTChan chan
                    readAll (x:xs)

readAsyncVar :: AsyncVar state -> IO state
readAsyncVar (AsyncVar _ outVar _) =
    readTVarIO outVar

writeAsyncVar :: AsyncVar state -> ProdReason -> IO state -> IO ()
writeAsyncVar (AsyncVar inChan _ _) reason getValue =
    atomically (writeTChan inChan (reason, getValue))

--
asyncVarUpdatedHook :: AsyncVar state -> Hook state ()
asyncVarUpdatedHook (AsyncVar _ _ hook) = hook

-----------------------------------------------------------------
-- A mechanism for async updates with multiple update prevention
--

newtype AsyncUpdate = AsyncUpdate (TChan (IO ()))

newAsyncUpdate :: Int -> Verbosity -> String -> IO AsyncUpdate
newAsyncUpdate delay verbosity logname = do

    inChan <- atomically newTChan

    let loop = do

          when (delay > 0) (threadDelay delay)

          avail   <- readAllAvailable inChan
          -- We have a series of new actions.
          -- We want the last one, skipping all intermediate updates.
          let action = last avail

          logTiming verbosity (logname ++ " updated") $
            action `E.catch` \e ->
               loginfo verbosity $ "Exception in update " ++ logname ++ ": "
                                ++ show (e :: SomeException)

          loop

    void $ forkIO loop
    return (AsyncUpdate inChan)
  where
    -- get a list of all the input states currently queued
    readAllAvailable chan =
      atomically $ do
        x <- readTChan chan -- will block if queue is empty
        readAll [x]         -- will never block, just gets what's available
      where
        readAll xs = do
          empty <- isEmptyTChan chan
          if empty
            then return (reverse xs)
            else do x <- readTChan chan
                    readAll (x:xs)

asyncUpdate :: AsyncUpdate -> IO () -> IO ()
asyncUpdate (AsyncUpdate inChan) action =
    atomically (writeTChan inChan action)
