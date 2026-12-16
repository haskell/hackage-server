{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
-- The SafeCopy instances of the result types from `Vouch.Types` are orphans
-- on purpose: they exist only because acid-state needs event results to be
-- serialisable, so they belong with the events, not the types.
{-# OPTIONS_GHC -Wno-orphans #-}

module Distribution.Server.Features.Vouch.State where

import Control.Monad.Reader (ask)
import Control.Monad.State (get, put)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (fromMaybe)
import Data.Time (UTCTime(..))

import Data.Acid.Compat
import Distribution.Server.Framework (MemSize(..), memSize2)
import Distribution.Server.Features.Vouch.Types
import Distribution.Server.Users.Types (UserId(..))

deriveSafeCopy 0 'base ''VouchError
deriveSafeCopy 0 'base ''VouchSuccess

data VouchData =
  VouchData
    { vouches :: Map.Map UserId [(UserId, UTCTime)]
    , notNotified :: Set.Set UserId
    }
  deriving (Show, Eq)

instance MemSize VouchData where
  memSize (VouchData vouches notified) = memSize2 vouches notified

putVouch :: UserId -> (UserId, UTCTime) -> Update VouchData ()
putVouch vouchee (voucher, now) = do
  VouchData tbl notNotified <- get
  let oldMap = fromMaybe [] (Map.lookup vouchee tbl)
      newMap = (voucher, now) : oldMap
  put $ VouchData (Map.insert vouchee newMap tbl) notNotified

getVouchesFor :: UserId -> Query VouchData [(UserId, UTCTime)]
getVouchesFor needle = do
  VouchData tbl _notNotified <- ask
  pure . fromMaybe [] $ Map.lookup needle tbl

getVouchesData :: Query VouchData VouchData
getVouchesData = ask

replaceVouchesData :: VouchData -> Update VouchData ()
replaceVouchesData = put

-- | Record a vouch if 'judgeVouchWith' allows it. If this completes the
-- vouchee's vouches, also queue their notification. Returns the result and
-- the vouchee's vouches from before this one.
addVouchIfAllowed :: UserId -> UserId -> UTCTime -> Bool -> Bool
                  -> Update VouchData (Either VouchError (VouchSuccess, Map.Map UserId UTCTime))
addVouchIfAllowed vouchee voucher now voucherIsUploader voucheeIsUploader = do
  VouchData tbl queued <- get
  let stored uid = fromMaybe [] (Map.lookup uid tbl)
      vouchesFor = Map.fromList . stored
      existing = vouchesFor vouchee
  case judgeVouchWith voucherIsUploader voucheeIsUploader now (vouchesFor voucher) existing voucher of
    Left err -> pure (Left err)
    Right result -> do
      let queued' = case result of
            AddVouchComplete -> Set.insert vouchee queued
            AddVouchIncomplete _ -> queued
      put $ VouchData (Map.insert vouchee ((voucher, now) : stored vouchee) tbl) queued'
      pure (Right (result, existing))

-- | Return the users whose completion notifications are queued, and empty
-- the queue.
drainQueuedNotifications :: Update VouchData [UserId]
drainQueuedNotifications = do
  VouchData tbl queued <- get
  put $ VouchData tbl mempty
  pure (Set.toList queued)

$(deriveSafeCopy 0 'base ''VouchData)

------------------------------
-- IsAcidic machinery
--
-- See Note [Acid Migration] in "Data.Acid.Compat"
-- original module name was Distribution.Server.Features.Vouch"

-- makeAcidic ''VouchData
--   [ 'putVouch
--   , 'getVouchesFor
--   -- Stock
--   , 'getVouchesData
--   , 'replaceVouchesData
--   , 'addVouchIfAllowed
--   , 'drainQueuedNotifications
--   ]

instance IsAcidic VouchData where
  acidEvents
    = [UpdateEvent
         (\ (PutVouch arg_aumY arg_aumZ) -> putVouch arg_aumY arg_aumZ)
         safeCopyMethodSerialiser,
       QueryEvent
         (\ (GetVouchesFor arg_aun0) -> getVouchesFor arg_aun0)
         safeCopyMethodSerialiser,
       QueryEvent
         (\ GetVouchesData -> getVouchesData) safeCopyMethodSerialiser,
       UpdateEvent
         (\ (ReplaceVouchesData arg_aun1) -> replaceVouchesData arg_aun1)
         safeCopyMethodSerialiser,
       UpdateEvent
         (\ (AddVouchIfAllowed vouchee voucher now voucherIsUploader voucheeIsUploader) ->
            addVouchIfAllowed vouchee voucher now voucherIsUploader voucheeIsUploader)
         safeCopyMethodSerialiser,
       UpdateEvent
         (\ DrainQueuedNotifications -> drainQueuedNotifications)
         safeCopyMethodSerialiser]
data PutVouch = PutVouch UserId (UserId, UTCTime)
instance SafeCopy PutVouch where
  putCopy (PutVouch arg_aumn arg_aumo)
    = contain
        (do safePut arg_aumn
            safePut arg_aumo
            return ())
  getCopy = contain ((return PutVouch <*> safeGet) <*> safeGet)
  errorTypeName _ = "Data.SafeCopy.SafeCopy.SafeCopy PutVouch"
instance Method PutVouch where
  type MethodResult PutVouch = ()
  type MethodState PutVouch = VouchData
  methodTag = movedMethodTag "Distribution.Server.Features.Vouch"
instance UpdateEvent PutVouch
newtype GetVouchesFor = GetVouchesFor UserId
instance SafeCopy GetVouchesFor where
  putCopy (GetVouchesFor arg_aumy)
    = contain
        (do safePut arg_aumy
            return ())
  getCopy = contain (return GetVouchesFor <*> safeGet)
  errorTypeName _ = "Data.SafeCopy.SafeCopy.SafeCopy GetVouchesFor"
instance Method GetVouchesFor where
  type MethodResult GetVouchesFor = [(UserId, UTCTime)]
  type MethodState GetVouchesFor = VouchData
  methodTag = movedMethodTag "Distribution.Server.Features.Vouch"
instance QueryEvent GetVouchesFor
data GetVouchesData = GetVouchesData
instance SafeCopy GetVouchesData where
  putCopy GetVouchesData = contain (do return ())
  getCopy = contain (return GetVouchesData)
  errorTypeName _ = "Data.SafeCopy.SafeCopy.SafeCopy GetVouchesData"
instance Method GetVouchesData where
  type MethodResult GetVouchesData = VouchData
  type MethodState GetVouchesData = VouchData
  methodTag = movedMethodTag "Distribution.Server.Features.Vouch"
instance QueryEvent GetVouchesData
newtype ReplaceVouchesData = ReplaceVouchesData VouchData
instance SafeCopy ReplaceVouchesData where
  putCopy (ReplaceVouchesData arg_aumH)
    = contain
        (do safePut arg_aumH
            return ())
  getCopy = contain (return ReplaceVouchesData <*> safeGet)
  errorTypeName _
    = "Data.SafeCopy.SafeCopy.SafeCopy ReplaceVouchesData"
instance Method ReplaceVouchesData where
  type MethodResult ReplaceVouchesData = ()
  type MethodState ReplaceVouchesData = VouchData
  methodTag = movedMethodTag "Distribution.Server.Features.Vouch"
instance UpdateEvent ReplaceVouchesData

data AddVouchIfAllowed = AddVouchIfAllowed UserId UserId UTCTime Bool Bool
instance SafeCopy AddVouchIfAllowed where
  putCopy (AddVouchIfAllowed vouchee voucher now voucherIsUploader voucheeIsUploader)
    = contain
        (do safePut vouchee
            safePut voucher
            safePut now
            safePut voucherIsUploader
            safePut voucheeIsUploader
            return ())
  getCopy = contain (AddVouchIfAllowed <$> safeGet <*> safeGet <*> safeGet <*> safeGet <*> safeGet)
  errorTypeName _ = "Data.SafeCopy.SafeCopy.SafeCopy AddVouchIfAllowed"
instance Method AddVouchIfAllowed where
  type MethodResult AddVouchIfAllowed = Either VouchError (VouchSuccess, Map.Map UserId UTCTime)
  type MethodState AddVouchIfAllowed = VouchData
  methodTag = movedMethodTag "Distribution.Server.Features.Vouch"
instance UpdateEvent AddVouchIfAllowed
data DrainQueuedNotifications = DrainQueuedNotifications
instance SafeCopy DrainQueuedNotifications where
  putCopy DrainQueuedNotifications = contain (do return ())
  getCopy = contain (return DrainQueuedNotifications)
  errorTypeName _ = "Data.SafeCopy.SafeCopy.SafeCopy DrainQueuedNotifications"
instance Method DrainQueuedNotifications where
  type MethodResult DrainQueuedNotifications = [UserId]
  type MethodState DrainQueuedNotifications = VouchData
  methodTag = movedMethodTag "Distribution.Server.Features.Vouch"
instance UpdateEvent DrainQueuedNotifications
