module Distribution.Server.Features.Vouch.Types where

import Data.Map (Map)
import qualified Data.Map as Map
import Data.Time (UTCTime, addUTCTime, nominalDay)

import Distribution.Server.Users.Types (UserId)

data VouchError
  = NotAnUploader
  | You'reTooNew
  | VoucheeAlreadyUploader
  | AlreadySufficientlyVouched
  | YouAlreadyVouched
  deriving (Show, Eq)

data VouchSuccess = AddVouchComplete | AddVouchIncomplete Int
  deriving (Show, Eq)

requiredCountOfVouches :: Int
requiredCountOfVouches = 2

isWithinLastMonth :: UTCTime -> UTCTime -> Bool
isWithinLastMonth now vouchTime =
  addUTCTime (30 * nominalDay) vouchTime >= now

-- | Whether a vouch is allowed, given whether the voucher and the vouchee are
-- uploaders, the time, the vouches the voucher received and those the vouchee
-- already has (each a map from voucher to when they vouched), and the voucher.
judgeVouchWith
  :: Bool
  -> Bool
  -> UTCTime
  -> Map UserId UTCTime
  -> Map UserId UTCTime
  -> UserId
  -> Either VouchError VouchSuccess
judgeVouchWith voucherIsUploader voucheeIsUploader now vouchersForVoucher existingVouchers voucher
  | not voucherIsUploader
  = Left NotAnUploader
  -- You can only vouch for non-uploaders, so if this map has entries, the user is uploader because of these vouches.
  -- Make sure none of them are too recent.
  | Map.size vouchersForVoucher >= requiredCountOfVouches && any (isWithinLastMonth now) vouchersForVoucher
  = Left You'reTooNew
  | voucheeIsUploader
  = Left VoucheeAlreadyUploader
  | Map.size existingVouchers >= requiredCountOfVouches
  = Left AlreadySufficientlyVouched
  | voucher `Map.member` existingVouchers
  = Left YouAlreadyVouched
  | Map.size existingVouchers == requiredCountOfVouches - 1
  = Right AddVouchComplete
  | otherwise
  = Right (AddVouchIncomplete (requiredCountOfVouches - Map.size existingVouchers - 1))
