{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}

module Definitions (
    TSInterval (..)
  , toTSInterval
  , tsIntervalOverlaps
  , tsIntervalIsCrescent
  , tsIntervalIncludes
  , tsIntervalBefore
  , ReservationInterval (..)
  , User
  , Reservation (..)
  , Operation (..)
  ) where


import Data.Time.LocalTime
import Control.DeepSeq

import GHC.Generics (Generic)
import Data.Time.Clock
import Data.Time.Calendar.OrdinalDate (sundayStartWeek)
import Numeric.Natural

data TSInterval = TSInterval {
    tsiStart :: LocalTime
  , tsiEnd   :: LocalTime
  }
  deriving (Show, Read, Generic, NFData)

data ReservationInterval =
    Tonight
  | Weekend
  | RSInterval TSInterval
  deriving (Generic, NFData)

type User = String
data Reservation = Reservation {
    getUser :: User
  , getInterval :: TSInterval
  }
  deriving (Show, Read)

data Operation =
    OpNew ReservationInterval
  | OpRemove Natural
  | OpList
  | OpBanner
  | OpVersion
  deriving (Generic, NFData)

mkTSInterval :: LocalTime -> LocalTime -> TSInterval
mkTSInterval lt0 lt1 =
  TSInterval (trunc lt0) (trunc lt1)
  where
    trunc (LocalTime d (TimeOfDay h m _)) = LocalTime d (TimeOfDay h m 0)

toTSInterval :: ReservationInterval -> IO TSInterval
toTSInterval ri = do
  now0 <- utcToLocalTime <$> getCurrentTimeZone <*> getCurrentTime
  let ld   = localDay now0
      ltod = localTimeOfDay now0
      now  = LocalTime ld (TimeOfDay (todHour ltod) (todMin ltod) (todSec ltod))
      tod20 = TimeOfDay 20 0 0
      sevenToday  = LocalTime ld (TimeOfDay 07 0 0)
  case ri of
    Tonight ->
      let
        -- The start is at 20h00 or now, if it is already in the past
        -- If past midnight, books for the next night
        s = LocalTime ld $ max ltod tod20
        -- The end is always at 7h00 the next day
        e = addDays 1 sevenToday
      in
        return $ mkTSInterval s e
    Weekend ->
      -- The start for the weekend is always at 20h00 on Friday
      -- The end for the weekend is at 07h00 on Monday
      let
        daysUntilFriday = (12 - snd (sundayStartWeek ld)) `mod` 7
        -- If daysUntilFriday >=5, we are already at the weekend
        -- Disregards bookings on monday before 07h00 and places them
        -- on next weekend
        s = if daysUntilFriday >= 5
          then now
          else addDays daysUntilFriday (LocalTime ld tod20)
        e = if daysUntilFriday >= 5
          then addDays (daysUntilFriday - 4) sevenToday
          else addDays (daysUntilFriday + 3) sevenToday
      in
        return $ mkTSInterval s e
    (RSInterval tsi) -> return tsi
  where
    addDays n = addLocalTime (secondsToNominalDiffTime (24 * 3600 * fromIntegral (n :: Int)))

tsIntervalOverlaps :: TSInterval -> TSInterval -> Bool
tsIntervalOverlaps (TSInterval s0 e0) (TSInterval s1 e1) =
  (s0 >= s1 && s0 <= e1) ||
  (s1 >= s0 && s1 <= e0)

tsIntervalIsCrescent :: TSInterval -> Bool
tsIntervalIsCrescent (TSInterval s e) = e > s

tsIntervalIncludes :: TSInterval -> LocalTime -> Bool
tsIntervalIncludes (TSInterval s e) t = s <= t && t <= e

tsIntervalBefore :: TSInterval -> LocalTime -> Bool
tsIntervalBefore (TSInterval _ e) t = e < t
