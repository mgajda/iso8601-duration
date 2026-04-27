{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}

-- Stolen from https://gist.github.com/nh2/16c84db9d10e8869d8ae

module Data.Time.ISO8601.Duration (
    Duration         (..)
  , DurDate          (..)
  , DurTime          (..)
  , DurYear          (..)
  , DurMonth         (..)
  , DurWeek          (..)
  , DurDay           (..)
  , DurHour          (..)
  , DurMinute        (..)
  , DurSecond        (..)
  , Sign             (..)
  , SignedDuration   (..)
  , parseDuration
  , duration
  , formatDuration
  , formatDurationB
  , addDuration
  , parseSignedDuration
  , signedDuration
  , formatSignedDuration
  , formatSignedDurationB
  , addSignedDuration
) where

import           Control.Applicative
import qualified Data.ByteString.Char8 as BS8
import           Data.Attoparsec.ByteString.Char8
import           Data.ByteString (ByteString)
import           Data.ByteString.Builder (Builder, toLazyByteString)
import qualified Data.ByteString.Lazy as LBS
import           Data.Fixed (Fixed (..), Pico)
import           Data.String (IsString, fromString)
import           Data.Time hiding (formatTime)



newtype DurSecond = DurSecond Pico                     deriving (Eq, Ord, Show)
data DurMinute = DurMinute Integer (Maybe DurSecond)   deriving (Eq, Ord, Show)
data DurHour   = DurHour   Integer (Maybe DurMinute)   deriving (Eq, Ord, Show)
data DurTime   = DurTimeHour   DurHour
               | DurTimeMinute DurMinute
               | DurTimeSecond DurSecond               deriving (Eq, Ord, Show)
newtype DurDay    = DurDay    Integer                  deriving (Eq, Ord, Show)
newtype DurWeek   = DurWeek   Integer                  deriving (Eq, Ord, Show)
data DurMonth  = DurMonth  Integer (Maybe DurDay)      deriving (Eq, Ord, Show)
data DurYear   = DurYear   Integer (Maybe DurMonth)    deriving (Eq, Ord, Show)
data DurDate   = DurDateDay   DurDay   (Maybe DurTime)
               | DurDateMonth DurMonth (Maybe DurTime)
               | DurDateYear  DurYear  (Maybe DurTime) deriving (Eq, Ord, Show)

data Duration  = DurationDate DurDate
               | DurationTime DurTime
               | DurationWeek DurWeek                  deriving (Eq, Ord, Show)


durSecond :: Parser DurSecond
durMinute :: Parser DurMinute
durHour   :: Parser DurHour
durTime   :: Parser DurTime
durDay    :: Parser DurDay
durWeek   :: Parser DurWeek
durMonth  :: Parser DurMonth
durYear   :: Parser DurYear
durDate   :: Parser DurDate
duration  :: Parser Duration

durSecond = DurSecond <$> (picoSeconds <* char 'S')
  where
    -- Strict XSD-style decimal: digits, optional '.' digits. No
    -- leading '.', no exponent. Reject (rather than truncate) more
    -- than 12 fractional digits — Pico cannot represent finer than
    -- 10^-12 s, so accepting them would silently lose information.
    picoSeconds :: Parser Pico
    picoSeconds = do
      whole <- decimal :: Parser Integer
      frac  <- option 0 (char '.' *> fractionalDigits)
      pure (MkFixed (whole * 1000000000000 + frac))
    fractionalDigits :: Parser Integer
    fractionalDigits = do
      ds <- takeWhile1 isDigit
      let n = BS8.length ds
      if n > 12
        then fail "DurSecond: fractional part exceeds picosecond precision"
        else
          let pad = BS8.append ds (BS8.replicate (12 - n) '0')
          in case BS8.readInteger pad of
               Just (i, rest) | BS8.null rest -> pure i
               _ -> fail "DurSecond: invalid fractional digits"
durMinute = DurMinute <$> (decimal <* char 'M') <*> optional durSecond
durHour   = DurHour   <$> (decimal <* char 'H') <*> optional durMinute
durTime   = char 'T' *> ((DurTimeHour <$> durHour) <|>
                         (DurTimeMinute <$> durMinute) <|>
                         (DurTimeSecond <$> durSecond))
durDay    = DurDay    <$> (decimal <* char 'D')
durWeek   = DurWeek   <$> (decimal <* char 'W')
durMonth  = DurMonth  <$> (decimal <* char 'M') <*> optional durDay
durYear   = DurYear   <$> (decimal <* char 'Y') <*> optional durMonth
durDate   = (DurDateDay   <$> durDay   <*> optional durTime) <|>
            (DurDateMonth <$> durMonth <*> optional durTime) <|>
            (DurDateYear  <$> durYear  <*> optional durTime)

duration  = char 'P' *> ((DurationDate <$> durDate) <|>
                         (DurationTime <$> durTime) <|>
                         (DurationWeek <$> durWeek))


parseDuration :: ByteString -> Either String Duration
parseDuration = parseOnly (duration <* endOfInput)


formatDuration :: Duration -> ByteString
formatDuration = runBuilder . formatDurationB

formatDurationB :: Duration -> Builder
formatDurationB dur = "P" <> case dur of
  DurationDate date -> formatDate date
  DurationTime time -> formatTime time
  DurationWeek week -> formatWeek week
  where
    formatSecond (DurSecond (MkFixed pico))  = formatPico pico <> "S"
    formatMinute (DurMinute minute mbSecond) =
      show' minute <> "M" <> maybe "" formatSecond mbSecond
    formatHour   (DurHour   hour   mbMinute) =
      show' hour   <> "H" <> maybe "" formatMinute mbMinute
    formatTime time = "T" <> case time of
      DurTimeSecond second -> formatSecond second
      DurTimeMinute minute -> formatMinute minute
      DurTimeHour   hour   -> formatHour   hour
    formatDay   (DurDay   day)           = show' day   <> "D"
    formatWeek  (DurWeek  week)          = show' week  <> "W"
    formatMonth (DurMonth month mbDay)   =
      show' month <> "M" <> maybe "" formatDay   mbDay
    formatYear  (DurYear  year  mbMonth) =
      show' year  <> "Y" <> maybe "" formatMonth mbMonth
    formatDate date = case date of
      DurDateDay   day   mbTime -> formatDay   day   <> maybe "" formatTime mbTime
      DurDateMonth month mbTime -> formatMonth month <> maybe "" formatTime mbTime
      DurDateYear  year  mbTime -> formatYear  year  <> maybe "" formatTime mbTime

runBuilder :: Builder -> ByteString
runBuilder = LBS.toStrict . toLazyByteString

show' :: (Show a, IsString b) => a -> b
show' = fromString . show

-- | Render an integer count of picoseconds as @WHOLE@ or
-- @WHOLE.FRAC@, with trailing zeros stripped from the fraction.
-- @0.5s@ becomes @"0.5"@, @1s@ becomes @"1"@.
formatPico :: Integer -> Builder
formatPico p
  | frac == 0 = show' whole
  | otherwise = show' whole <> "." <> fromString (stripTrailingZeros padded)
  where
    (whole, frac) = p `divMod` 1000000000000
    padded        = pad12 (show frac)
    pad12 s       = replicate (12 - length s) '0' ++ s
    stripTrailingZeros s = case dropWhile (== '0') (reverse s) of
                             [] -> "0"  -- unreachable: frac /= 0
                             rs -> reverse rs



addDuration :: Duration -> UTCTime -> UTCTime
addDuration (DurationDate s) = addDurationDate s
addDuration (DurationTime s) = addDurationTime s
addDuration (DurationWeek s) = addDurationWeek s

addDurationDate :: DurDate -> UTCTime -> UTCTime
addDurationDate (DurDateDay d dt) =
  maybe id addDurationTime dt . addDurDay d

addDurationDate (DurDateMonth m dt) =
  maybe id addDurationTime dt . addDurMonth m

addDurationDate (DurDateYear y dt) =
  maybe id addDurationTime dt . addDurYear y

addDurDay :: DurDay -> UTCTime -> UTCTime
addDurDay (DurDay s) (UTCTime d dt) = UTCTime (addDays s d) dt

addDurMonth :: DurMonth -> UTCTime -> UTCTime
addDurMonth (DurMonth s m) (UTCTime d dt) =
  maybe id addDurDay m $
  UTCTime (addGregorianMonthsRollOver s d) dt

addDurYear :: DurYear -> UTCTime -> UTCTime
addDurYear (DurYear s m) (UTCTime d dt) =
  maybe id addDurMonth m $
  UTCTime (addGregorianYearsRollOver s d) dt


addDurationTime :: DurTime -> UTCTime -> UTCTime
addDurationTime = addUTCTime . durTimeToNDT
  where
    durTimeToNDT (DurTimeHour   s) = durHourToNDT   s
    durTimeToNDT (DurTimeMinute s) = durMinuteToNDT s
    durTimeToNDT (DurTimeSecond s) = durSecondToNDT s

    durHourToNDT (DurHour s m) =
      fromIntegral (s * 60 * 60) + maybe 0 durMinuteToNDT m

    durMinuteToNDT (DurMinute s m) =
      fromIntegral (s * 60) + maybe 0 durSecondToNDT m

    durSecondToNDT (DurSecond s) = realToFrac s

addDurationWeek :: DurWeek -> UTCTime -> UTCTime
addDurationWeek (DurWeek w) = addDurDay (DurDay (w*7))


-- | Sign of a 'SignedDuration'. XML Schema 'xs:duration' (and
-- ISO 8601-2:2019) admit a leading @-@ to express a backward offset.
data Sign = Pos | Neg deriving (Eq, Ord, Show)

-- | A 'Duration' with an optional leading sign, matching the lexical
-- space of XML Schema @xs:duration@.
data SignedDuration = SignedDuration Sign Duration
  deriving (Eq, Ord, Show)

signedDuration :: Parser SignedDuration
signedDuration = SignedDuration <$> sign <*> duration
  where
    sign = (Neg <$ char '-') <|> pure Pos

parseSignedDuration :: ByteString -> Either String SignedDuration
parseSignedDuration = parseOnly (signedDuration <* endOfInput)

formatSignedDuration :: SignedDuration -> ByteString
formatSignedDuration = runBuilder . formatSignedDurationB

formatSignedDurationB :: SignedDuration -> Builder
formatSignedDurationB (SignedDuration s d) = signB s <> formatDurationB d
  where
    signB Pos = mempty
    signB Neg = "-"

-- | Add a signed duration. 'Neg' subtracts each component.
--
-- Subtraction walks the AST and applies negative steps directly
-- (e.g. @addGregorianMonthsRollOver (-n)@), since calendar arithmetic
-- is not symmetric: adding then subtracting the same month count can
-- shift end-of-month dates.
addSignedDuration :: SignedDuration -> UTCTime -> UTCTime
addSignedDuration (SignedDuration Pos d) = addDuration d
addSignedDuration (SignedDuration Neg d) = subDuration d

subDuration :: Duration -> UTCTime -> UTCTime
subDuration (DurationDate s) = subDurationDate s
subDuration (DurationTime s) = subDurationTime s
subDuration (DurationWeek s) = subDurationWeek s

subDurationDate :: DurDate -> UTCTime -> UTCTime
subDurationDate (DurDateDay d dt) =
  subDurDay d . maybe id subDurationTime dt
subDurationDate (DurDateMonth m dt) =
  subDurMonth m . maybe id subDurationTime dt
subDurationDate (DurDateYear y dt) =
  subDurYear y . maybe id subDurationTime dt

subDurDay :: DurDay -> UTCTime -> UTCTime
subDurDay (DurDay s) (UTCTime d dt) = UTCTime (addDays (negate s) d) dt

subDurMonth :: DurMonth -> UTCTime -> UTCTime
subDurMonth (DurMonth s m) t =
  let UTCTime d dt = maybe id subDurDay m t
  in UTCTime (addGregorianMonthsRollOver (negate s) d) dt

subDurYear :: DurYear -> UTCTime -> UTCTime
subDurYear (DurYear s m) t =
  let UTCTime d dt = maybe id subDurMonth m t
  in UTCTime (addGregorianYearsRollOver (negate s) d) dt

subDurationTime :: DurTime -> UTCTime -> UTCTime
subDurationTime = addUTCTime . negate . durTimeToNDT
  where
    durTimeToNDT (DurTimeHour   s) = durHourToNDT   s
    durTimeToNDT (DurTimeMinute s) = durMinuteToNDT s
    durTimeToNDT (DurTimeSecond s) = durSecondToNDT s

    durHourToNDT (DurHour s m) =
      fromIntegral (s * 60 * 60) + maybe 0 durMinuteToNDT m

    durMinuteToNDT (DurMinute s m) =
      fromIntegral (s * 60) + maybe 0 durSecondToNDT m

    durSecondToNDT (DurSecond s) = realToFrac s

subDurationWeek :: DurWeek -> UTCTime -> UTCTime
subDurationWeek (DurWeek w) = subDurDay (DurDay (w*7))
