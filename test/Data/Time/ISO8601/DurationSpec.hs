{-# OPTIONS_GHC -fno-warn-orphans #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
module Data.Time.ISO8601.DurationSpec (main, spec) where

import           Data.Time.ISO8601.Duration
import           Data.Time
import qualified Data.ByteString.Char8 as BS8
import           Data.Either (isLeft)
import           Data.String
import           Test.Hspec
import           Test.Hspec.QuickCheck (prop)
import           Test.QuickCheck

main :: IO ()
main = hspec spec

spec :: Spec
spec = do

  describe "format/parse" $ do

    prop "is idempotent" $ \(dur :: Duration) ->
      counterexample (BS8.unpack (formatDuration dur)) $
        parseDuration (formatDuration dur) === Right dur

    describe "works on hand picked examples" $ do
      tryExample "P3Y6M4DT12H30M5S"
      tryExample "P6M4D"

  describe "fractional seconds" $ do
    it "parses PT1.5S" $
      parseDuration "PT1.5S" `shouldBe`
        Right (DurationTime (DurTimeSecond (DurSecond 1.5)))
    it "parses PT0.001S" $
      parseDuration "PT0.001S" `shouldBe`
        Right (DurationTime (DurTimeSecond (DurSecond 0.001)))
    it "parses PT0.000000000001S (1 picosecond)" $
      parseDuration "PT0.000000000001S" `shouldBe`
        Right (DurationTime (DurTimeSecond (DurSecond 0.000000000001)))
    it "rejects sub-picosecond precision (femtoseconds)" $
      parseDuration "PT0.0000000000001S" `shouldSatisfy` isLeft
    it "rejects leading dot PT.5S" $
      parseDuration "PT.5S" `shouldSatisfy` isLeft
    it "rejects exponential PT1e2S" $
      parseDuration "PT1e2S" `shouldSatisfy` isLeft
    it "formats PT1S without spurious decimal" $
      formatDuration (DurationTime (DurTimeSecond (DurSecond 1)))
        `shouldBe` "PT1S"
    it "formats PT1.5S round-trip" $
      formatDuration (DurationTime (DurTimeSecond (DurSecond 1.5)))
        `shouldBe` "PT1.5S"
    it "strips trailing zeros (PT1.500S -> PT1.5S)" $
      fmap formatDuration (parseDuration "PT1.500S")
        `shouldBe` Right "PT1.5S"

  describe "addDuration" $ do
    itAddsDuration "P6D" (datetime 2016 11 22 13 14 0) (datetime 2016 11 28 13 14 0)
    itAddsDuration "P6DT5H4M" (datetime 2016 11 22 13 14 0) (datetime 2016 11 28 18 18 0)
    itAddsDuration "P6DT5H4M61S" (datetime 2016 11 22 13 14 0) (datetime 2016 11 28 18 19 1)
    itAddsDuration "P8W" (datetime 2016 11 22 13 14 0) (datetime 2017 1 17 13 14 0)

  describe "SignedDuration" $ do

    describe "parse" $ do
      it "accepts positive without sign" $
        parseSignedDuration "P1Y" `shouldBe`
          Right (SignedDuration Pos (unsafeParseDuration "P1Y"))
      it "accepts negative" $
        parseSignedDuration "-P1Y" `shouldBe`
          Right (SignedDuration Neg (unsafeParseDuration "P1Y"))
      it "rejects bare minus" $
        parseSignedDuration "-" `shouldSatisfy` isLeft

    describe "format" $ do
      it "omits sign for Pos" $
        formatSignedDuration (SignedDuration Pos (unsafeParseDuration "P1Y"))
          `shouldBe` "P1Y"
      it "emits leading minus for Neg" $
        formatSignedDuration (SignedDuration Neg (unsafeParseDuration "P1Y"))
          `shouldBe` "-P1Y"

    prop "format/parse round-trips" $ \(sd :: SignedDuration) ->
      counterexample (BS8.unpack (formatSignedDuration sd)) $
        parseSignedDuration (formatSignedDuration sd) === Right sd

  describe "addSignedDuration" $ do
    it "Neg P6D subtracts six days" $
      addSignedDuration
        (SignedDuration Neg (unsafeParseDuration "P6D"))
        (datetime 2016 11 28 13 14 0)
        `shouldBe` datetime 2016 11 22 13 14 0
    it "Neg PT5H4M subtracts hours and minutes" $
      addSignedDuration
        (SignedDuration Neg (unsafeParseDuration "PT5H4M"))
        (datetime 2016 11 28 18 18 0)
        `shouldBe` datetime 2016 11 28 13 14 0
    it "Pos P6D matches addDuration" $
      addSignedDuration
        (SignedDuration Pos (unsafeParseDuration "P6D"))
        (datetime 2016 11 22 13 14 0)
        `shouldBe` addDuration (unsafeParseDuration "P6D")
                               (datetime 2016 11 22 13 14 0)

itAddsDuration :: Duration -> UTCTime -> UTCTime -> SpecWith (Arg Expectation)
itAddsDuration d t e = it msg $ d `addDuration` t `shouldBe` e where
  msg = show (formatDuration d) ++ " `addDuration` " ++ show t ++ " == " ++ show e
    
unsafeParseDuration :: BS8.ByteString -> Duration
unsafeParseDuration = either (const (error "unparsable")) id . parseDuration

datetime :: Integer -> Int -> Int -> Int -> Int -> Int -> UTCTime
datetime y m d h m' s = UTCTime (fromGregorian y m d) (fromIntegral (h*3600+m'*60+s))

instance IsString Duration where
  fromString = unsafeParseDuration . fromString

tryExample :: BS8.ByteString -> SpecWith (Arg Expectation)
tryExample str = it ("parses "  ++ BS8.unpack str) $
  fmap formatDuration (parseDuration str) `shouldBe` Right str


instance Arbitrary DurSecond where arbitrary = DurSecond <$> (getPositive <$> arbitrary)
instance Arbitrary DurMinute where arbitrary = DurMinute <$> (getPositive <$> arbitrary) <*> arbitrary
instance Arbitrary DurHour   where arbitrary = DurHour   <$> (getPositive <$> arbitrary) <*> arbitrary
instance Arbitrary DurTime   where arbitrary = oneof [ DurTimeHour <$> arbitrary
                                                     , DurTimeMinute <$> arbitrary
                                                     , DurTimeSecond <$> arbitrary
                                                     ]
instance Arbitrary DurDay   where arbitrary = DurDay   <$> (getPositive <$> arbitrary)
instance Arbitrary DurWeek  where arbitrary = DurWeek  <$> (getPositive <$> arbitrary)
instance Arbitrary DurMonth where arbitrary = DurMonth <$> (getPositive <$> arbitrary) <*> arbitrary
instance Arbitrary DurYear  where arbitrary = DurYear  <$> (getPositive <$> arbitrary) <*> arbitrary
instance Arbitrary DurDate  where arbitrary = oneof [ DurDateDay   <$> arbitrary <*> arbitrary
                                                    , DurDateMonth <$> arbitrary <*> arbitrary
                                                    , DurDateYear  <$> arbitrary <*> arbitrary
                                                    ]
instance Arbitrary Duration where arbitrary = oneof [ DurationDate <$> arbitrary
                                                    , DurationTime <$> arbitrary
                                                    , DurationWeek <$> arbitrary
                                                    ]
instance Arbitrary Sign     where arbitrary = elements [Pos, Neg]
instance Arbitrary SignedDuration where
  arbitrary = SignedDuration <$> arbitrary <*> arbitrary
