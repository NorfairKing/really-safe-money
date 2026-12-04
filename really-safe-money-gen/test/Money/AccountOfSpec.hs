{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Money.AccountOfSpec (spec) where

import Data.GenValidity.Vector ()
import Data.Proxy
import Data.Vector (Vector)
import qualified Data.Vector as V
import Money.Account (Account (..))
import qualified Money.Account as Account
import Money.Account.Gen ()
import Money.AccountOf (AccountOf (..), Distribution (..), Rounding (..))
import qualified Money.AccountOf as AccountOf
import Money.AccountOf.Gen ()
import Money.Amount (Amount (..))
import Money.AmountOf.Gen ()
import Money.ConversionRateOf (ConversionRateOf (..))
import Money.ConversionRateOf.Gen ()
import Money.Currency (IsCurrencyType (..))
import Money.Currency.TestUtils
import Money.QuantisationFactor (unQuantisationFactor)
import Numeric.DecimalLiteral (DecimalLiteral (..))
import Numeric.DecimalLiteral.Gen ()
import Test.Syd
import Test.Syd.Validity
import Prelude hiding (abs, fromRational, subtract, sum, toRational)
import qualified Prelude

spec :: Spec
spec = forallCurrencies $ \(Proxy :: Proxy currency) -> do
  genValidSpec @(AccountOf currency)
  eqSpec @(AccountOf currency)
  ordSpec @(AccountOf currency)
  showReadSpec @(AccountOf currency)

  let toMinimalQuantisations = AccountOf.toMinimalQuantisations @currency
  describe "toMinimalQuantisations" $
    it "produces valid accounts" $
      producesValid toMinimalQuantisations

  let fromMinimalQuantisations = AccountOf.fromMinimalQuantisations @currency
  describe "fromMinimalQuantisations" $ do
    it "produces valid accounts" $
      producesValid fromMinimalQuantisations

    it "roundtrips with toMinimalQuantisations" $
      forAllValid $ \account ->
        fromMinimalQuantisations (toMinimalQuantisations account) `shouldBe` Just account

  describe "fromAmount" $
    it "produces valid AccountOfs" $
      producesValid (AccountOf.fromAmount @currency)

  describe "fromAmountOf" $
    it "produces valid AccountOfs" $
      producesValid (AccountOf.fromAmountOf @currency)

  let toRational = AccountOf.toRational @currency
  describe "toRational" $ do
    it "produces valid Rationals when the quantisation factor is nonzero" $
      producesValid toRational

  let fromRational = AccountOf.fromRational @currency
  describe "fromRational" $ do
    it "produces valid rational" $
      producesValid fromRational

    it "roundtrips with toRational" $
      forAllValid $ \account ->
        case fromRational (toRational account) of
          Nothing -> pure () -- Fine
          Just account' -> account' `shouldBe` account

    it "delegates to Account.fromRational" $
      forAllValid $ \r ->
        fmap AccountOf.toAccount (fromRational r)
          `shouldBe` Account.fromRational (quantisationFactor (Proxy @currency)) r

  let toDouble = AccountOf.toDouble @currency
  describe "toDouble" $ do
    it "produces valid Doubles when the quantisation factor is nonzero" $
      producesValid toDouble

  let fromDouble = AccountOf.fromDouble @currency
  describe "fromDouble" $ do
    it "produces valid rational" $
      producesValid fromDouble

    it "roundtrips with toDouble" $
      forAllValid $ \account ->
        case fromDouble (toDouble account) of
          Nothing -> pure () -- Fine
          Just account' -> toDouble account' `shouldBe` toDouble account

    it "delegates to Account.fromDouble" $
      forAllValid $ \d ->
        fmap AccountOf.toAccount (fromDouble d)
          `shouldBe` Account.fromDouble (quantisationFactor (Proxy @currency)) d

  describe "toDecimalLiteral" $ do
    let to = AccountOf.toDecimalLiteral :: AccountOf currency -> Maybe DecimalLiteral
    it "produces valid decimal literals" $
      producesValid to

    it "roundtrips an account through its decimal literal" $
      forAllValid $ \account ->
        case to account of
          Nothing -> expectationFailure "every account has a decimal literal"
          Just dl -> AccountOf.fromDecimalLiteral dl `shouldBe` Just account

  describe "fromDecimalLiteral" $ do
    let from = AccountOf.fromDecimalLiteral :: DecimalLiteral -> Maybe (AccountOf currency)
    it "produces valid accounts" $
      producesValid from

    it "parses the integer literal 1 as one whole unit" $
      from (DecimalLiteral (Just True) 1 0)
        `shouldBe` Just (AccountOf (Positive (Amount (fromIntegral (unQuantisationFactor (quantisationFactor (Proxy @currency)))))))

  let zero = AccountOf.zero @currency
  let add = AccountOf.add @currency
  describe "add" $ do
    it "produces valid amounts" $
      producesValid2 add

    it "has a left-identity: zero" $
      forAllValid $ \a ->
        add zero a `shouldBe` Just a

    it "has a right-identity: zero" $
      forAllValid $ \a ->
        add a zero `shouldBe` Just a

    it "is associative when both succeed" $
      forAllValid $ \a1 ->
        forAllValid $ \a2 ->
          forAllValid $ \a3 -> do
            let errOrL = add <$> add a1 a2 <*> pure a3
            let errOrR = add <$> pure a1 <*> add a2 a3
            case (,) <$> errOrL <*> errOrR of
              Nothing -> pure () -- Fine.
              Just (l, r) -> l `shouldBe` r

    it "is commutative" $
      forAllValid $ \a1 ->
        forAllValid $ \a2 ->
          add a1 a2 `shouldBe` add a2 a1

    it "matches what you would get with Integer, if nothing fails" $
      forAllValid $ \a1 ->
        forAllValid $ \a2 -> do
          let errOrAccountOf = add a1 a2
          case errOrAccountOf of
            Nothing -> pure () -- Fine.
            Just amountResult -> do
              let integerResult =
                    toMinimalQuantisations a1
                      + toMinimalQuantisations a2
              toMinimalQuantisations amountResult
                `shouldBe` integerResult

  let sum = AccountOf.sum @Vector @currency
  describe "sum" $ do
    it "produces valid amounts" $
      producesValid sum

    it "sums the empty vector to zero" $
      sum V.empty `shouldBe` Just zero

    it "sums a singleton to itself" $
      forAllValid $ \a ->
        sum (V.singleton a) `shouldBe` Just a

    it "matches what you would get with Integer, if nothing fails" $
      forAllValid $ \as -> do
        let errOrAccount = sum as
        case errOrAccount of
          Nothing -> pure () -- Fine.
          Just amountResult -> do
            let integerResult = Prelude.sum $ V.map toMinimalQuantisations as
            toMinimalQuantisations amountResult
              `shouldBe` integerResult

  let subtract = AccountOf.subtract @currency
  describe "subtract" $ do
    it "has a right-identity: zero" $
      forAllValid $ \a ->
        subtract a zero `shouldBe` Just a

    it "subtracting an account from itself is zero" $
      forAllValid $ \a ->
        subtract a a `shouldBe` Just zero

    it "matches what you would get with Integer, if nothing fails" $
      forAllValid $ \a1 ->
        forAllValid $ \a2 -> do
          let errOrAccountOf = subtract a1 a2
          case errOrAccountOf of
            Nothing -> pure () -- Fine.
            Just amountResult -> do
              let integerResult =
                    AccountOf.toMinimalQuantisations a1
                      - AccountOf.toMinimalQuantisations a2
              AccountOf.toMinimalQuantisations amountResult
                `shouldBe` integerResult

  let abs = AccountOf.abs @currency
  describe "abs" $ do
    it "produces valid amounts" $
      producesValid abs

  let negate' = AccountOf.negate @currency
  describe "negate" $ do
    it "produces valid amounts" $
      producesValid negate'

  let multiply = AccountOf.multiply @currency
  describe "multiply" $ do
    it "produces valid amounts" $
      producesValid2 multiply

    it "has an identity: 1" $
      forAllValid $ \a ->
        multiply 1 a `shouldBe` Just a

    it "is absorbed by 0" $
      forAllValid $ \a ->
        multiply 0 a `shouldBe` Just zero

    -- A x (B + C) == A x B + A x C
    it "is distributive with add when both succeed" $
      forAllValid $ \a ->
        forAllValid $ \b ->
          forAllValid $ \c -> do
            let errOrL :: Maybe (AccountOf currency)
                errOrL = do
                  d <- add b c
                  multiply a d
            let errOrR :: Maybe (AccountOf currency)
                errOrR = do
                  d <- multiply a b
                  e <- multiply a c
                  add d e
            case (,) <$> errOrL <*> errOrR of
              Nothing -> pure () -- Fine
              Just (l, r) -> l `shouldBe` r

    it "matches what you would get with Integer, if nothing fails" $
      forAllValid $ \f ->
        forAllValid $ \a -> do
          let errOrAccountOf = multiply f a
          case errOrAccountOf of
            Nothing -> pure () -- Fine.
            Just amountResult -> do
              let integerResult =
                    toInteger f
                      * AccountOf.toMinimalQuantisations a
              AccountOf.toMinimalQuantisations amountResult
                `shouldBe` integerResult

  let distribute = AccountOf.distribute @currency
  describe "distribute" $ do
    eqSpec @(AccountOf.AccountDistributionOf currency)
    showReadSpec @(AccountOf.AccountDistributionOf currency)

    it "produces valid amounts" $
      producesValid2 distribute

    it "distributes 4 into 2 equal chunks of 2" $
      case (AccountOf.fromMinimalQuantisations 4, AccountOf.fromMinimalQuantisations 2) of
        (Just a, Just chunk) ->
          distribute a 2 `shouldBe` DistributedIntoEqualChunks 2 chunk
        _ -> expectationFailure "Could not construct accounts"

    it "produces results that sum up to the greater whole" $
      forAllValid $ \a ->
        forAllValid $ \f ->
          let distribution = distribute a f
           in case distribution of
                DistributedIntoZeroChunks -> f `shouldBe` 0
                DistributedZero -> a `shouldBe` zero
                DistributedIntoEqualChunks chunks chunkSize -> multiply (fromIntegral chunks) chunkSize `shouldBe` Just a
                DistributedIntoUnequalChunks
                  numberOfLargerChunks
                  largerChunk
                  numberOfSmallerChunks
                  smallerChunk -> do
                    let errOrLargerChunksAccountOf = AccountOf.multiply (fromIntegral numberOfLargerChunks) largerChunk
                    let errOrSmallerChunksAccountOf = AccountOf.multiply (fromIntegral numberOfSmallerChunks) smallerChunk
                    let errOrTotal = do
                          largerChunksAccountOf <- errOrLargerChunksAccountOf
                          smallerChunksAccountOf <- errOrSmallerChunksAccountOf
                          AccountOf.add largerChunksAccountOf smallerChunksAccountOf
                    let ctx =
                          unlines
                            [ "distribution:",
                              ppShow distribution,
                              unwords ["errOrLargerChunksAccountOf  ", show errOrLargerChunksAccountOf],
                              unwords ["errOrSmallerChunksAccountOf ", show errOrSmallerChunksAccountOf],
                              unwords ["errOrTotal               ", show errOrTotal]
                            ]
                    context ctx $ errOrTotal `shouldBe` Just a

  let fraction = AccountOf.fraction @currency
  describe "fraction" $ do
    it "produces valid amounts" $
      producesValid3 fraction

    it "delegates to Account.fraction" $
      forAllValid $ \rounding ->
        forAllValid $ \a ->
          forAllValid $ \f ->
            let (ma, r) = Account.fraction rounding (AccountOf.toAccount a) f
             in fraction rounding a f `shouldBe` (AccountOf.fromAccount <$> ma, r)

    it "multiplying by one is the identity" $
      forAllValid $ \a ->
        fst (fraction RoundNearest a 1) `shouldBe` Just a

    it "Produces a result that can be multiplied back" $
      forAllValid $ \rounding ->
        forAllValid $ \account ->
          forAllValid $ \requestedFraction ->
            let result = fraction rounding account requestedFraction
                (mFractionalAccountOf, actualFraction) = result
             in case mFractionalAccountOf of
                  Nothing -> pure () -- Fine.
                  Just fractionalAccountOf ->
                    if actualFraction == 0
                      then pure () -- Fine.
                      else
                        context (show result) $
                          fromIntegral (toMinimalQuantisations fractionalAccountOf) / actualFraction
                            `shouldBe` fromIntegral (toMinimalQuantisations account)

  forallCurrencies $ \(Proxy :: Proxy to) -> do
    describe "rate" $ do
      let rate = AccountOf.rate @currency @to
      it "produces valid amounts" $
        producesValid2 rate

      it "delegates to Account.rate" $
        forAllValid $ \a1 ->
          forAllValid $ \a2 ->
            fmap unConversionRateOf (rate a1 a2)
              `shouldBe` Account.rate
                (quantisationFactor (Proxy @currency))
                (AccountOf.toAccount a1)
                (quantisationFactor (Proxy @to))
                (AccountOf.toAccount a2)

    describe "convert" $ do
      let convert = AccountOf.convert @currency @to
      it "produces valid amounts" $
        producesValid3 convert

      it "delegates to Account.convert" $
        forAllValid $ \rounding ->
          forAllValid $ \a ->
            forAllValid $ \cr -> do
              let (ma, mcr) = convert rounding a cr
              let (ma', mcr') =
                    Account.convert
                      rounding
                      (quantisationFactor (Proxy @currency))
                      (AccountOf.toAccount a)
                      (unConversionRateOf cr)
                      (quantisationFactor (Proxy @to))
              (fmap AccountOf.toAccount ma, fmap unConversionRateOf mcr)
                `shouldBe` (ma', mcr')

  describe "format" $ do
    let format = AccountOf.format @currency
    it "produces valid strings" $
      producesValid format

    it "delegates to Account.format" $
      forAllValid $ \a ->
        format a `shouldBe` Account.format (quantisationFactor (Proxy @currency)) (AccountOf.toAccount a)
