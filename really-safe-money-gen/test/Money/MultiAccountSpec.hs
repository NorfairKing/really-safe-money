{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Money.MultiAccountSpec (spec) where

import Data.GenValidity.Vector ()
import qualified Data.Map.Strict as M
import Data.Ratio ((%))
import Data.Vector (Vector)
import qualified Data.Vector as V
import Money.Account (Account (..), Rounding (..))
import qualified Money.Account as Account
import Money.Amount (Amount (..))
import Money.ConversionRate (ConversionRate (..))
import qualified Money.ConversionRate as ConversionRate
import Money.ConversionRate.Gen ()
import Money.Currency
import Money.MultiAccount (MultiAccount (..), Rounded (..))
import qualified Money.MultiAccount as MultiAccount
import Money.MultiAccount.Gen ()
import Money.QuantisationFactor (QuantisationFactor (..))
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  showReadSpec @(MultiAccount Currency)
  modifyMaxSuccess (* 10) $ do
    genValidSpec @(MultiAccount Currency)
    eqSpec @(MultiAccount Currency)
    ordSpec @(MultiAccount Currency)

    it "is invalid when it contains a zero account" $
      forAllValid $ \(currency :: Currency) ->
        shouldBeInvalid (MultiAccount (M.singleton currency Account.zero))

    it "is invalid when it contains a currency with a zero quantisation factor" $
      forAllValid $ \symbol ->
        shouldBeInvalid (MultiAccount (M.singleton (Currency symbol (QuantisationFactor 0)) (Positive (Amount 1))))

    describe "fromAccount" $ do
      it "produces valid amounts" $ do
        producesValid2 (MultiAccount.fromAccount @Currency)

      it "returns zero when given a zero account" $
        forAllValid $ \(currency :: Currency) ->
          MultiAccount.fromAccount currency Account.zero `shouldBe` MultiAccount.zero

      it "returns a singleton when given a positive non-zero account" $
        forAllValid $ \(currency :: Currency) ->
          let nonZero = Positive (Amount 1)
           in MultiAccount.fromAccount currency nonZero
                `shouldBe` MultiAccount (M.singleton currency nonZero)

      it "returns a singleton when given a negative account" $
        forAllValid $ \(currency :: Currency) ->
          let acc = Negative (Amount 1)
           in MultiAccount.fromAccount currency acc
                `shouldBe` MultiAccount (M.singleton currency acc)

    describe "zero" $ do
      it "is valid" $
        shouldBeValid (MultiAccount.zero @Currency)

    describe "add" $ do
      it "produces valid amounts" $
        producesValid2 (MultiAccount.add @Currency)

      it "has a left-identity: zero" $
        forAllValid $ \a ->
          MultiAccount.add @Currency MultiAccount.zero a `shouldBe` Just a

      it "has a right-identity: zero" $
        forAllValid $ \a ->
          MultiAccount.add @Currency a MultiAccount.zero `shouldBe` Just a

      it "is associative when both succeed" $
        forAllValid $ \a1 ->
          forAllValid $ \a2 ->
            forAllValid $ \a3 -> do
              let errOrL = MultiAccount.add @Currency <$> MultiAccount.add a1 a2 <*> pure a3
              let errOrR = MultiAccount.add @Currency <$> pure a1 <*> MultiAccount.add a2 a3
              case (,) <$> errOrL <*> errOrR of
                Nothing -> pure () -- Fine.
                Just (l, r) -> l `shouldBe` r

      it "is commutative" $
        forAllValid $ \a1 ->
          forAllValid $ \a2 ->
            MultiAccount.add @Currency a1 a2 `shouldBe` MultiAccount.add @Currency a2 a1

    describe "subtract" $ do
      it "produces valid amounts" $
        producesValid2 (MultiAccount.subtract @Currency)

      it "has a right-identity: zero" $
        forAllValid $ \a ->
          MultiAccount.subtract @Currency a MultiAccount.zero `shouldBe` Just a

      it "subtracting a value from itself is zero" $
        forAllValid $ \a ->
          MultiAccount.subtract @Currency a a `shouldBe` Just MultiAccount.zero

    describe "sum" $ do
      it "produces valid amounts" $
        producesValid (MultiAccount.sum @Vector @Currency)

      it "sums the empty vector to zero" $
        MultiAccount.sum @Vector @Currency V.empty `shouldBe` Just MultiAccount.zero

      it "sums a singleton to itself" $
        forAllValid $ \a ->
          MultiAccount.sum @Vector @Currency (V.singleton a) `shouldBe` Just a

    describe "lookupAccount" $ do
      it "produces valid amounts" $
        producesValid2 (MultiAccount.lookupAccount @Currency)

      it "can find an added amount" $
        forAllValid $ \currency ->
          forAllValid $ \a ->
            (MultiAccount.lookupAccount @Currency currency <$> MultiAccount.addAccount @Currency MultiAccount.zero currency a) `shouldBe` Just a

    describe "addAmount" $ do
      it "produces valid amounts" $
        producesValid3 (MultiAccount.addAmount @Currency)

      it "adds an amount to the empty account as a positive entry" $
        forAllValid $ \cur ->
          forAllValid $ \a ->
            MultiAccount.addAmount @Currency MultiAccount.zero cur a
              `shouldBe` Just (MultiAccount.fromAccount cur (Positive a))

      it "computes this example correctly" $
        forAllValid $ \cur ->
          MultiAccount.addAccount (MultiAccount (M.fromList [(cur :: Currency, Positive (Amount 2))])) cur (Positive (Amount 1))
            `shouldBe` Just (MultiAccount (M.fromList [(cur, Positive (Amount 3))]))

      it "removes a zero amount" $
        forAllValid $ \cur ->
          MultiAccount.addAccount (MultiAccount (M.fromList [(cur :: Currency, Positive (Amount 1))])) cur (Negative (Amount 1))
            `shouldBe` Just MultiAccount.zero

      it "adds a non zero amount" $
        forAllValid $ \cur ->
          MultiAccount.addAccount MultiAccount.zero cur (Negative (Amount 1))
            `shouldBe` Just (MultiAccount (M.fromList [(cur :: Currency, Negative (Amount 1))]))

    describe "subtractAmount" $ do
      it "produces valid amounts" $
        producesValid3 (MultiAccount.subtractAmount @Currency)

      it "subtracts an amount from the empty account as a negative entry" $
        forAllValid $ \cur ->
          forAllValid $ \a ->
            MultiAccount.subtractAmount @Currency MultiAccount.zero cur a
              `shouldBe` Just (MultiAccount.fromAccount cur (Negative a))

      it "computes this example correctly" $
        forAllValid $ \cur ->
          MultiAccount.subtractAccount (MultiAccount (M.fromList [(cur :: Currency, Positive (Amount 2))])) cur (Positive (Amount 1))
            `shouldBe` Just (MultiAccount (M.fromList [(cur, Positive (Amount 1))]))

      it "removes a zero amount" $
        forAllValid $ \cur ->
          MultiAccount.subtractAccount (MultiAccount (M.fromList [(cur :: Currency, Positive (Amount 1))])) cur (Positive (Amount 1))
            `shouldBe` Just MultiAccount.zero

      it "adds a non zero amount" $
        forAllValid $ \cur ->
          MultiAccount.subtractAccount MultiAccount.zero cur (Positive (Amount 1))
            `shouldBe` Just (MultiAccount (M.fromList [(cur :: Currency, Negative (Amount 1))]))

    describe "addAccount" $ do
      it "produces valid amounts" $
        producesValid3 (MultiAccount.addAccount @Currency)

      it "is a no-op when adding a positive zero account" $
        forAllValid $ \(cur :: Currency) ->
          forAllValid $ \m ->
            MultiAccount.addAccount m cur (Positive (Amount 0))
              `shouldBe` Just m

      it "is a no-op when adding a negative zero account" $
        forAllValid $ \(cur :: Currency) ->
          forAllValid $ \m ->
            MultiAccount.addAccount m cur (Negative (Amount 0))
              `shouldBe` Just m

    describe "subtractAccount" $ do
      it "produces valid amounts" $
        producesValid3 (MultiAccount.subtractAccount @Currency)

      it "is a no-op when subtracting a positive zero account" $
        forAllValid $ \(cur :: Currency) ->
          forAllValid $ \m ->
            MultiAccount.subtractAccount m cur (Positive (Amount 0))
              `shouldBe` Just m

      it "is a no-op when subtracting a negative zero account" $
        forAllValid $ \(cur :: Currency) ->
          forAllValid $ \m ->
            MultiAccount.subtractAccount m cur (Negative (Amount 0))
              `shouldBe` Just m

      it "keeps the other currencies when subtracting less than the full account" $ do
        let chf = Currency "CHF" (QuantisationFactor 20)
        let usd = Currency "USD" (QuantisationFactor 100)
        MultiAccount.subtractAccount (MultiAccount (M.fromList [(chf, Positive (Amount 2)), (usd, Positive (Amount 3))])) chf (Positive (Amount 1))
          `shouldBe` Just (MultiAccount (M.fromList [(chf, Positive (Amount 1)), (usd, Positive (Amount 3))]))

      it "keeps the other currencies when subtracting from a missing currency" $ do
        let chf = Currency "CHF" (QuantisationFactor 20)
        let usd = Currency "USD" (QuantisationFactor 100)
        MultiAccount.subtractAccount (MultiAccount (M.fromList [(usd, Positive (Amount 3))])) chf (Positive (Amount 1))
          `shouldBe` Just (MultiAccount (M.fromList [(chf, Negative (Amount 1)), (usd, Positive (Amount 3))]))

    describe "convertAll" $ do
      it "reports rounding down when rounding down" $ do
        let qf = QuantisationFactor 1
        MultiAccount.convertAll RoundDown qf (const (ConversionRate (3 % 2), qf)) (MultiAccount.fromAccount () (Positive (Amount 1)))
          `shouldBe` (Just (Positive (Amount 1)), RoundedDown)

      it "reports rounding up when rounding up" $ do
        let qf = QuantisationFactor 1
        MultiAccount.convertAll RoundUp qf (const (ConversionRate (3 % 2), qf)) (MultiAccount.fromAccount () (Positive (Amount 1)))
          `shouldBe` (Just (Positive (Amount 2)), RoundedUp)

      it "reports not rounding when no rounding is necessary" $
        forAllValid $ \rounding -> do
          let qf = QuantisationFactor 1
          MultiAccount.convertAll rounding qf (const (ConversionRate 1, qf)) (MultiAccount.fromAccount () (Positive (Amount 1)))
            `shouldBe` (Just (Positive (Amount 1)), DidNotRound)

      it "produces the right result in this example" $ do
        forAllValid $ \rounding -> do
          let qfEur = QuantisationFactor 100
              eur = Currency "EUR" qfEur
          let qfChf = QuantisationFactor 20
              chf = Currency "CHF" qfChf
          let qfUsd = QuantisationFactor 100
              usd = Currency "USD" qfUsd
          let aEur = Positive (Amount 100)
          let aChf = Negative (Amount 20)
          let aUsd = Positive (Amount 100)
          let ma =
                MultiAccount $
                  M.fromList
                    [ (eur, aEur),
                      (usd, aUsd),
                      (chf, aChf)
                    ]
              func c = case currencySymbol c of
                "CHF" -> pure (ConversionRate 1, qfChf)
                "EUR" -> pure (ConversionRate 1.5, qfEur)
                "USD" -> pure (ConversionRate 2.0, qfUsd)
                _ -> expectationFailure "Should not happen."
          (mResult, _) <- MultiAccount.convertAllA rounding qfChf func ma
          mResult `shouldBe` Just (Positive (Amount 50))

      it "produces valid results when converting two currencies to one" $
        forAllValid $ \c1 ->
          forAllValid $ \c2 ->
            forAllValid $ \a1 ->
              forAllValid $ \a2 ->
                forAllValid $ \cr ->
                  forAllValid $ \rounding -> do
                    let (mResult, rounded) =
                          MultiAccount.convertAll
                            rounding
                            (currencyQuantisationFactor c1)
                            ( \c ->
                                if currencySymbol c == currencySymbol c1
                                  then (ConversionRate.oneToOne, currencyQuantisationFactor c1)
                                  else (cr, currencyQuantisationFactor c2)
                            )
                            (MultiAccount (M.fromList [(c1, a1), (c2, a2)]))
                    shouldBeValid mResult
                    rounded
                      `shouldSatisfy` ( \r -> case rounding of
                                          RoundDown -> r == RoundedDown || r == DidNotRound
                                          RoundNearest -> True
                                          RoundUp -> r == RoundedUp || r == DidNotRound
                                      )
