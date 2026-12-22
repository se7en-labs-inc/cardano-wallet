{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Copyright: © 2026 Cardano Foundation
-- License: Apache-2.0
--
-- Properties of the wallet's view of the sub-transactions of a Dijkstra
-- transaction.
module Cardano.Wallet.Primitive.Ledger.Read.TxSpec
    ( spec
    ) where

import Cardano.Crypto.Hash.Class
    ( hashToBytes
    )
import Cardano.Ledger.Address
    ( Addr
    , DirectDeposits (..)
    , Withdrawals
    )
import Cardano.Ledger.Alonzo.Tx
    ( AlonzoEraTx (isPhase2ValidTxL)
    , IsPhase2Valid (..)
    )
import Cardano.Ledger.Api
    ( ConwayEra
    , DijkstraEra
    )
import Cardano.Ledger.Coin
    ( Coin
    )
import Cardano.Ledger.Dijkstra.TxBody
    ( DijkstraEraTxBody (..)
    )
import Cardano.Ledger.Hashes
    ( extractHash
    )
import Cardano.Ledger.TxIn
    ( TxId (..)
    , TxIn
    )
import Cardano.Ledger.Val
    ( inject
    )
import Cardano.Wallet.Primitive.Ledger.Read.Tx
    ( SubTx
    , getDirectDeposits
    , getSubTransactions
    , primitiveSubTx
    , primitiveTx
    )
import Cardano.Wallet.Primitive.Ledger.Read.Tx.Features.Withdrawals
    ( fromLedgerWithdrawals
    )
import Cardano.Wallet.Read
    ( Tx (..)
    )
import Control.Lens
    ( (&)
    , (.~)
    )
import Data.Function
    ( on
    )
import Data.List
    ( nubBy
    )
import Data.Map.Strict
    ( Map
    )
import Data.Set
    ( Set
    )
import Test.Cardano.Ledger.Core.Arbitrary
    (
    )
import Test.Hspec
    ( Spec
    , describe
    , it
    )
import Test.QuickCheck
    ( Gen
    , Property
    , arbitrary
    , choose
    , conjoin
    , forAll
    , listOf1
    , property
    , vectorOf
    , (===)
    )
import Prelude

import qualified Cardano.Ledger.Core as L
import qualified Cardano.Wallet.Primitive.Types.Coin as W
import qualified Cardano.Wallet.Primitive.Types.Hash as W
import qualified Cardano.Wallet.Primitive.Types.RewardAccount as W
import qualified Cardano.Wallet.Primitive.Types.Tx.Tx as W
import qualified Data.Map.Strict as Map
import qualified Data.OMap.Strict as OMap
import qualified Data.Sequence.Strict as StrictSeq

spec :: Spec
spec = describe "Cardano.Wallet.Primitive.Ledger.Read.TxSpec" $ do
    describe "getSubTransactions" $ do
        it "lists the sub-transactions of a valid transaction in order"
            $ property prop_subTransactionsInOrder
        it "lists none for a phase-2 invalid transaction"
            $ property prop_noSubTransactionsWhenInvalid
        it "lists none for a Conway transaction"
            $ getSubTransactions (Tx (L.mkBasicTx L.mkBasicTxBody) :: Tx ConwayEra)
                === []
    describe "primitiveSubTx" $ do
        it "converts the fields a top-level transaction shares with it"
            $ property prop_subTxSharedFields
        it "has its own id, no fee, no collateral, no CBOR, and is valid"
            $ property prop_subTxOwnFields
    describe "getDirectDeposits" $ do
        it "reads the deposits of each body under the level of that body"
            $ property prop_directDepositsByLevel
        it "reads what the bodies declare whatever the validity"
            $ property prop_directDepositsWhenInvalid
        it "reads none from a Conway transaction"
            $ getDirectDeposits (Tx (L.mkBasicTx L.mkBasicTxBody) :: Tx ConwayEra)
                === Map.empty
        it
            "gives the deposits of a top-level transaction to its wallet transaction"
            $ property prop_primitiveTxDirectDeposits

{-------------------------------------------------------------------------------
                                  Properties
-------------------------------------------------------------------------------}

prop_subTransactionsInOrder :: Property
prop_subTransactionsInOrder =
    forAll (choose (0, 4)) $ \n ->
        forAll (vectorOf n genSubTxFields) $ \fields ->
            let subs = mkSubTx <$> fields
                top = Tx @DijkstraEra $ mkTopTx Phase2Valid subs
            in  (L.txIdTx <$> getSubTransactions top)
                    === (L.txIdTx <$> nubBy ((==) `on` L.txIdTx) subs)

prop_noSubTransactionsWhenInvalid :: Property
prop_noSubTransactionsWhenInvalid =
    forAll (listOf1 genSubTxFields) $ \fields ->
        let top = Tx @DijkstraEra $ mkTopTx Phase2Invalid (mkSubTx <$> fields)
        in  getSubTransactions top === []

-- | A sub-transaction converts like a top-level transaction that has the same
-- inputs, outputs and withdrawals.
prop_subTxSharedFields :: Property
prop_subTxSharedFields =
    forAll genSubTxFields $ \fields ->
        let sub = primitiveSubTx (mkSubTx fields)
            top = primitiveTx (Tx @DijkstraEra (mkTopTxWith fields))
        in  conjoin
                [ W.resolvedInputs sub === W.resolvedInputs top
                , W.outputs sub === W.outputs top
                , W.withdrawals sub === W.withdrawals top
                , Map.mapKeys snd (W.directDeposits sub)
                    === Map.mapKeys snd (W.directDeposits top)
                , W.metadata sub === W.metadata top
                ]

prop_subTxOwnFields :: Property
prop_subTxOwnFields =
    forAll genSubTxFields $ \fields ->
        let ledgerSub = mkSubTx fields
            sub = primitiveSubTx ledgerSub
            TxId ledgerId = L.txIdTx ledgerSub
        in  conjoin
                [ W.txId sub === W.Hash (hashToBytes (extractHash ledgerId))
                , W.fee sub === Just (W.Coin 0)
                , W.resolvedCollateralInputs sub === []
                , W.collateralOutput sub === Nothing
                , W.txCBOR sub === Nothing
                , W.scriptValidity sub === Just W.TxScriptValid
                ]

-- | The deposits of the top-level body are at the top level, and those of a
-- sub-transaction are under the id of that sub-transaction.
prop_directDepositsByLevel :: Property
prop_directDepositsByLevel =
    forAll genSubTxFields $ \topFields ->
        forAll (choose (0, 4)) $ \n ->
            forAll (vectorOf n genSubTxFields) $ \fields ->
                let subs =
                        nubBy
                            ((==) `on` (L.txIdTx . fst))
                            [(mkSubTx f, f) | f <- fields]
                    top =
                        mkTopTxWith topFields
                            & L.bodyTxL . subTransactionsTxBodyL
                                .~ OMap.fromFoldable (fst <$> subs)
                in  getDirectDeposits (Tx @DijkstraEra top)
                        === Map.unions
                            ( atLevel W.TopLevel (fieldDirectDeposits topFields)
                                : [ atLevel
                                        (W.SubTxLevel (walletTxId sub))
                                        (fieldDirectDeposits f)
                                  | (sub, f) <- subs
                                  ]
                            )

prop_directDepositsWhenInvalid :: Property
prop_directDepositsWhenInvalid =
    forAll genSubTxFields $ \fields ->
        let valid = mkTopTxWith fields
            invalid = valid & isPhase2ValidTxL .~ Phase2Invalid
        in  getDirectDeposits (Tx @DijkstraEra invalid)
                === getDirectDeposits (Tx @DijkstraEra valid)

prop_primitiveTxDirectDeposits :: Property
prop_primitiveTxDirectDeposits =
    forAll genSubTxFields $ \fields ->
        forAll (listOf1 genSubTxFields) $ \subFields ->
            let top =
                    mkTopTxWith fields
                        & L.bodyTxL . subTransactionsTxBodyL
                            .~ OMap.fromFoldable (mkSubTx <$> subFields)
                tx = Tx @DijkstraEra top
            in  W.directDeposits (primitiveTx tx) === getDirectDeposits tx

atLevel
    :: W.TxLevel
    -> DirectDeposits
    -> Map (W.TxLevel, W.RewardAccount) W.Coin
atLevel level =
    Map.mapKeys (level,) . fromLedgerWithdrawals . unDirectDeposits

walletTxId :: SubTx -> W.Hash "Tx"
walletTxId sub =
    let TxId ledgerId = L.txIdTx sub
    in  W.Hash (hashToBytes (extractHash ledgerId))

{-------------------------------------------------------------------------------
                                  Generators
-------------------------------------------------------------------------------}

data SubTxFields = SubTxFields
    { fieldInputs :: Set TxIn
    , fieldOutputs :: [(Addr, Coin)]
    , fieldWithdrawals :: Withdrawals
    , fieldDirectDeposits :: DirectDeposits
    }
    deriving (Show)

genSubTxFields :: Gen SubTxFields
genSubTxFields =
    SubTxFields
        <$> arbitrary
        <*> (choose (0, 3) >>= flip vectorOf arbitrary)
        <*> arbitrary
        <*> arbitrary

mkSubTx :: SubTxFields -> SubTx
mkSubTx f =
    L.mkBasicTx
        $ L.mkBasicTxBody
        & L.inputsTxBodyL .~ fieldInputs f
        & L.outputsTxBodyL .~ outputsOf f
        & L.withdrawalsTxBodyL .~ fieldWithdrawals f
        & directDepositsTxBodyL .~ fieldDirectDeposits f

-- | A top-level transaction with the given validity flag whose
-- sub-transactions are the given ones.
mkTopTx :: IsPhase2Valid -> [SubTx] -> L.Tx L.TopTx DijkstraEra
mkTopTx valid subs =
    L.mkBasicTx
        ( L.mkBasicTxBody
            & subTransactionsTxBodyL .~ OMap.fromFoldable subs
        )
        & isPhase2ValidTxL .~ valid

-- | A valid top-level transaction with the given fields and no
-- sub-transactions.
mkTopTxWith :: SubTxFields -> L.Tx L.TopTx DijkstraEra
mkTopTxWith f =
    L.mkBasicTx
        ( L.mkBasicTxBody
            & L.inputsTxBodyL .~ fieldInputs f
            & L.outputsTxBodyL .~ outputsOf f
            & L.withdrawalsTxBodyL .~ fieldWithdrawals f
            & directDepositsTxBodyL .~ fieldDirectDeposits f
        )
        & isPhase2ValidTxL .~ Phase2Valid

outputsOf :: SubTxFields -> StrictSeq.StrictSeq (L.TxOut DijkstraEra)
outputsOf f =
    StrictSeq.fromList
        [L.mkBasicTxOut addr (inject coin) | (addr, coin) <- fieldOutputs f]
