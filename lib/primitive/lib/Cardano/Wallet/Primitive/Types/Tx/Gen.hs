{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -fno-warn-partial-type-signatures #-}

module Cardano.Wallet.Primitive.Types.Tx.Gen
    ( genTx
    , genTxLevel
    , genTxScriptValidity
    , shrinkTx
    , shrinkTxLevel
    , shrinkTxScriptValidity
    , TxWithoutId (..)
    , txWithoutIdToTx
    )
where

import Cardano.Wallet.Primitive.Types.Coin
    ( Coin (..)
    )
import Cardano.Wallet.Primitive.Types.Coin.Gen
    ( genCoinPositive
    , shrinkCoinPositive
    )
import Cardano.Wallet.Primitive.Types.Hash
    ( mockHash
    )
import Cardano.Wallet.Primitive.Types.RewardAccount
    ( RewardAccount (..)
    )
import Cardano.Wallet.Primitive.Types.RewardAccount.Gen
    ( genRewardAccount
    , shrinkRewardAccount
    )
import Cardano.Wallet.Primitive.Types.Tx
    ( Tx (..)
    , TxLevel (..)
    , TxMetadata (..)
    , TxScriptValidity (..)
    )
import Cardano.Wallet.Primitive.Types.Tx.Metadata.Gen
    ( genNestedTxMetadata
    , shrinkTxMetadata
    )
import Cardano.Wallet.Primitive.Types.Tx.TxIn
    ( TxIn (..)
    )
import Cardano.Wallet.Primitive.Types.Tx.TxIn.Gen
    ( genTxHash
    , genTxIn
    , shrinkTxHash
    , shrinkTxIn
    )
import Cardano.Wallet.Primitive.Types.Tx.TxOut
    ( TxOut (..)
    )
import Cardano.Wallet.Primitive.Types.Tx.TxOut.Gen
    ( genTxOut
    , shrinkTxOut
    )
import Data.Map.Strict
    ( Map
    )
import GHC.Generics
    ( Generic
    )
import Generics.SOP
    ( NP (..)
    )
import Test.QuickCheck
    ( Gen
    , liftArbitrary
    , liftArbitrary2
    , liftShrink
    , liftShrink2
    , listOf
    , listOf1
    , oneof
    , shrinkList
    , shrinkMapBy
    )
import Test.QuickCheck.Arbitrary.Generic
    ( genericArbitrary
    , genericShrink
    )
import Test.QuickCheck.Extra
    ( genMapWith
    , genericRoundRobinShrink
    , shrinkMapWith
    , (<:>)
    , (<@>)
    )
import Prelude

--------------------------------------------------------------------------------
-- Transactions generated according to the size parameter
--------------------------------------------------------------------------------

genTx :: Gen Tx
genTx = txWithoutIdToTx <$> genTxWithoutId

shrinkTx :: Tx -> [Tx]
shrinkTx = shrinkMapBy txWithoutIdToTx txToTxWithoutId shrinkTxWithoutId

data TxWithoutId = TxWithoutId
    { fee :: !(Maybe Coin)
    , resolvedInputs :: ![(TxIn, Maybe TxOut)]
    , resolvedCollateralInputs :: ![(TxIn, Maybe TxOut)]
    , outputs :: ![TxOut]
    , collateralOutput :: !(Maybe TxOut)
    , metadata :: !(Maybe TxMetadata)
    , withdrawals :: !(Map RewardAccount Coin)
    , directDeposits :: !(Map (TxLevel, RewardAccount) Coin)
    , scriptValidity :: !(Maybe TxScriptValidity)
    }
    deriving (Eq, Generic, Ord, Show)

genTxWithoutId :: Gen TxWithoutId
genTxWithoutId =
    TxWithoutId
        <$> liftArbitrary genCoinPositive
        <*> listOf1 (liftArbitrary2 genTxIn (pure Nothing))
        <*> listOf1 (liftArbitrary2 genTxIn (pure Nothing))
        <*> listOf genTxOut
        <*> liftArbitrary genTxOut
        <*> liftArbitrary genNestedTxMetadata
        <*> genMapWith genRewardAccount genCoinPositive
        <*> genMapWith
            (liftArbitrary2 genTxLevel genRewardAccount)
            genCoinPositive
        <*> liftArbitrary genTxScriptValidity

shrinkTxWithoutId :: TxWithoutId -> [TxWithoutId]
shrinkTxWithoutId =
    genericRoundRobinShrink
        <@> liftShrink shrinkCoinPositive
        <:> shrinkList (liftShrink2 shrinkTxIn (liftShrink shrinkTxOut))
        <:> shrinkList (liftShrink2 shrinkTxIn (liftShrink shrinkTxOut))
        <:> shrinkList shrinkTxOut
        <:> liftShrink shrinkTxOut
        <:> liftShrink shrinkTxMetadata
        <:> shrinkMapWith shrinkRewardAccount shrinkCoinPositive
        <:> shrinkMapWith
            (liftShrink2 shrinkTxLevel shrinkRewardAccount)
            shrinkCoinPositive
        <:> liftShrink shrinkTxScriptValidity
        <:> Nil

txWithoutIdToTx :: TxWithoutId -> Tx
txWithoutIdToTx tx@TxWithoutId{..} =
    Tx{txId = mockHash tx, txCBOR = Nothing, ..}

txToTxWithoutId :: Tx -> TxWithoutId
txToTxWithoutId Tx{..} = TxWithoutId{..}

genTxLevel :: Gen TxLevel
genTxLevel = oneof [pure TopLevel, SubTxLevel <$> genTxHash]

shrinkTxLevel :: TxLevel -> [TxLevel]
shrinkTxLevel TopLevel = []
shrinkTxLevel (SubTxLevel subTxId) =
    TopLevel : (SubTxLevel <$> shrinkTxHash subTxId)

genTxScriptValidity :: Gen TxScriptValidity
genTxScriptValidity = genericArbitrary

shrinkTxScriptValidity :: TxScriptValidity -> [TxScriptValidity]
shrinkTxScriptValidity = genericShrink
