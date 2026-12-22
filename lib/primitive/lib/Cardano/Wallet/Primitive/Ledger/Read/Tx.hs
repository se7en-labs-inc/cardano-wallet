{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Copyright: © 2020 IOHK
-- License: Apache-2.0
module Cardano.Wallet.Primitive.Ledger.Read.Tx
    ( primitiveTx
    , getDirectDeposits
    , SubTx
    , getSubTransactions
    , primitiveSubTx
    , getSubTxCertificates
    )
where

import Cardano.Ledger.Address
    ( DirectDeposits (..)
    , unWithdrawals
    )
import Cardano.Ledger.Dijkstra.TxBody
    ( DijkstraEraTxBody (..)
    )
import Cardano.Read.Ledger.Tx.Certificates
    ( Certificates (..)
    )
import Cardano.Read.Ledger.Tx.CollateralInputs
    ( getEraCollateralInputs
    )
import Cardano.Read.Ledger.Tx.CollateralOutputs
    ( getEraCollateralOutputs
    )
import Cardano.Read.Ledger.Tx.Fee
    ( getEraFee
    )
import Cardano.Read.Ledger.Tx.Hash
    ( fromShelleyTxId
    , getEraTxHash
    )
import Cardano.Read.Ledger.Tx.Inputs
    ( Inputs (..)
    , getEraInputs
    )
import Cardano.Read.Ledger.Tx.Metadata
    ( Metadata (..)
    , getEraMetadata
    )
import Cardano.Read.Ledger.Tx.Outputs
    ( Outputs (..)
    , getEraOutputs
    )
import Cardano.Read.Ledger.Tx.ScriptValidity
    ( getEraScriptValidity
    )
import Cardano.Read.Ledger.Tx.Withdrawals
    ( Withdrawals (..)
    , getEraWithdrawals
    )
import Cardano.Wallet.Primitive.Ledger.Read.Tx.Features.CollateralInputs
    ( getCollateralInputs
    )
import Cardano.Wallet.Primitive.Ledger.Read.Tx.Features.CollateralOutputs
    ( getCollateralOutputs
    )
import Cardano.Wallet.Primitive.Ledger.Read.Tx.Features.Fee
    ( getFee
    )
import Cardano.Wallet.Primitive.Ledger.Read.Tx.Features.Inputs
    ( getInputs
    )
import Cardano.Wallet.Primitive.Ledger.Read.Tx.Features.Metadata
    ( getMetadata
    )
import Cardano.Wallet.Primitive.Ledger.Read.Tx.Features.Outputs
    ( getOutputs
    )
import Cardano.Wallet.Primitive.Ledger.Read.Tx.Features.ScriptValidity
    ( getScriptValidity
    )
import Cardano.Wallet.Primitive.Ledger.Read.Tx.Features.Withdrawals
    ( fromLedgerWithdrawals
    , getWithdrawals
    )
import Cardano.Wallet.Primitive.Types.RewardAccount
    ( RewardAccount
    )
import Cardano.Wallet.Read
    ( Dijkstra
    , Era (..)
    , EraValue (..)
    , IsEra (..)
    , Tx (..)
    )
import Cardano.Wallet.Read.Tx.CBOR
    ( renderTxToCBOR
    )
import Control.Lens
    ( (^.)
    )
import Data.Foldable
    ( fold
    , toList
    )
import Data.Map.Strict
    ( Map
    )
import Prelude

import qualified Cardano.Ledger.Core as Ledger
import qualified Cardano.Wallet.Primitive.Types.Coin as W
import qualified Cardano.Wallet.Primitive.Types.Hash as W
import qualified Cardano.Wallet.Primitive.Types.Tx as W
import qualified Data.Map.Strict as Map

primitiveTx
    :: IsEra era
    => Tx era
    -> W.Tx
primitiveTx = do
    txId <- W.Hash . getEraTxHash
    txCBOR <- Just . renderTxToCBOR . EraValue
    fee <- getFee . getEraFee
    resolvedInputs <- fmap (,Nothing) . getInputs . getEraInputs
    resolvedCollateralInputs <-
        fmap (,Nothing)
            . getCollateralInputs
            . getEraCollateralInputs
    outputs <- getOutputs . getEraOutputs
    collateralOutput <- getCollateralOutputs . getEraCollateralOutputs
    withdrawals <- fold . getWithdrawals . getEraWithdrawals
    directDeposits <- getDirectDeposits
    metadata <- getMetadata . getEraMetadata
    scriptValidity <- getScriptValidity . getEraScriptValidity
    pure $ W.Tx{..}

-- | The direct deposits that a top-level transaction declares, in its own
-- body and in the bodies of all of its sub-transactions.
--
-- Only a Dijkstra transaction makes direct deposits. As with withdrawals,
-- the result is what the bodies declare whether or not the transaction is
-- phase-2 valid; the ledger applies none of them when it is not.
getDirectDeposits
    :: forall era
     . IsEra era
    => Tx era
    -> Map (W.TxLevel, RewardAccount) W.Coin
getDirectDeposits = case theEra @era of
    Byron -> none
    Shelley -> none
    Allegra -> none
    Mary -> none
    Alonzo -> none
    Babbage -> none
    Conway -> none
    Dijkstra -> \(Tx ledgerTx) ->
        let body = ledgerTx ^. Ledger.bodyTxL
        in  bodyDirectDeposits W.TopLevel body
                <> foldMap
                    getSubTxDirectDeposits
                    (body ^. subTransactionsTxBodyL)
  where
    none = const Map.empty

-- | The direct deposits that a sub-transaction declares in its own body.
getSubTxDirectDeposits
    :: SubTx -> Map (W.TxLevel, RewardAccount) W.Coin
getSubTxDirectDeposits tx =
    bodyDirectDeposits (W.SubTxLevel $ subTxId tx) (tx ^. Ledger.bodyTxL)

bodyDirectDeposits
    :: W.TxLevel
    -> Ledger.TxBody l Dijkstra
    -> Map (W.TxLevel, RewardAccount) W.Coin
bodyDirectDeposits level body =
    Map.mapKeysMonotonic (level,)
        $ fromLedgerWithdrawals
        $ unDirectDeposits
        $ body ^. directDepositsTxBodyL

subTxId :: SubTx -> W.Hash "Tx"
subTxId = W.Hash . fromShelleyTxId . Ledger.txIdTx

-- | A sub-transaction of a Dijkstra top-level transaction.
type SubTx = Ledger.Tx Ledger.SubTx Dijkstra

-- | The sub-transactions of a top-level transaction that the ledger applies,
-- in the order in which it applies them.
--
-- Only a Dijkstra transaction carries sub-transactions. The ledger applies
-- them one after the other, before the top-level transaction, and only when
-- the top-level transaction is phase-2 valid. When it is not, the ledger
-- takes the collateral of the top-level transaction and applies none of its
-- sub-transactions, so none are returned.
getSubTransactions
    :: forall era
     . IsEra era
    => Tx era
    -> [SubTx]
getSubTransactions = case theEra @era of
    Byron -> none
    Shelley -> none
    Allegra -> none
    Mary -> none
    Alonzo -> none
    Babbage -> none
    Conway -> none
    Dijkstra -> \tx@(Tx ledgerTx) ->
        case getScriptValidity (getEraScriptValidity tx) of
            Just W.TxScriptInvalid -> []
            _ -> toList $ ledgerTx ^. Ledger.bodyTxL . subTransactionsTxBodyL
  where
    none = const []

-- | Compute a wallet primitive 'W.Tx' from a sub-transaction.
--
-- A sub-transaction has no fee, no collateral and no validity flag of its
-- own: the top-level transaction pays the fee for itself and for all of its
-- sub-transactions, and its validity flag decides whether they apply (see
-- 'getSubTransactions'). The result therefore has a fee of zero, no
-- collateral, and is valid. It has no CBOR either, because a 'W.TxCBOR'
-- holds a top-level transaction, which a sub-transaction does not decode as.
primitiveSubTx :: SubTx -> W.Tx
primitiveSubTx tx = W.Tx{..}
  where
    body = tx ^. Ledger.bodyTxL
    txId = subTxId tx
    txCBOR = Nothing
    fee = Just (W.Coin 0)
    resolvedInputs =
        (,Nothing)
            <$> getInputs (Inputs @Dijkstra $ body ^. Ledger.inputsTxBodyL)
    resolvedCollateralInputs = []
    outputs = getOutputs (Outputs @Dijkstra $ body ^. Ledger.outputsTxBodyL)
    collateralOutput = Nothing
    withdrawals =
        fold
            $ getWithdrawals
            $ Withdrawals @Dijkstra
            $ unWithdrawals
            $ body ^. Ledger.withdrawalsTxBodyL
    directDeposits = getSubTxDirectDeposits tx
    metadata = getMetadata (Metadata @Dijkstra $ tx ^. Ledger.auxDataTxL)
    scriptValidity = Just W.TxScriptValid

-- | The certificates of a sub-transaction.
getSubTxCertificates :: SubTx -> Certificates Dijkstra
getSubTxCertificates tx =
    Certificates $ tx ^. Ledger.bodyTxL . Ledger.certsTxBodyL
