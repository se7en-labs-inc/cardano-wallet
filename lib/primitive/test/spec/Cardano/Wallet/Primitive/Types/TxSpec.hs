{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

-- |
-- Copyright: © 2021 IOHK
-- License: Apache-2.0
module Cardano.Wallet.Primitive.Types.TxSpec
    ( spec
    ) where

import Cardano.Ledger.Alonzo.Scripts
    ( AlonzoScript (NativeScript)
    )
import Cardano.Ledger.Api
    ( ConwayEra
    , DijkstraEra
    , referenceInputsTxBodyL
    , referenceScriptTxOutL
    , treasuryDonationTxBodyL
    )
import Cardano.Ledger.Dijkstra.Scripts
    ( pattern RequireGuard
    )
import Cardano.Ledger.Dijkstra.TxBody
    ( DijkstraEraTxBody (..)
    )
import Cardano.Ledger.Shelley.Scripts
    ( pattern RequireAllOf
    , pattern RequireSignature
    )
import Cardano.Ledger.Val
    ( inject
    )
import Cardano.Wallet.Primitive.Types.AssetId
    ( AssetId (..)
    )
import Cardano.Wallet.Primitive.Types.AssetId.Gen
    ( genAssetId
    , shrinkAssetId
    )
import Cardano.Wallet.Primitive.Types.AssetName
    ( AssetName (..)
    )
import Cardano.Wallet.Primitive.Types.Hash
    ( Hash (..)
    )
import Cardano.Wallet.Primitive.Types.TokenPolicyId
    ( TokenPolicyId (..)
    )
import Cardano.Wallet.Primitive.Types.Tx
    ( SealedTx (..)
    , Tx (..)
    , mockSealedTx
    , sealedTxFromBytes
    , sealedTxFromBytes'
    , sealedTxFromLedgerTx
    , txAssetIds
    , txMapAssetIds
    , txMapTxIds
    , txRemoveAssetId
    )
import Cardano.Wallet.Primitive.Types.Tx.Gen
    ( genTx
    , shrinkTx
    )
import Cardano.Wallet.Primitive.Types.Tx.SealedTx
    ( dijkstraFieldsNotDecoded
    )
import Cardano.Wallet.Primitive.Types.Tx.TxIn
    ( TxId
    )
import Cardano.Wallet.Primitive.Types.Tx.TxOut
    ( TxOut (..)
    )
import Cardano.Wallet.Primitive.Types.Tx.TxOut.Gen
    ( genTxOut
    , shrinkTxOut
    )
import Cardano.Wallet.Read
    ( EraValue (..)
    )
import Control.Lens
    ( (%~)
    , (.~)
    , (^.)
    )
import Data.ByteString
    ( ByteString
    , pack
    )
import Data.Either
    ( isLeft
    )
import Data.Function
    ( (&)
    )
import Data.Maybe
    ( listToMaybe
    )
import Test.Cardano.Ledger.Core.Arbitrary
    (
    )
import Test.Hspec
    ( Spec
    , describe
    , it
    )
import Test.Hspec.QuickCheck
    ( prop
    )
import Test.QuickCheck
    ( Arbitrary (..)
    , CoArbitrary (..)
    , Fun (..)
    , Function (..)
    , Gen
    , Property
    , applyFun
    , choose
    , conjoin
    , counterexample
    , forAll
    , listOf1
    , oneof
    , property
    , (===)
    )
import Test.QuickCheck.Instances.ByteString
    (
    )
import Prelude

import qualified Cardano.Ledger.Address as L
import qualified Cardano.Ledger.BaseTypes as L
import qualified Cardano.Ledger.Coin as L
import qualified Cardano.Ledger.Core as L
import qualified Cardano.Ledger.Credential as L
import qualified Cardano.Ledger.TxIn as L
import qualified Cardano.Wallet.Primitive.Types.Tx.TxOut as TxOut
import qualified Cardano.Wallet.Read as Read
import qualified Data.ByteString as BS
import qualified Data.Foldable as F
import qualified Data.Map.Strict as Map
import qualified Data.OMap.Strict as OMap
import qualified Data.Sequence.Strict as StrictSeq
import qualified Data.Set as Set

spec :: Spec
spec = do
    describe "SealedTx" $ do
        prop
            "sealedTxFromBytes - won't accept gibberish"
            prop_sealedTxGibberish
        prop
            "mockSealedTx - passes through mock values"
            prop_mockSealedTx
        prop
            "sealedTxFromBytes' - reads the Dijkstra mempool encoding"
            prop_sealedTxDijkstraMempoolEncoding
        prop
            "sealedTxFromBytes - reads a Dijkstra-only field as Dijkstra"
            prop_sealedTxDijkstraOnlyField
        prop
            "sealedTxFromBytes - reads deposits in a sub-transaction as Dijkstra"
            prop_sealedTxDijkstraSubTxDeposits
        prop
            "sealedTxFromBytes - reads a Conway transaction as Conway"
            prop_sealedTxConwayStaysConway
        prop
            "sealedTxFromBytes - refuses a Dijkstra guard script"
            prop_sealedTxRefusesGuardScript
        prop
            "dijkstraFieldsNotDecoded - names the fields decoding leaves out"
            prop_dijkstraFieldsNotDecoded

    describe "Transformations" $ do
        describe "txMapAssetIds" $ do
            it "prop_txMapAssetIds_identity"
                $ prop_txMapAssetIds_identity
                & property
            it "prop_txMapAssetIds_composition"
                $ prop_txMapAssetIds_composition
                & property

        describe "txMapTxIds" $ do
            it "prop_txMapTxIds_identity"
                $ prop_txMapTxIds_identity
                & property
            it "prop_txMapTxIds_composition"
                $ prop_txMapTxIds_composition
                & property

        describe "txRemoveAssetId" $ do
            it "prop_txRemoveAssetId_txAssetIds"
                $ prop_txRemoveAssetId_txAssetIds
                & property

        describe "txOutMapAssetIds" $ do
            it "prop_txOutMapAssetIds_identity"
                $ prop_txOutMapAssetIds_identity
                & property
            it "prop_txOutMapAssetIds_composition"
                $ prop_txOutMapAssetIds_composition
                & property

        describe "txOutRemoveAssetId" $ do
            it "prop_txOutRemoveAssetId_txOutAssetIds"
                $ prop_txOutRemoveAssetId_txOutAssetIds
                & property

{-------------------------------------------------------------------------------
                         Evaluation of SealedTx fields
-------------------------------------------------------------------------------}

prop_sealedTxGibberish :: Gibberish -> Property
prop_sealedTxGibberish (Gibberish bs) =
    property
        $ isLeft (sealedTxFromBytes bs)

prop_mockSealedTx :: Gibberish -> Property
prop_mockSealedTx (Gibberish bs) =
    serialisedTx (mockSealedTx bs) === bs

-- | The Dijkstra mempool encoding of a transaction is a three-element array.
-- Read with Dijkstra as the latest era, it is a Dijkstra transaction with its
-- bytes unchanged. 'sealedTxFromBytes' reads it as Conway, because the Conway
-- decoder takes the missing @is_valid@ flag as true, and keeps the bytes.
prop_sealedTxDijkstraMempoolEncoding :: Property
prop_sealedTxDijkstraMempoolEncoding =
    forAll genBodyFields $ \fields ->
        let bytes = serialize (mkLedgerTx @DijkstraEra fields)
        in  conjoin
                [ BS.take 1 bytes === BS.singleton 0x83
                , fmap
                    sealedTxEraAndBytes
                    (sealedTxFromBytes' (EraValue Read.Dijkstra) bytes)
                    === Right (EraValue Read.Dijkstra, bytes)
                , fmap sealedTxEraAndBytes (sealedTxFromBytes bytes)
                    === Right (EraValue Read.Conway, bytes)
                ]

-- | A Dijkstra transaction with direct deposits, a field that Conway does not
-- have, is read as Dijkstra by 'sealedTxFromBytes'.
prop_sealedTxDijkstraOnlyField :: Property
prop_sealedTxDijkstraOnlyField =
    forAll genBodyFields $ \fields ->
        forAll genDirectDeposits $ \deposits ->
            let tx :: Read.Tx DijkstraEra
                tx =
                    Read.Tx
                        $ Read.unTx (mkLedgerTx @DijkstraEra fields)
                        & L.bodyTxL . directDepositsTxBodyL .~ deposits
                bytes = serialize tx
            in  case sealedTxFromBytes bytes of
                    Left e -> counterexample (show e) False
                    Right sealed ->
                        sealedTxEraAndBytes sealed
                            === (EraValue Read.Dijkstra, bytes)

-- | Direct deposits may also sit in the body of a sub-transaction. A
-- transaction whose only Dijkstra-only content is such a sub-transaction is
-- read as Dijkstra, with the deposits in place and the bytes unchanged.
prop_sealedTxDijkstraSubTxDeposits :: Property
prop_sealedTxDijkstraSubTxDeposits =
    forAll genBodyFields $ \fields ->
        forAll genBodyFields $ \subFields ->
            forAll genDirectDeposits $ \deposits ->
                let subTx :: L.Tx L.SubTx DijkstraEra
                    subTx =
                        L.mkBasicTx
                            $ L.mkBasicTxBody
                            & L.inputsTxBodyL .~ fieldInputs subFields
                            & directDepositsTxBodyL .~ deposits
                    tx :: Read.Tx DijkstraEra
                    tx =
                        Read.Tx
                            $ Read.unTx (mkLedgerTx @DijkstraEra fields)
                            & L.bodyTxL . subTransactionsTxBodyL
                                .~ OMap.fromFoldable [subTx]
                    bytes = serialize tx
                    subTxDeposits t =
                        [ st ^. L.bodyTxL . directDepositsTxBodyL
                        | st <-
                            F.toList
                                (Read.unTx t ^. L.bodyTxL . subTransactionsTxBodyL)
                        ]
                in  case sealedTxFromBytes bytes of
                        Left e -> counterexample (show e) False
                        Right sealed -> case unsafeReadTx sealed of
                            EraValue (decoded :: Read.Tx era) ->
                                case Read.theEra @era of
                                    Read.Dijkstra ->
                                        conjoin
                                            [ serialisedTx sealed === bytes
                                            , subTxDeposits decoded === [deposits]
                                            ]
                                    other ->
                                        counterexample
                                            ("read in " <> show other)
                                            False

-- | The Dijkstra decoder also accepts a Conway transaction, but
-- 'sealedTxFromBytes' reads it as Conway. Only 'sealedTxFromBytes'' with
-- Dijkstra as the latest era reads it as Dijkstra.
prop_sealedTxConwayStaysConway :: Property
prop_sealedTxConwayStaysConway =
    forAll genBodyFields $ \fields ->
        let bytes = serialize (mkLedgerTx @ConwayEra fields)
        in  conjoin
                [ BS.take 1 bytes === BS.singleton 0x84
                , fmap sealedTxEra (sealedTxFromBytes bytes)
                    === Right (EraValue Read.Conway)
                , fmap
                    sealedTxEra
                    (sealedTxFromBytes' (EraValue Read.Dijkstra) bytes)
                    === Right (EraValue Read.Dijkstra)
                ]

-- | A Dijkstra native script with a guard has no wallet representation, so
-- 'sealedTxFromBytes' refuses a transaction that carries one: in its witness
-- scripts, nested in another script, in a sub-transaction or as the
-- reference script of an output. Bytes with a Dijkstra-only field are read
-- as Dijkstra when the same position holds a signature script instead.
prop_sealedTxRefusesGuardScript :: Property
prop_sealedTxRefusesGuardScript =
    forAll genBodyFields $ \fields ->
        forAll genDirectDeposits $ \deposits ->
            forAll arbitrary $ \(guard :: L.Credential L.Guard) ->
                forAll arbitrary $ \(signer :: L.KeyHash L.Witness) ->
                    let base =
                            Read.unTx (mkLedgerTx @DijkstraEra fields)
                                & L.bodyTxL . directDepositsTxBodyL .~ deposits
                        guardScript = NativeScript (RequireGuard guard)
                        signatureScript = NativeScript (RequireSignature signer)
                        nested =
                            NativeScript
                                ( RequireAllOf
                                    (StrictSeq.fromList [RequireGuard guard])
                                )
                        placements script =
                            [ ("witness script", withScript script base)
                            ,
                                ( "witness script, no Dijkstra-only field"
                                , withScript script
                                    $ Read.unTx (mkLedgerTx @DijkstraEra fields)
                                )
                            , ("sub-transaction", withSubTxScript script base)
                            , ("reference script", withReferenceScript script base)
                            ]
                        readsAs (tx :: L.Tx L.TopTx DijkstraEra) =
                            sealedTxFromBytes (serialize (Read.Tx tx :: Read.Tx DijkstraEra))
                    in  conjoin
                            $ [ counterexample (name <> " with a guard")
                                    $ isLeft (readsAs tx)
                              | (name, tx) <-
                                    ("nested guard", withScript nested base)
                                        : placements guardScript
                              ]
                                <> [ counterexample (name <> " with a signature")
                                        $ fmap sealedTxEra (readsAs tx)
                                            === Right (EraValue Read.Dijkstra)
                                   | (name, tx) <-
                                        filter
                                            ((/= "witness script, no Dijkstra-only field") . fst)
                                            (placements signatureScript)
                                   ]
  where
    withScript script tx =
        tx
            & L.witsTxL . L.scriptTxWitsL
                .~ Map.singleton (L.hashScript script) script
    withSubTxScript script tx =
        let subTx :: L.Tx L.SubTx DijkstraEra
            subTx = withScript script (L.mkBasicTx L.mkBasicTxBody)
        in  tx & L.bodyTxL . subTransactionsTxBodyL .~ OMap.fromFoldable [subTx]
    withReferenceScript script tx =
        tx
            & L.bodyTxL . L.outputsTxBodyL
                %~ fmap (referenceScriptTxOutL .~ L.SJust script)

-- | A Dijkstra transaction with inputs, outputs and a fee alone carries no
-- field that decoding leaves out. Each field added to it is named.
prop_dijkstraFieldsNotDecoded :: Property
prop_dijkstraFieldsNotDecoded =
    forAll genBodyFields $ \fields ->
        forAll genDirectDeposits $ \deposits ->
            forAll arbitrary $ \(reference :: L.TxIn) ->
                let plain = Read.unTx (mkLedgerTx @DijkstraEra fields)
                    withDeposits =
                        plain
                            & L.bodyTxL . directDepositsTxBodyL .~ deposits
                    subTx :: L.Tx L.SubTx DijkstraEra
                    subTx = L.mkBasicTx L.mkBasicTxBody
                    withSubTx =
                        plain
                            & L.bodyTxL . subTransactionsTxBodyL
                                .~ OMap.fromFoldable [subTx]
                    withDonation =
                        plain
                            & L.bodyTxL . treasuryDonationTxBodyL .~ L.Coin 1
                    withReference =
                        withDeposits
                            & L.bodyTxL . referenceInputsTxBodyL
                                .~ Set.singleton reference
                    named (tx :: L.Tx L.TopTx DijkstraEra) =
                        dijkstraFieldsNotDecoded (Read.Tx tx)
                in  conjoin
                        [ named plain === []
                        , named withDeposits === ["direct deposits"]
                        , named withSubTx === ["sub-transactions"]
                        , named withDonation === ["a treasury donation"]
                        , named withReference
                            === ["reference inputs", "direct deposits"]
                        ]

sealedTxEraAndBytes :: SealedTx -> (EraValue Read.Era, ByteString)
sealedTxEraAndBytes sealed = (sealedTxEra sealed, serialisedTx sealed)

sealedTxEra :: SealedTx -> EraValue Read.Era
sealedTxEra sealed = case unsafeReadTx sealed of
    EraValue (_ :: Read.Tx era) -> EraValue (Read.theEra @era)

serialize :: Read.IsEra era => Read.Tx era -> ByteString
serialize = serialisedTx . sealedTxFromLedgerTx

-- | Inputs, outputs and fee of a transaction body.
data BodyFields = BodyFields
    { fieldInputs :: Set.Set L.TxIn
    , fieldOutputs :: [(L.Addr, L.Coin)]
    , fieldFee :: L.Coin
    }
    deriving (Show)

genBodyFields :: Gen BodyFields
genBodyFields =
    BodyFields
        <$> (Set.fromList <$> listOf1 arbitrary)
        <*> listOf1 ((,) <$> genAddr <*> genCoin)
        <*> genCoin
  where
    genAddr =
        L.Addr L.Testnet
            <$> (L.KeyHashObj <$> arbitrary)
            <*> oneof
                [ pure L.StakeRefNull
                , L.StakeRefBase . L.KeyHashObj <$> arbitrary
                ]

genCoin :: Gen L.Coin
genCoin = L.Coin <$> choose (1, 45000000000000000)

genDirectDeposits :: Gen L.DirectDeposits
genDirectDeposits =
    L.DirectDeposits . Map.fromList
        <$> listOf1 ((,) <$> genAccountAddress <*> genCoin)
  where
    genAccountAddress =
        L.AccountAddress L.Testnet . L.AccountId . L.KeyHashObj <$> arbitrary

mkLedgerTx
    :: forall era
     . (L.EraTx era, Read.TxT era ~ L.Tx L.TopTx era)
    => BodyFields
    -> Read.Tx era
mkLedgerTx (BodyFields ins outs txFee) =
    Read.Tx
        $ L.mkBasicTx
        $ L.mkBasicTxBody
        & L.inputsTxBodyL .~ ins
        & L.outputsTxBodyL
            .~ StrictSeq.fromList [L.mkBasicTxOut a (inject c) | (a, c) <- outs]
        & L.feeTxBodyL .~ txFee

newtype Gibberish = Gibberish ByteString deriving (Show, Read, Eq)

instance Arbitrary Gibberish where
    arbitrary = Gibberish . pack <$> arbitrary

--------------------------------------------------------------------------------
-- Transformations
--------------------------------------------------------------------------------

prop_txMapAssetIds_identity :: Tx -> Property
prop_txMapAssetIds_identity m =
    txMapAssetIds id m === m

prop_txMapAssetIds_composition
    :: Tx -> Fun AssetId AssetId -> Fun AssetId AssetId -> Property
prop_txMapAssetIds_composition m (applyFun -> f) (applyFun -> g) =
    txMapAssetIds f (txMapAssetIds g m)
        === txMapAssetIds (f . g) m

prop_txMapTxIds_identity :: Tx -> Property
prop_txMapTxIds_identity m =
    txMapTxIds id m === m

prop_txMapTxIds_composition
    :: Tx
    -> Fun TxId TxId
    -> Fun TxId TxId
    -> Property
prop_txMapTxIds_composition m (applyFun -> f) (applyFun -> g) =
    txMapTxIds f (txMapTxIds g m)
        === txMapTxIds (f . g) m

prop_txRemoveAssetId_txAssetIds :: Tx -> Property
prop_txRemoveAssetId_txAssetIds tx =
    case assetIdM of
        Nothing ->
            assetIds === mempty
        Just assetId ->
            Set.notMember
                assetId
                (txAssetIds (tx `txRemoveAssetId` assetId))
                === True
  where
    assetIdM = listToMaybe $ F.toList assetIds
    assetIds = txAssetIds tx

prop_txOutMapAssetIds_identity :: TxOut -> Property
prop_txOutMapAssetIds_identity m =
    TxOut.mapAssetIds id m === m

prop_txOutMapAssetIds_composition
    :: TxOut -> Fun AssetId AssetId -> Fun AssetId AssetId -> Property
prop_txOutMapAssetIds_composition m (applyFun -> f) (applyFun -> g) =
    TxOut.mapAssetIds f (TxOut.mapAssetIds g m)
        === TxOut.mapAssetIds (f . g) m

prop_txOutRemoveAssetId_txOutAssetIds :: TxOut -> Property
prop_txOutRemoveAssetId_txOutAssetIds txOut =
    case assetIdM of
        Nothing ->
            assetIds === mempty
        Just assetId ->
            Set.notMember
                assetId
                (TxOut.assetIds (txOut `TxOut.removeAssetId` assetId))
                === True
  where
    assetIdM = listToMaybe $ F.toList assetIds
    assetIds = TxOut.assetIds txOut

--------------------------------------------------------------------------------
-- Arbitrary instances
--------------------------------------------------------------------------------

instance Arbitrary AssetId where
    arbitrary = genAssetId
    shrink = shrinkAssetId

deriving anyclass instance CoArbitrary AssetId
deriving anyclass instance Function AssetId

deriving newtype instance Arbitrary TxId
deriving anyclass instance CoArbitrary (Hash "TokenPolicy")
deriving anyclass instance Function (Hash "TokenPolicy")

deriving anyclass instance CoArbitrary TxId
deriving anyclass instance Function TxId

instance Arbitrary Tx where
    arbitrary = genTx
    shrink = shrinkTx

instance Arbitrary TxOut where
    arbitrary = genTxOut
    shrink = shrinkTxOut

deriving anyclass instance CoArbitrary AssetName
deriving anyclass instance Function AssetName

deriving anyclass instance CoArbitrary TokenPolicyId
deriving anyclass instance Function TokenPolicyId
