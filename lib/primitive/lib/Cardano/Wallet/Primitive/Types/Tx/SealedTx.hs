{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- |
-- Copyright: © 2018-2020 IOHK
-- License: Apache-2.0
--
-- This module provides the `SealedTx` data type.
module Cardano.Wallet.Primitive.Types.Tx.SealedTx
    ( -- * Types
      SealedTx (serialisedTx, unsafeReadTx)
    , sealedTxFromBytes
    , sealedTxFromBytes'
    , sealedTxFromLedgerTx
    , unsafeSealedTxFromBytes
    , SerialisedTx (..)
    , sealedTxWitnessCount
    , dijkstraFieldsNotDecoded
    , persistSealedTx
    , unPersistSealedTx

      -- * Unit testing helpers
    , mockSealedTx
    , withinEra
    )
where

import Cardano.Ledger.Allegra.Scripts
    ( pattern RequireTimeExpire
    , pattern RequireTimeStart
    )
import Cardano.Ledger.Alonzo.Scripts
    ( AlonzoScript (..)
    )
import Cardano.Ledger.Api
    ( DirectDeposits (..)
    , VotingProcedures (..)
    , addrTxWitsL
    , bodyTxL
    , bootAddrTxWitsL
    , collateralReturnTxBodyL
    , currentTreasuryValueTxBodyL
    , networkIdTxBodyL
    , outputsTxBodyL
    , proposalProceduresTxBodyL
    , referenceInputsTxBodyL
    , referenceScriptTxOutL
    , scriptIntegrityHashTxBodyL
    , scriptTxWitsL
    , totalCollateralTxBodyL
    , treasuryDonationTxBodyL
    , votingProceduresTxBodyL
    , witsTxL
    )
import Cardano.Ledger.Binary
    ( DecoderError (DecoderErrorCustom)
    )
import Cardano.Ledger.Dijkstra.Scripts
    ( AccountBalanceIntervals (..)
    )
import Cardano.Ledger.Dijkstra.TxBody
    ( accountBalanceIntervalsTxBodyL
    , directDepositsTxBodyL
    , guardsTxBodyL
    , requiredTopLevelGuardsTxBodyL
    , startingAccountBalanceIntervalsTxBodyL
    , subTransactionsTxBodyL
    )
import Cardano.Ledger.Shelley.Scripts
    ( pattern RequireAllOf
    , pattern RequireAnyOf
    , pattern RequireMOf
    , pattern RequireSignature
    )
import Cardano.Read.Ledger.Tx.CBOR
    ( deserializeTx
    , serializeTx
    )
import Cardano.Wallet.Read
    ( EraValue (..)
    )
import Cardano.Wallet.Read.Eras
    ( Allegra
    , Alonzo
    , Babbage
    , Conway
    , Dijkstra
    , Era (..)
    , IsEra
    , Mary
    , Shelley
    , theEra
    )
import Cardano.Wallet.Util
    ( HasCallStack
    , internalError
    )
import Control.DeepSeq
    ( NFData (..)
    , deepseq
    )
import Control.Lens
    ( (^.)
    )
import Data.Bifunctor
    ( first
    )
import Data.ByteArray
    ( ByteArray
    , ByteArrayAccess
    )
import Data.ByteString
    ( ByteString
    )
import Data.Either
    ( partitionEithers
    )
import Data.Function
    ( on
    )
import Data.Text
    ( Text
    )
import Fmt
    ( Buildable (..)
    , hexF
    , (+||)
    , (||+)
    )
import GHC.Generics
    ( Generic
    )
import Prelude

import qualified Cardano.Ledger.Api as Ledger
import qualified Cardano.Wallet.Read as Read
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import qualified Data.Foldable as F
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T

-- | 'SealedTx' is a transaction for any hard fork era,
-- possibly incomplete, possibly unsigned, with dual
-- representations to make it convenient to use.
--
-- Serialisation/deserialisation is usually done at the
-- application boundaries (e.g. in the API server), and
-- then the wallet core can use it either as a
-- 'ByteString', or as a 'Read.Tx'.
--
-- Construct it with either 'sealedTxFromLedgerTx' or 'sealedTxFromBytes'.
data SealedTx = SealedTx
    { valid :: Bool
    -- ^ Internal flag - indicates that the
    -- 'serialisedTx' bytes encode a valid Cardano
    -- transaction. If the "proper" constructors are
    -- used, this will always be True, but it will be
    -- False if 'mockSealedTx' is used to construct a
    -- 'SealedTx' for unit tests.
    , unsafeReadTx :: EraValue Read.Tx
    -- ^ Decoded transaction.
    -- Potentially in the wrong era.
    , serialisedTx :: ByteString
    -- ^ CBOR-serialised bytes of the transaction.
    }
    deriving stock (Generic)

instance Show SealedTx where
    showsPrec d (SealedTx v tx' bs) =
        showParen (d > 10)
            $ showString "SealedTx "
                . ( if v
                        then showsPrec 11 tx'
                        else showString "undefined"
                  )
                . showChar ' '
                . showsPrec 11 bs
                . showChar ' '
                . showsPrec 11 v

instance Buildable SealedTx where
    build (SealedTx v tx' bs)
        | v = build (show tx')
        | otherwise = hexF bs

instance Eq SealedTx where
    SealedTx v1 _ bs1 == SealedTx v2 _ bs2
        | v1 == v2 = bs1 == bs2
        | otherwise = False

instance NFData SealedTx where
    rnf (SealedTx v _ bs) =
        v `deepseq` bs `deepseq` ()

-- | Total number of key witnesses (VKey + bootstrap) in
-- a 'SealedTx'. Ledger-native: does not round-trip
-- through cardano-api.
--
-- Byron txs are counted as 0 — the wallet does not construct
-- Byron txs through 'SealedTx'.
sealedTxWitnessCount :: SealedTx -> Int
sealedTxWitnessCount stx = case unsafeReadTx stx of
    EraValue (Read.Tx tx :: Read.Tx era) -> case theEra @era of
        Byron -> 0
        Shelley -> countLedgerTxWits tx
        Allegra -> countLedgerTxWits tx
        Mary -> countLedgerTxWits tx
        Alonzo -> countLedgerTxWits tx
        Babbage -> countLedgerTxWits tx
        Conway -> countLedgerTxWits tx
        Dijkstra -> countLedgerTxWits tx
  where
    countLedgerTxWits tx =
        Set.size (tx ^. witsTxL . addrTxWitsL)
            + Set.size (tx ^. witsTxL . bootAddrTxWitsL)

-- | Try to deserialize bytes into 'EraValue Read.Tx',
-- trying the newest ledger era first, then older eras.
readTxFromBytes
    :: EraValue Read.Era
    -> ByteString
    -> Either DecoderError (EraValue Read.Tx)
readTxFromBytes maxEra bs =
    asum
        $ map snd
        $ filter
            (withinEra maxEra . fst)
            [ tryEra @Dijkstra
                (EraValue Dijkstra)
            , tryEra @Conway
                (EraValue Conway)
            , tryEra @Babbage
                (EraValue Babbage)
            , tryEra @Alonzo
                (EraValue Alonzo)
            , tryEra @Mary
                (EraValue Mary)
            , tryEra @Allegra
                (EraValue Allegra)
            , tryEra @Shelley
                (EraValue Shelley)
            ]
  where
    lbs = BL.fromStrict bs

    tryEra
        :: forall era
         . IsEra era
        => EraValue Read.Era
        -> ( EraValue Read.Era
           , Either DecoderError (EraValue Read.Tx)
           )
    tryEra eraTag =
        ( eraTag
        , EraValue
            <$> (deserializeTx lbs :: Either DecoderError (Read.Tx era))
        )

    asum :: [Either e a] -> Either e a
    asum xs = case partitionEithers xs of
        (_, (a : _)) -> Right a
        ((e : _), []) -> Left e
        ([], []) ->
            internalError "readTxFromBytes: impossible"

-- | @a `withinEra` b@ is 'True' iff @b@ is the same
-- era as @a@, or an earlier one.
withinEra :: EraValue Read.Era -> EraValue Read.Era -> Bool
withinEra = (>=) `on` numberEra
  where
    numberEra :: EraValue Read.Era -> Int
    numberEra (EraValue e) = case e of
        Byron -> 1
        Shelley -> 2
        Allegra -> 3
        Mary -> 4
        Alonzo -> 5
        Babbage -> 6
        Conway -> 7
        Dijkstra -> 8

-- | Construct a 'SealedTx' from a ledger-native
-- 'Read.Tx'. Serialises to CBOR via ledger-read;
-- bypasses cardano-api entirely.
sealedTxFromLedgerTx
    :: forall era
     . Read.IsEra era
    => Read.Tx era -> SealedTx
sealedTxFromLedgerTx tx =
    SealedTx True (EraValue tx) (BL.toStrict (serializeTx tx))

-- | Deserialise a transaction to construct a
-- 'SealedTx'.
--
-- The bytes are read in the latest era up to Conway that accepts them, and
-- otherwise as a Dijkstra transaction. A Dijkstra transaction that carries a
-- field Conway does not have, such as direct deposits or sub-transactions, is
-- therefore read as Dijkstra.
--
-- The Conway decoder reads a missing @is_valid@ flag as true, so it accepts
-- the three-element Dijkstra mempool encoding of a transaction without such a
-- field, and the Dijkstra decoder accepts a Conway transaction whose flag is
-- true. Such bytes are read as Conway here, exactly as before the Dijkstra
-- era was read at all, so a transaction stored earlier reads back in the era
-- it was stored in. The value read is a container for the bytes: every caller
-- that depends on the era re-reads the bytes with 'sealedTxFromBytes'' in the
-- era it needs.
--
-- A Dijkstra transaction with a native script the wallet cannot represent,
-- such as one with a guard, is refused, because every reader of a
-- transaction's scripts converts them to wallet scripts.
--
-- When no era accepts the bytes, the error is the one for the latest era up
-- to Conway.
sealedTxFromBytes
    :: ByteString -> Either DecoderError SealedTx
sealedTxFromBytes bs = case sealedTxFromBytes' (EraValue Conway) bs of
    Right tx -> Right tx
    Left e -> case deserializeTx (BL.fromStrict bs) of
        Left _ -> Left e
        Right (tx :: Read.Tx Dijkstra)
            | dijkstraScriptsRepresentable tx ->
                Right $ SealedTx True (EraValue tx) bs
            | otherwise ->
                Left
                    $ DecoderErrorCustom
                        "Dijkstra transaction"
                        "a native script has a shape the wallet cannot represent"

-- | Whether every native script that a Dijkstra transaction carries, in its
-- witnesses, as a reference script of an output, or in a sub-transaction, has
-- a shape the wallet represents: every shape but a guard.
dijkstraScriptsRepresentable :: Read.Tx Dijkstra -> Bool
dijkstraScriptsRepresentable (Read.Tx tx) =
    all representable
        $ scriptsOf tx
            <> refScripts (tx ^. bodyTxL . collateralReturnTxBodyL)
            <> concatMap scriptsOf (tx ^. bodyTxL . subTransactionsTxBodyL)
  where
    scriptsOf
        :: Ledger.Tx l Ledger.DijkstraEra -> [Ledger.Script Ledger.DijkstraEra]
    scriptsOf t =
        Map.elems (t ^. witsTxL . scriptTxWitsL)
            <> refScripts (t ^. bodyTxL . outputsTxBodyL)
    refScripts
        :: Foldable f
        => f (Ledger.TxOut Ledger.DijkstraEra)
        -> [Ledger.Script Ledger.DijkstraEra]
    refScripts = concatMap (F.toList . (^. referenceScriptTxOutL)) . F.toList
    representable = \case
        NativeScript script -> nativeRepresentable script
        PlutusScript _ -> True
    nativeRepresentable = \case
        RequireSignature _ -> True
        RequireAllOf scripts -> all nativeRepresentable scripts
        RequireAnyOf scripts -> all nativeRepresentable scripts
        RequireMOf _ scripts -> all nativeRepresentable scripts
        RequireTimeExpire _ -> True
        RequireTimeStart _ -> True
        _ -> False

-- | The names of the body fields that a Dijkstra transaction carries and that
-- the wallet leaves out when it decodes a transaction for a client.
--
-- The wallet reports the inputs, the collateral inputs, the outputs, the
-- certificates, the withdrawals, the fee, the validity interval, the mint and
-- the metadata. Every other field of a Dijkstra body is listed here.
dijkstraFieldsNotDecoded :: Read.Tx Dijkstra -> [Text]
dijkstraFieldsNotDecoded (Read.Tx tx) =
    [ name
    | (name, True) <-
        [ ("reference inputs", present (body ^. referenceInputsTxBodyL))
        , ("a collateral return", present (body ^. collateralReturnTxBodyL))
        , ("a total collateral", present (body ^. totalCollateralTxBodyL))
        ,
            ( "a script integrity hash"
            , present (body ^. scriptIntegrityHashTxBodyL)
            )
        , ("a network id", present (body ^. networkIdTxBodyL))
        ,
            ( "votes on governance actions"
            , present (unVotingProcedures (body ^. votingProceduresTxBodyL))
            )
        , ("governance proposals", present (body ^. proposalProceduresTxBodyL))
        ,
            ( "a current treasury value"
            , present (body ^. currentTreasuryValueTxBodyL)
            )
        , ("a treasury donation", body ^. treasuryDonationTxBodyL /= mempty)
        , ("guards", present (body ^. guardsTxBodyL))
        , ("sub-transactions", present (body ^. subTransactionsTxBodyL))
        ,
            ( "required top-level guards"
            , present (body ^. requiredTopLevelGuardsTxBodyL)
            )
        ,
            ( "direct deposits"
            , present (unDirectDeposits (body ^. directDepositsTxBodyL))
            )
        ,
            ( "account balance intervals"
            , present
                ( unAccountBalanceIntervals
                    (body ^. accountBalanceIntervalsTxBodyL)
                )
            )
        ,
            ( "starting account balance intervals"
            , present
                ( unAccountBalanceIntervals
                    (body ^. startingAccountBalanceIntervalsTxBodyL)
                )
            )
        ]
    ]
  where
    body = tx ^. bodyTxL
    present :: Foldable f => f a -> Bool
    present = not . F.null

-- | Deserialise a transaction to construct a
-- 'SealedTx'.
sealedTxFromBytes'
    :: EraValue Read.Era
    -- ^ Most recent era
    -> ByteString
    -- ^ Serialised transaction
    -> Either DecoderError SealedTx
sealedTxFromBytes' maxEra bs =
    SealedTx True
        <$> readTxFromBytes maxEra bs
        <*> pure bs

-- | Serialise a 'SealedTx' for storage in a database
-- field. The difference between 'persistSealedTx' and
-- 'serialisedTx' is that this function has a special
-- check for values created by 'mockSealedTx'.
persistSealedTx :: SealedTx -> ByteString
persistSealedTx tx = header <> serialisedTx tx
  where
    header =
        if valid tx then mempty else mockSealedTxMagic

-- | Deserialise a 'SealedTx' which has been stored in
-- a database field. This function includes a special
-- check for 'mockSealedTx' values.
unPersistSealedTx
    :: ByteString -> Either Text SealedTx
unPersistSealedTx bs = case unPersistMock bs of
    Nothing ->
        first (T.pack . show)
            $ sealedTxFromBytes bs
    Just bs' -> Right $ mockSealedTx bs'

-- | A header for use by 'persistSealedTx' and
-- 'unPersistSealedTx'. A valid serialised Cardano
-- transaction could not have this header, because they
-- always start with a CBOR map.
mockSealedTxMagic :: ByteString
mockSealedTxMagic = "MOCK"

unPersistMock :: ByteString -> Maybe ByteString
unPersistMock bs
    | header == mockSealedTxMagic = Just body
    | otherwise = Nothing
  where
    (header, body) =
        B8.splitAt (B8.length mockSealedTxMagic) bs

-- | A serialised transaction that may be only partially
-- signed, or even invalid.
newtype SerialisedTx = SerialisedTx
    {payload :: ByteString}
    deriving stock (Show, Eq, Generic, Ord)
    deriving newtype
        ( Semigroup
        , Monoid
        , ByteArray
        , ByteArrayAccess
        , NFData
        )

{----------------------------------------------------
    Internal functions for unit testing
----------------------------------------------------}

-- | Only use this for tests.
unsafeSealedTxFromBytes
    :: HasCallStack => ByteString -> SealedTx
unsafeSealedTxFromBytes =
    either (internalError . errMsg) id
        . sealedTxFromBytes
  where
    errMsg reason =
        "unsafeSealedTxFromBytes: "
            +|| reason
            ||+ ""

-- | Construct a 'SealedTx' from a string which need
-- not be a well-formed serialised Cardano transaction.
--
-- Be careful using the 'SealedTx', because any attempt
-- to evaluate its 'unsafeReadTx' field will crash.
mockSealedTx
    :: HasCallStack => ByteString -> SealedTx
mockSealedTx =
    SealedTx
        False
        ( internalError
            "mockSealedTx: \
            \attempted to decode gibberish"
        )
