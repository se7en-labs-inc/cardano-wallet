{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Copyright: © 2026 Cardano Foundation
-- License: Apache-2.0
--
-- Transactions taken from blocks of the Musashi testnet, a Dijkstra-era
-- network, checked against the ledger's codecs and the wallet's decoders.
--
-- Each @.tx.cbor@ file holds a transaction as a block stores it, the
-- four-element array @[body, witnesses, auxiliary data, is_valid]@ with the
-- flag last. Each @.submitted.json@ file is the text envelope that
-- @cardano-cli@ submitted: a Dijkstra transaction in the three-element
-- mempool form, or, for M2, a Conway transaction in Conway's four-element
-- form @[body, witnesses, is_valid, auxiliary data]@. M5 was built and
-- submitted by the wallet, so only its block form is kept.
module Cardano.Wallet.Shelley.MusashiVectorsSpec
    ( spec

      -- * Vectors
    , Vector (..)
    , dijkstraSubmitted
    , m2
    , m5
    , blockTx
    , mempoolForm
    , submittedBytes
    ) where

import Cardano.Crypto.Hash
    ( hashToBytes
    )
import Cardano.Ledger.Api
    ( DijkstraEra
    , eraProtVerLow
    )
import Cardano.Ledger.Binary
    ( DecCBOR (decCBOR)
    , DecoderError
    , decodeFullAnnotator
    , serialize'
    )
import Cardano.Ledger.Core
    ( TopTx
    , Tx
    , txIdTx
    )
import Cardano.Ledger.Hashes
    ( extractHash
    )
import Cardano.Ledger.MempoolTx.Internal
    ( MempoolTx (UnsafeMkMempoolTx)
    )
import Cardano.Ledger.TxIn
    ( TxId (..)
    )
import Cardano.Wallet.Address.Derivation
    ( hex
    )
import Cardano.Wallet.Primitive.Types.Tx.SealedTx
    ( SealedTx
    , sealedTxFromBytes
    , sealedTxFromBytes'
    , sealedTxFromLedgerTx
    , serialisedTx
    , unsafeReadTx
    )
import Cardano.Wallet.Shelley.Transaction
    ( checkSealedTxForSigning
    )
import Cardano.Wallet.Transaction
    ( ErrSignTx (..)
    )
import Cardano.Wallet.Unsafe
    ( unsafeFromHex
    )
import Control.Monad
    ( forM_
    )
import Data.Aeson
    ( Value
    , eitherDecodeStrict
    , withObject
    , (.:)
    )
import Data.Aeson.Types
    ( Parser
    , parseEither
    )
import Data.ByteString
    ( ByteString
    )
import Data.FileEmbed
    ( embedFile
    , makeRelativeToProject
    )
import Test.Hspec
    ( Spec
    , describe
    , it
    , shouldBe
    )
import Prelude

import qualified Cardano.Wallet.Read as Read
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.Encoding as T

spec :: Spec
spec = describe "Musashi transactions" $ do
    forM_ dijkstraSubmitted $ \v -> describe (vectorName v) $ do
        it "decodes the block form with the chain's transaction id"
            $ fmap ledgerTxIdHex (blockTx v)
            `shouldBe` Right (vectorTxId v)
        it "re-encodes the block form as the submitted mempool form"
            $ fmap mempoolForm (blockTx v)
            `shouldBe` Right (submittedBytes v)
        it "seals the decoded transaction as the submitted bytes"
            $ fmap (serialisedTx . sealedTxFromLedgerTx . inRead) (blockTx v)
            `shouldBe` Right (submittedBytes v)
        it "reads the submitted bytes as Dijkstra with the chain's id"
            $ fmap describeSealed (sealedTxFromBytes (submittedBytes v))
            `shouldBe` Right
                (Read.EraValue Read.Dijkstra, vectorTxId v, submittedBytes v)

    describe (vectorName m2) $ do
        it "decodes the block form with the chain's transaction id"
            $ fmap ledgerTxIdHex (blockTx m2)
            `shouldBe` Right (vectorTxId m2)
        it "reads the submitted Conway bytes as Conway with the chain's id"
            $ fmap describeSealed (sealedTxFromBytes (submittedBytes m2))
            `shouldBe` Right
                (Read.EraValue Read.Conway, vectorTxId m2, submittedBytes m2)
        it "reads the submitted bytes as the block's transaction in Dijkstra"
            $ fmap
                (serialisedTx . reseal)
                (sealedTxFromBytes' (Read.EraValue Read.Dijkstra) (submittedBytes m2))
            `shouldBe` fmap mempoolForm (blockTx m2)

    describe (vectorName m5) $ do
        it "decodes the block form with the chain's transaction id"
            $ fmap ledgerTxIdHex (blockTx m5)
            `shouldBe` Right (vectorTxId m5)
        it "has a three-element mempool form"
            $ fmap (BS.take 1 . mempoolForm) (blockTx m5)
            `shouldBe` Right "\x83"
        it
            "reads the mempool form as Conway, and as Dijkstra with Dijkstra latest"
            $ case blockTx m5 of
                Left e -> error (show e)
                Right tx -> do
                    let bytes = mempoolForm tx
                        eraOf = fmap (\(era, _, _) -> era) . fmap describeSealed
                    eraOf (sealedTxFromBytes bytes)
                        `shouldBe` Right (Read.EraValue Read.Conway)
                    eraOf (sealedTxFromBytes' (Read.EraValue Read.Dijkstra) bytes)
                        `shouldBe` Right (Read.EraValue Read.Dijkstra)

    describe "checkSealedTxForSigning" $ do
        let writingConway =
                checkSealedTxForSigning (Read.EraValue Read.Conway)
            writingDijkstra =
                checkSealedTxForSigning (Read.EraValue Read.Dijkstra)
            received = either (error . show) id . sealedTxFromBytes
            m5Mempool = either (error . show) mempoolForm (blockTx m5)
            m2Body = BS.dropEnd 2 (submittedBytes m2)
        forM_ dijkstraSubmitted $ \v -> do
            let sealed = received (submittedBytes v)
            it ("refuses " <> vectorName v <> ", when writing Conway")
                $ writingConway sealed
                `shouldBe` Left ErrSignTxDijkstraOnly
            it ("refuses " <> vectorName v <> ", when writing Dijkstra")
                $ writingDijkstra sealed
                `shouldBe` Left (ErrSignTxFieldsNotDecoded ["direct deposits"])
        it "accepts transactions with nothing hidden, when writing Conway"
            $ forM_ [submittedBytes m2, m5Mempool]
            $ \bytes ->
                writingConway (received bytes) `shouldBe` Right ()
        it "accepts transactions with nothing hidden, when writing Dijkstra"
            $ forM_ [submittedBytes m2, m5Mempool]
            $ \bytes ->
                writingDijkstra (received bytes) `shouldBe` Right ()
        it "refuses an is_valid flag that is false, when writing Dijkstra" $ do
            let sealed = received (m2Body <> "\xf4\xf6")
            writingDijkstra sealed `shouldBe` Left ErrSignTxNotDijkstra
            writingConway sealed `shouldBe` Right ()

{-----------------------------------------------------------------------------
    Vectors
------------------------------------------------------------------------------}

data Vector = Vector
    { vectorName :: String
    , vectorTxId :: ByteString
    -- ^ The transaction id in hex, as the chain lists it.
    , vectorBlockForm :: ByteString
    , vectorSubmitted :: Maybe ByteString
    -- ^ The text envelope that was submitted, when one was kept.
    }

-- | The transactions that @cardano-cli@ submitted in the Dijkstra format.
dijkstraSubmitted :: [Vector]
dijkstraSubmitted =
    [ Vector
        "M1, a direct deposit"
        "3f96dec0219dec266b9f27fceba2d30c708d84229c493374db04c5ad2182cf8d"
        $( embedFile
            =<< makeRelativeToProject "test/data/musashi/M1-3f96dec0.tx.cbor"
         )
        ( Just
            $( embedFile
                =<< makeRelativeToProject "test/data/musashi/M1-3f96dec0.submitted.json"
             )
        )
    , Vector
        "M3, a registration and a direct deposit"
        "0112fda6e8ac380965e08880c9ba9b15866603c55379d09579ff57f2ed38ef2c"
        $( embedFile
            =<< makeRelativeToProject "test/data/musashi/M3-0112fda6.tx.cbor"
         )
        ( Just
            $( embedFile
                =<< makeRelativeToProject "test/data/musashi/M3-0112fda6.submitted.json"
             )
        )
    , Vector
        "M4, a withdrawal and a direct deposit"
        "ca551ade1ebe8aa52a1fa7c59d9eaa0f815acbaaa7d3c1247e8f43177b9576cd"
        $( embedFile
            =<< makeRelativeToProject "test/data/musashi/M4-ca551ade.tx.cbor"
         )
        ( Just
            $( embedFile
                =<< makeRelativeToProject "test/data/musashi/M4-ca551ade.submitted.json"
             )
        )
    , Vector
        "M6, a direct deposit"
        "d0ea2a12eaec7e913b930dc098e32c024ce9732746a3aead7ab867965964784a"
        $( embedFile
            =<< makeRelativeToProject "test/data/musashi/M6-d0ea2a12.tx.cbor"
         )
        ( Just
            $( embedFile
                =<< makeRelativeToProject "test/data/musashi/M6-d0ea2a12.submitted.json"
             )
        )
    ]

-- | A partial withdrawal, submitted as a Conway transaction.
m2 :: Vector
m2 =
    Vector
        "M2, a withdrawal submitted in the Conway format"
        "da0a95ec41c15e290c2ccdb60a21929099b6ed9c350c0e168ff930104d5a14fa"
        $( embedFile
            =<< makeRelativeToProject "test/data/musashi/M2-da0a95ec.tx.cbor"
         )
        ( Just
            $( embedFile
                =<< makeRelativeToProject "test/data/musashi/M2-da0a95ec.submitted.json"
             )
        )

-- | A payment the wallet built and submitted.
m5 :: Vector
m5 =
    Vector
        "M5, a payment built by the wallet"
        "fd1da205a0f56a4923d8a25e5cbe7032eb4c197654a62695580b81028f1dcfc4"
        $( embedFile
            =<< makeRelativeToProject "test/data/musashi/M5-fd1da205.tx.cbor"
         )
        Nothing

{-----------------------------------------------------------------------------
    Codecs
------------------------------------------------------------------------------}

-- | The block form decoded by the ledger's Dijkstra block decoder.
blockTx :: Vector -> Either DecoderError (Tx TopTx DijkstraEra)
blockTx v =
    decodeFullAnnotator
        (eraProtVerLow @DijkstraEra)
        "DijkstraTx"
        decCBOR
        (BL.fromStrict (vectorBlockForm v))

-- | The ledger's mempool encoding of a Dijkstra transaction.
mempoolForm :: Tx TopTx DijkstraEra -> ByteString
mempoolForm = serialize' (eraProtVerLow @DijkstraEra) . UnsafeMkMempoolTx

ledgerTxIdHex :: Tx TopTx DijkstraEra -> ByteString
ledgerTxIdHex tx = case txIdTx tx of
    TxId h -> hex (hashToBytes (extractHash h))

inRead :: Tx TopTx DijkstraEra -> Read.Tx DijkstraEra
inRead = Read.Tx

-- | The bytes of the submitted text envelope.
submittedBytes :: Vector -> ByteString
submittedBytes v = case vectorSubmitted v of
    Nothing -> error (vectorName v <> ": no submitted transaction")
    Just json ->
        either
            (error . ((vectorName v <> ": ") <>))
            (unsafeFromHex . T.encodeUtf8)
            $ eitherDecodeStrict json >>= parseEither cborHex
  where
    cborHex :: Value -> Parser T.Text
    cborHex = withObject "TextEnvelope" (.: "cborHex")

-- | The era a sealed transaction is held in, its id in hex and its bytes.
describeSealed
    :: SealedTx -> (Read.EraValue Read.Era, ByteString, ByteString)
describeSealed sealed = case unsafeReadTx sealed of
    Read.EraValue (tx :: Read.Tx era) ->
        ( Read.EraValue (Read.theEra @era)
        , hex (hashToBytes (Read.hashFromTxId (Read.getTxId tx)))
        , serialisedTx sealed
        )

-- | Seal the transaction a sealed transaction is held as, so that its bytes
-- are the wallet's encoding of it.
reseal :: SealedTx -> SealedTx
reseal sealed = case unsafeReadTx sealed of
    Read.EraValue tx -> sealedTxFromLedgerTx tx
