{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Copyright: © 2026 Cardano Foundation
-- License: Apache-2.0
--
-- The direct deposits the wallet reads from transactions recorded on the
-- Musashi Leios testnet.
--
-- The files in @test/data/Cardano/Wallet/Primitive/Ledger/Read/DirectDeposits@
-- are bytes taken from a node's ImmutableDB and LeiosDB:
--
-- * each @*.tx.cbor@ is one transaction as it appears in a block or an
--   endorser block, @[body, witnesses, auxiliary data, validity]@, named by
--   the first bytes of its id;
--
-- * @block-7600-*.cbor@ is the ranking block at height 7600 in the node's
--   disk format, which certifies endorser block @eb5b8607d3e95510@ of slot
--   164154 and carries no transactions of its own;
--
-- * @eb-164154-*.body.cbor@ and @eb-164154-*.txs.cbor@ are that endorser
--   block's body and its 32 transactions, one after the other.
module Cardano.Wallet.Primitive.Ledger.Read.DirectDepositsSpec
    ( spec
    ) where

import Cardano.Ledger.Api
    ( DijkstraEra
    )
import Cardano.Ledger.Binary
    ( decCBOR
    , decodeFullAnnotator
    )
import Cardano.Ledger.Core
    ( eraProtVerLow
    )
import Cardano.Wallet.Primitive.Ledger.Read.Block
    ( fromCardanoBlock
    )
import Cardano.Wallet.Primitive.Ledger.Read.Tx
    ( getDirectDeposits
    , primitiveTx
    )
import Cardano.Wallet.Primitive.Types.RewardAccount
    ( RewardAccount (..)
    )
import Cardano.Wallet.Read
    ( Tx (..)
    )
import Data.Map.Strict
    ( Map
    )
import Data.Text
    ( Text
    )
import Data.Text.Class
    ( FromText (..)
    )
import Numeric.Natural
    ( Natural
    )
import Ouroboros.Consensus.Block.SupportsLeios
    ( BlockSupportsLeios (inlineEndorserBlockTxs)
    )
import Ouroboros.Consensus.Cardano.Block
    ( HardForkBlock (BlockDijkstra)
    )
import Ouroboros.Consensus.Cardano.Node
    (
    )
import Ouroboros.Consensus.Leios.Types
    ( LeiosTx (..)
    , SerialisedEndorserBlock (..)
    )
import Ouroboros.Consensus.Shelley.HFEras
    ( StandardDijkstraBlock
    )
import Ouroboros.Consensus.Shelley.Ledger.Block
    ( decodeShelleyBlock
    )
import Ouroboros.Consensus.Shelley.Leios
    (
    )
import Ouroboros.Network.Block
    ( Serialised (..)
    )
import System.FilePath
    ( (</>)
    )
import Test.Hspec
    ( Spec
    , describe
    , expectationFailure
    , it
    , runIO
    , shouldBe
    )
import Test.Utils.Paths
    ( getTestData
    )
import Prelude

import qualified Cardano.Wallet.Primitive.Types.Block as W
import qualified Cardano.Wallet.Primitive.Types.Coin as W
import qualified Cardano.Wallet.Primitive.Types.Hash as W
import qualified Cardano.Wallet.Primitive.Types.Tx.Tx as W
import qualified Codec.CBOR.Read as CBOR
import qualified Codec.CBOR.Term as CBOR
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map

spec :: Spec
spec = describe "Cardano.Wallet.Primitive.Ledger.Read.DirectDepositsSpec" $ do
    describe "transactions from the Musashi testnet" $ do
        depositIntoOurs <- runIO $ readTx "deposit-into-ours-3f96dec0.tx.cbor"
        secondDeposit <- runIO $ readTx "deposit-into-ours-d0ea2a12.tx.cbor"
        withdrawal <- runIO $ readTx "withdrawal-from-ours-da0a95ec.tx.cbor"
        registerAndDeposit <-
            runIO $ readTx "register-and-deposit-0112fda6.tx.cbor"
        accountToAccount <-
            runIO $ readTx "account-to-account-ca551ade.tx.cbor"

        it "have the ids recorded on chain" $ do
            W.txId (primitiveTx depositIntoOurs)
                `shouldBe` txHash
                    "3f96dec0219dec266b9f27fceba2d30c708d84229c493374db04c5ad2182cf8d"
            W.txId (primitiveTx secondDeposit)
                `shouldBe` txHash
                    "d0ea2a12eaec7e913b930dc098e32c024ce9732746a3aead7ab867965964784a"
            W.txId (primitiveTx withdrawal)
                `shouldBe` txHash
                    "da0a95ec41c15e290c2ccdb60a21929099b6ed9c350c0e168ff930104d5a14fa"
            W.txId (primitiveTx registerAndDeposit)
                `shouldBe` txHash
                    "0112fda6e8ac380965e08880c9ba9b15866603c55379d09579ff57f2ed38ef2c"
            W.txId (primitiveTx accountToAccount)
                `shouldBe` txHash
                    "ca551ade1ebe8aa52a1fa7c59d9eaa0f815acbaaa7d3c1247e8f43177b9576cd"

        it "read a deposit of 50 ada into the first account"
            $ getDirectDeposits depositIntoOurs
            `shouldBe` topLevel [(firstAccount, ada 50)]
        it "read a deposit of 25 ada into the first account"
            $ getDirectDeposits secondDeposit
            `shouldBe` topLevel [(firstAccount, ada 25)]
        it "read no deposit from a transaction that only withdraws" $ do
            getDirectDeposits withdrawal `shouldBe` Map.empty
            W.withdrawals (primitiveTx withdrawal)
                `shouldBe` Map.fromList [(firstAccount, ada 10)]
        it "read a deposit into an account the same transaction registers"
            $ getDirectDeposits registerAndDeposit
            `shouldBe` topLevel [(secondAccount, ada 5)]
        it "read a deposit into one account next to a withdrawal from another" $ do
            getDirectDeposits accountToAccount
                `shouldBe` topLevel [(secondAccount, ada 20)]
            W.withdrawals (primitiveTx accountToAccount)
                `shouldBe` Map.fromList [(firstAccount, W.Coin 20_200_000)]
        it "carry the deposits into the wallet's transaction"
            $ W.directDeposits (primitiveTx accountToAccount)
            `shouldBe` getDirectDeposits accountToAccount

    describe "a transaction of a certified endorser block" $ do
        certifying <- runIO $ readBlock "block-7600-aeb77eb657a2bb6e.cbor"
        endorser <-
            runIO
                $ readEndorserBlock
                    "eb-164154-eb5b8607d3e95510.body.cbor"
                    "eb-164154-eb5b8607d3e95510.txs.cbor"
        let deposited =
                txHash
                    "3f96dec0219dec266b9f27fceba2d30c708d84229c493374db04c5ad2182cf8d"

        it "is not in the certifying block itself"
            $ W.transactions (walletBlock certifying)
            `shouldBe` []
        it
            "is read with its deposit once the endorser block's transactions are inlined"
            $ case inlineEndorserBlockTxs endorser (BlockDijkstra certifying) of
                Left e -> expectationFailure (show e)
                Right inlined -> do
                    let txs = W.transactions (fst $ fromCardanoBlock genesis inlined)
                    length txs `shouldBe` 32
                    (W.directDeposits <$> filter ((== deposited) . W.txId) txs)
                        `shouldBe` [topLevel [(firstAccount, ada 50)]]
  where
    walletBlock = fst . fromCardanoBlock genesis . BlockDijkstra
    genesis = W.Hash (BS.replicate 32 0)

{-------------------------------------------------------------------------------
                                   Values
-------------------------------------------------------------------------------}

-- | The reward account of the wallet that the transactions were made for.
firstAccount :: RewardAccount
firstAccount =
    FromKeyHash
        $ keyHash "37479f87a1bde8fb458bd94d06c36d1222321651db381d3897f4df21"

-- | The reward account of the second party.
secondAccount :: RewardAccount
secondAccount =
    FromKeyHash
        $ keyHash "ea05765a1fe40a951ff3137c9f970ef47a688be478fe2da556f757bb"

topLevel
    :: [(RewardAccount, W.Coin)] -> Map (W.TxLevel, RewardAccount) W.Coin
topLevel deposits =
    Map.fromList [((W.TopLevel, acct), coin) | (acct, coin) <- deposits]

ada :: Natural -> W.Coin
ada n = W.Coin (n * 1_000_000)

txHash :: Text -> W.Hash "Tx"
txHash = either (error . show) id . fromText

keyHash :: Text -> BS.ByteString
keyHash =
    W.getHash
        . either (error . show) id
        . fromText @(W.Hash "RewardAccount")

{-------------------------------------------------------------------------------
                                   Files
-------------------------------------------------------------------------------}

dataFile :: FilePath -> FilePath
dataFile name =
    $(getTestData)
        </> "Cardano"
        </> "Wallet"
        </> "Primitive"
        </> "Ledger"
        </> "Read"
        </> "DirectDeposits"
        </> name

-- | Decode a transaction in the format of a block body.
readTx :: FilePath -> IO (Tx DijkstraEra)
readTx name = do
    bytes <- BL.readFile (dataFile name)
    either (fail . show) (pure . Tx)
        $ decodeFullAnnotator (eraProtVerLow @DijkstraEra) "Tx" decCBOR bytes

-- | Decode a Dijkstra block stored in the node's disk format, which wraps the
-- block in a list with the index of its era (8 for Dijkstra).
readBlock :: FilePath -> IO StandardDijkstraBlock
readBlock name = do
    bytes <- BL.readFile (dataFile name)
    case BL.splitAt 2 bytes of
        (prefix, block)
            | prefix == BL.pack [0x82, 0x08] ->
                case CBOR.deserialiseFromBytes decodeShelleyBlock block of
                    Left e -> fail (show e)
                    Right (rest, decode)
                        | BL.null rest -> either (fail . show) pure (decode block)
                        | otherwise -> fail "bytes after the block"
        _ -> fail "not a Dijkstra block in the disk format"

readEndorserBlock
    :: FilePath -> FilePath -> IO SerialisedEndorserBlock
readEndorserBlock bodyName txsName = do
    body <- BL.readFile (dataFile bodyName)
    txs <- BL.readFile (dataFile txsName)
    MkSerialisedEndorserBlock (Serialised body) . fmap MkLeiosTx
        <$> splitItems txs

-- | Split concatenated CBOR items into the bytes of each.
splitItems :: BL.ByteString -> IO [BS.ByteString]
splitItems bytes
    | BL.null bytes = pure []
    | otherwise = case CBOR.deserialiseFromBytes CBOR.decodeTerm bytes of
        Left e -> fail (show e)
        Right (rest, _) -> do
            let size = BL.length bytes - BL.length rest
            (BL.toStrict (BL.take size bytes) :) <$> splitItems rest
