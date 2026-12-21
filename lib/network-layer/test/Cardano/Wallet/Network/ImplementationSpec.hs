{-# LANGUAGE OverloadedStrings #-}

module Cardano.Wallet.Network.ImplementationSpec
    ( spec
    ) where

import Cardano.Ledger.Core
    ( mkBasicTx
    , mkBasicTxBody
    )
import Cardano.Wallet.Network
    ( ErrPostTx (..)
    )
import Cardano.Wallet.Network.Implementation
    ( consensusGenTxFromTxRecent
    , handleIOException
    , postedGenTx
    , recoveringNodeConnection
    , retryOnConnectionLost
    )
import Cardano.Wallet.Primitive.Types.Tx.SealedTx
    ( sealedTxFromBytes'
    , unsafeReadTx
    )
import Control.Exception
    ( throwIO
    )
import Control.Monad
    ( when
    )
import Control.Retry
    ( RetryAction (..)
    )
import Control.Tracer
    ( nullTracer
    )
import Data.ByteString
    ( ByteString
    )
import Data.Either
    ( isRight
    )
import Data.IORef
    ( atomicModifyIORef'
    , newIORef
    , readIORef
    )
import Data.Word
    ( Word8
    )
import Foreign.C.Error
    ( Errno
    , eACCES
    , eINVAL
    , errnoToIOError
    )
import Numeric
    ( readHex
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
import qualified Network.Mux as Mux

spec :: Spec
spec = do
    describe "handleIOException" $ do
        it "retries a failed read on a Windows named pipe"
            $ classify (pipeError "withIODataPtr (readHandle)" eINVAL)
                >>= (`shouldBe` ConsultPolicy)

        it "retries a failed write on a Windows named pipe"
            $ classify (pipeError "withIODataPtr (writeHandle)" eINVAL)
                >>= (`shouldBe` ConsultPolicy)

        it "does not retry an invalid argument raised elsewhere"
            $ classify (pipeError "recv" eINVAL)
                >>= (`shouldBe` DontRetry)

        it "does not retry a permission error at the pipe location"
            $ classify (pipeError "withIODataPtr (readHandle)" eACCES)
                >>= (`shouldBe` DontRetry)

    describe "recoveringNodeConnection" $ do
        it "retries a mux error from an aborted pipe read"
            $ do
                calls <- newIORef (0 :: Int)
                let action = do
                        n <- atomicModifyIORef' calls
                            $ \c -> (c + 1, c)
                        when (n == 0) $ throwIO abortedRead
                recoveringNodeConnection
                    nullTracer
                    (retryOnConnectionLost nullTracer)
                    action
                readIORef calls >>= (`shouldBe` 2)

    describe "consensusGenTxFromTxRecent" $ do
        it "posts a Conway transaction"
            $ isRight (consensusGenTxFromTxRecent conwayTx)
            `shouldBe` True

        it "posts a Dijkstra transaction"
            $ isRight (consensusGenTxFromTxRecent dijkstraTx)
            `shouldBe` True

        it "posts a Musashi Dijkstra transaction as its three-element bytes"
            $ posted Read.Dijkstra musashiM1
            `shouldBe` Right
                ( Just
                    ( Read.EraValue Read.Dijkstra
                    , unhex musashiM1Id
                    , BL.fromStrict (unhex musashiM1)
                    )
                )

        it "posts a Musashi Conway transaction as its four-element bytes"
            $ posted Read.Conway musashiM2
            `shouldBe` Right
                ( Just
                    ( Read.EraValue Read.Conway
                    , unhex musashiM2Id
                    , BL.fromStrict (unhex musashiM2)
                    )
                )

        it "keeps the array headers of the two forms"
            $ map (BS.take 1 . unhex) [musashiM1, musashiM2]
            `shouldBe` ["\x83", "\x84"]

        it "refuses a transaction from an era before Babbage"
            $ either Just (const Nothing) (consensusGenTxFromTxRecent alonzoTx)
            `shouldBe` Just
                (ErrPostTxEraUnsupported (Read.EraValue Read.Alonzo))
  where
    conwayTx = Read.Tx (mkBasicTx mkBasicTxBody) :: Read.Tx Read.Conway
    dijkstraTx = Read.Tx (mkBasicTx mkBasicTxBody) :: Read.Tx Read.Dijkstra
    alonzoTx = Read.Tx (mkBasicTx mkBasicTxBody) :: Read.Tx Read.Alonzo
    classify = handleIOException nullTracer
    -- Read the bytes in the given era, then describe what would be posted.
    posted
        :: Read.IsEra era
        => Read.Era era -> String -> Either String (Maybe PostedTx)
    posted era hex =
        case sealedTxFromBytes' (Read.EraValue era) (unhex hex) of
            Left e -> Left (show e)
            Right sealed -> case unsafeReadTx sealed of
                Read.EraValue tx ->
                    either (Left . show) (Right . postedGenTx)
                        $ consensusGenTxFromTxRecent tx
    abortedRead =
        Mux.IOException
            (pipeError "withIODataPtr (readHandle)" eINVAL)
            "readHandle errored"

type PostedTx = (Read.EraValue Read.Era, ByteString, BL.ByteString)

unhex :: String -> ByteString
unhex = BS.pack . go
  where
    go (a : b : rest) = byte [a, b] : go rest
    go _ = []
    byte :: String -> Word8
    byte digits = case readHex digits of
        [(n, "")] -> n
        _ -> error ("unhex: " <> digits)

-- | Transaction M1 on the Musashi testnet: a direct deposit into a reward
-- account, as cardano-cli submitted it in the Dijkstra mempool form.
musashiM1 :: String
musashiM1 =
    "83a400d9010281825820b75031e508e9135be879fb05b522bec1cbbbf8127aa8d4c1d2\
    \ada5891ddfea5e00018182581d6072fef2baec5c2d799b36eb226518076b463bec7d22\
    \62ad5ddd6e06af1a08ee38cb021a000298b51819a1581de037479f87a1bde8fb458bd9\
    \4d06c36d1222321651db381d3897f4df211a02faf080a100d901028182582081d58490\
    \d9a0092b71bd29ee72e9a7589b93848c2dd380c6a5db63cd2e683d535840e7baa8d92a\
    \305d739f36549a93abe52cca986db17bbb842858edca49b32c440c29267ad0f54522f1\
    \3c5d8d9d942d47db1d45559478cf37033202bbff88b4fe0cf6"

musashiM1Id :: String
musashiM1Id =
    "3f96dec0219dec266b9f27fceba2d30c708d84229c493374db04c5ad2182cf8d"

-- | Transaction M2 on the Musashi testnet: a partial withdrawal, submitted in
-- the Conway form, which keeps the @is_valid@ flag.
musashiM2 :: String
musashiM2 =
    "84a400d90102818258203f96dec0219dec266b9f27fceba2d30c708d84229c493374db\
    \04c5ad2182cf8d00018282583900b71edaeec8f0176f32fba6c2045a00ae4a480644d3\
    \e0c3659be7fffa37479f87a1bde8fb458bd94d06c36d1222321651db381d3897f4df21\
    \1a0098968082581d6072fef2baec5c2d799b36eb226518076b463bec7d2262ad5ddd6e\
    \06af1a08eb2b8b021a00030d4005a1581de037479f87a1bde8fb458bd94d06c36d1222\
    \321651db381d3897f4df211a00989680a100d90102828258209b2aa4c84c5d5a380385\
    \1d24fba4e48dd4e5c404e64193aa3b4932016ad813985840d8138f03796304a8d2c64d\
    \7719ea91a09d9fff2a81a923849fd081960f9ef5bf3891abdb01c04b9593927be842a2\
    \61c07986662ee32d113bd2ffd2dcfee76f0082582081d58490d9a0092b71bd29ee72e9\
    \a7589b93848c2dd380c6a5db63cd2e683d535840210b8c6f49effe99bf7c03b32fc1bf\
    \8f07782e8c43e95a48612d5da882ee9d543187c12dbe93118461b0b322b22f4fc8f8e6\
    \a28dbeda599d0b93d016fa018d0ff5f6"

musashiM2Id :: String
musashiM2Id =
    "da0a95ec41c15e290c2ccdb60a21929099b6ed9c350c0e168ff930104d5a14fa"

-- | Build an error the way the Win32 package does.
pipeError :: String -> Errno -> IOError
pipeError loc errno = errnoToIOError loc errno Nothing Nothing
