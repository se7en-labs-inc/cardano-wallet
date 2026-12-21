{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

module Cardano.Wallet.Network.ImplementationSpec
    ( spec
    ) where

import Cardano.Ledger.Coin
    ( Coin (..)
    )
import Cardano.Ledger.Core
    ( feeTxBodyL
    , mkBasicTx
    , mkBasicTxBody
    )
import Cardano.Wallet.Network
    ( ErrPostTx (..)
    , TxWriteFormat (..)
    )
import Cardano.Wallet.Network.Implementation
    ( consensusGenTxFromTxRecent
    , handleIOException
    , postSealedTxWith
    , postedGenTx
    , recoveringNodeConnection
    , retryOnConnectionLost
    )
import Cardano.Wallet.Primitive.Types.Tx.SealedTx
    ( SealedTx
    , persistSealedTx
    , sealedTxFromBytes
    , sealedTxFromBytes'
    , sealedTxFromLedgerTx
    , serialisedTx
    , unPersistSealedTx
    , unsafeReadTx
    )
import Control.Exception
    ( throwIO
    )
import Control.Monad
    ( when
    )
import Control.Monad.Trans.Except
    ( runExceptT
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
import Data.Function
    ( (&)
    )
import Data.Functor.Identity
    ( Identity (..)
    )
import Data.IORef
    ( atomicModifyIORef'
    , modifyIORef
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
    , showHex
    )
import Test.Hspec
    ( Spec
    , describe
    , it
    , shouldBe
    )
import Test.QuickCheck
    ( Property
    , choose
    , conjoin
    , counterexample
    , forAll
    , ioProperty
    , property
    , (===)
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

        it "seals M2 in Dijkstra as its three-element layout"
            $ serialisedTx (builtInDijkstra musashiM2)
            `shouldBe` unhex m2InDijkstraForm

        it "keeps the array headers of the two forms"
            $ map (BS.take 1 . unhex) [musashiM1, musashiM2]
            `shouldBe` ["\x83", "\x84"]

        it "refuses a transaction from an era before Babbage"
            $ either Just (const Nothing) (consensusGenTxFromTxRecent alonzoTx)
            `shouldBe` Just (Read.EraValue Read.Alonzo)

    -- Each case posts a transaction through 'postSealedTxWith' with a
    -- submission double that records the generalised transaction it is
    -- given, and checks the era of the recorded transaction, its id and its
    -- bytes, whose first byte is the array header: 84 for the Conway form, 83
    -- for the Dijkstra mempool form.
    --
    -- A transaction reaches the network layer in one of three ways: as the
    -- bytes a client submits, which the API reads with 'sealedTxFromBytes'
    -- (transactions-submit, the shared wallet submit and
    -- /proxy/transactions); as a transaction the wallet built and sealed
    -- itself; and read back from the database for resubmission.
    it "gives the ledger's Dijkstra encoding of M2 as its Dijkstra form"
        $ toHex (serialisedTx (builtInDijkstra musashiM2))
        `shouldBe` m2InDijkstraForm

    describe "postSealedTxWith, Dijkstra format, Dijkstra node" $ do
        let post = postRecorded TxWriteInNodeEra (Read.EraValue Read.Dijkstra)
        it "posts submitted Conway bytes in the Dijkstra form"
            $ post (fromBytes musashiM2)
                >>= (`shouldBe` postedOnce dijkstraM2)
        it
            "posts submitted Dijkstra bytes without Dijkstra-only fields as Dijkstra"
            $ post (fromBytes m2InDijkstraForm)
                >>= (`shouldBe` postedOnce dijkstraM2)
        it "posts submitted bytes with a Dijkstra-only field as Dijkstra"
            $ post (fromBytes musashiM1)
                >>= (`shouldBe` postedOnce dijkstraM1)
        it "posts a transaction the wallet sealed in Dijkstra as Dijkstra"
            $ post (builtInDijkstra musashiM2)
                >>= (`shouldBe` postedOnce dijkstraM2)
        it "resubmits a stored Dijkstra transaction as Dijkstra"
            $ post (fromDatabase (builtInDijkstra musashiM2))
                >>= (`shouldBe` postedOnce dijkstraM2)
        it "resubmits a stored Conway transaction as Dijkstra"
            $ post (fromDatabase (fromBytes musashiM2))
                >>= (`shouldBe` postedOnce dijkstraM2)
        it "refuses a transaction whose is_valid flag is false"
            $ post (fromBytes m2ScriptInvalid)
                >>= (`shouldBe` (Left ErrPostTxScriptInvalidInDijkstra, []))
        it "refuses a transaction that Dijkstra cannot decode"
            $ post (fromBytes m2WithDepositFreeRegistration)
                >>= ( `shouldBe`
                        ( Left (ErrPostTxNotInNodeEra (Read.EraValue Read.Dijkstra))
                        , []
                        )
                    )

    describe "postSealedTxWith, Dijkstra format, Conway node" $ do
        let post = postRecorded TxWriteInNodeEra (Read.EraValue Read.Conway)
        it "posts submitted Conway bytes as Conway"
            $ post (fromBytes musashiM2)
                >>= (`shouldBe` postedOnce conwayM2)
        it "posts submitted Dijkstra-form bytes as Conway"
            $ post (fromBytes m2InDijkstraForm)
                >>= (`shouldBe` postedOnce conwayM2)
        it "refuses bytes with a Dijkstra-only field"
            $ post (fromBytes musashiM1)
                >>= ( `shouldBe`
                        ( Left (ErrPostTxNotInNodeEra (Read.EraValue Read.Conway))
                        , []
                        )
                    )

    describe "postSealedTxWith, Conway format" $ do
        let postOn era = postRecorded TxWriteConwayOnDijkstra (Read.EraValue era)
        it "posts submitted Conway bytes as Conway on a Dijkstra node"
            $ postOn Read.Dijkstra (fromBytes musashiM2)
                >>= (`shouldBe` postedOnce conwayM2)
        it "posts submitted Dijkstra-form bytes as Conway on a Dijkstra node"
            $ postOn Read.Dijkstra (fromBytes m2InDijkstraForm)
                >>= (`shouldBe` postedOnce conwayM2)
        it "resubmits a stored transaction as Conway on a Dijkstra node"
            $ postOn Read.Dijkstra (fromDatabase (builtInDijkstra musashiM2))
                >>= (`shouldBe` postedOnce conwayM2)
        it "posts a transaction the wallet sealed in Conway as Conway"
            $ postOn Read.Dijkstra (builtInConway musashiM2)
                >>= (`shouldBe` postedOnce conwayM2)
        it "posts a transaction whose is_valid flag is false as Conway"
            $ postOn Read.Dijkstra (fromBytes m2ScriptInvalid)
                >>= ( `shouldBe`
                        postedOnce
                            ( Read.EraValue Read.Conway
                            , unhex musashiM2Id
                            , BL.fromStrict (unhex m2ScriptInvalid)
                            )
                    )
        it "refuses a transaction held as Dijkstra"
            $ postOn Read.Dijkstra (fromBytes musashiM1)
                >>= ( `shouldBe`
                        ( Left
                            ( ErrPostTxEraUnsupported
                                TxWriteConwayOnDijkstra
                                (Read.EraValue Read.Dijkstra)
                            )
                        , []
                        )
                    )
        it
            "posts what the wallet posted before the Dijkstra format, on either node"
            $ property prop_conwayFormatPostsAsBefore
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
    dijkstraM1 =
        ( Read.EraValue Read.Dijkstra
        , unhex musashiM1Id
        , BL.fromStrict (unhex musashiM1)
        )
    dijkstraM2 =
        ( Read.EraValue Read.Dijkstra
        , unhex musashiM2Id
        , BL.fromStrict (unhex m2InDijkstraForm)
        )
    conwayM2 =
        ( Read.EraValue Read.Conway
        , unhex musashiM2Id
        , BL.fromStrict (unhex musashiM2)
        )
    abortedRead =
        Mux.IOException
            (pipeError "withIODataPtr (readHandle)" eINVAL)
            "readHandle errored"

type PostedTx = (Read.EraValue Read.Era, ByteString, BL.ByteString)

-- | Post a sealed transaction through 'postSealedTxWith' with a submission
-- double that accepts every transaction and records each one it is given,
-- described by 'postedGenTx'.
postRecorded
    :: TxWriteFormat
    -> Read.EraValue Read.Era
    -> SealedTx
    -> IO (Either ErrPostTx (), [Maybe PostedHex])
postRecorded format nodeEra sealed = do
    recorded <- newIORef []
    let submit genTx =
            Right () <$ modifyIORef recorded (fmap inHex (postedGenTx genTx) :)
    result <-
        runExceptT $ postSealedTxWith nullTracer format nodeEra submit sealed
    (result,) . reverse <$> readIORef recorded

postedOnce :: PostedTx -> (Either ErrPostTx (), [Maybe PostedHex])
postedOnce tx = (Right (), [Just (inHex tx)])

-- | A posted transaction with its id and bytes in hex, so that a failing
-- case shows bytes that can be read.
type PostedHex = (Read.EraValue Read.Era, String, String)

inHex :: PostedTx -> PostedHex
inHex (era, txid, bytes) = (era, toHex txid, toHex (BL.toStrict bytes))

toHex :: ByteString -> String
toHex = concatMap byte . BS.unpack
  where
    byte w =
        let digits = showHex w ""
        in  replicate (2 - length digits) '0' <> digits

-- | Client bytes, read the way the API reads them.
fromBytes :: String -> SealedTx
fromBytes = either (error . show) id . sealedTxFromBytes . unhex

-- | A sealed transaction stored in the database and read back from it.
fromDatabase :: SealedTx -> SealedTx
fromDatabase = either (error . show) id . unPersistSealedTx . persistSealedTx

-- | The transaction the wallet seals after building the given transaction
-- in Dijkstra.
builtInDijkstra :: String -> SealedTx
builtInDijkstra = builtIn Read.Dijkstra

-- | The transaction the wallet seals after building the given transaction
-- in Conway.
builtInConway :: String -> SealedTx
builtInConway = builtIn Read.Conway

-- | Decode the bytes in the given era and seal the ledger transaction, as the
-- wallet seals a transaction it builds.
builtIn :: Read.IsEra era => Read.Era era -> String -> SealedTx
builtIn era hex = case sealedTxFromBytes' (Read.EraValue era) (unhex hex) of
    Left e -> error (show e)
    Right sealed -> case unsafeReadTx sealed of
        Read.EraValue tx -> sealedTxFromLedgerTx tx

-- | With the Conway format, the default, the wallet posts what it posted
-- before the Dijkstra format existed, for every transaction it could hold
-- then: the bytes it held were read with no era later than Conway, and the
-- transaction was posted in the era it was read in. Transactions differ in
-- their fee, and each is posted as client bytes in both forms, as a
-- transaction the wallet sealed, and read back from the database, on a
-- Conway node and on a Dijkstra node.
prop_conwayFormatPostsAsBefore :: Property
prop_conwayFormatPostsAsBefore =
    forAll (choose (0, 45000000000000000)) $ \fee ->
        let conwayTx = Read.Tx (withFee fee) :: Read.Tx Read.Conway
            dijkstraTx = Read.Tx (withFee fee) :: Read.Tx Read.Dijkstra
            conwayBytes = serialisedTx (sealedTxFromLedgerTx conwayTx)
            dijkstraBytes = serialisedTx (sealedTxFromLedgerTx dijkstraTx)
            held =
                [ ("Conway bytes", fromRawBytes conwayBytes)
                , ("Dijkstra-form bytes", fromRawBytes dijkstraBytes)
                , ("sealed by the wallet", sealedTxFromLedgerTx conwayTx)
                ,
                    ( "sealed and stored"
                    , fromDatabase (sealedTxFromLedgerTx conwayTx)
                    )
                ,
                    ( "stored Dijkstra-form bytes"
                    , fromDatabase (fromRawBytes dijkstraBytes)
                    )
                , ("M2", fromBytes musashiM2)
                , ("M2 in the Dijkstra form", fromBytes m2InDijkstraForm)
                , ("M2 with is_valid false", fromBytes m2ScriptInvalid)
                ,
                    ( "M2 with a deposit-free registration"
                    , fromBytes m2WithDepositFreeRegistration
                    )
                ]
        in  conjoin
                [ counterexample (name <> " on a " <> show era <> " node")
                    $ ioProperty
                    $ do
                        actual <- postRecorded TxWriteConwayOnDijkstra era sealed
                        pure $ actual === postedBefore sealed
                | (name, sealed) <- held
                , era <- [Read.EraValue Read.Conway, Read.EraValue Read.Dijkstra]
                ]
  where
    withFee fee = mkBasicTx (mkBasicTxBody & setL feeTxBodyL (Coin fee))
    setL l x = runIdentity . l (const (Identity x))
    fromRawBytes = either (error . show) id . sealedTxFromBytes
    -- The posting before the Dijkstra format: the bytes read with Conway as
    -- the latest era, and the transaction posted in the era it was read in.
    postedBefore sealed =
        case sealedTxFromBytes' (Read.EraValue Read.Conway) (serialisedTx sealed) of
            Left e -> error (show e)
            Right before -> case unsafeReadTx before of
                Read.EraValue tx ->
                    either
                        (error . show)
                        (\genTx -> (Right (), [inHex <$> postedGenTx genTx]))
                        (consensusGenTxFromTxRecent tx)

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

-- | M2 in the Dijkstra mempool form: the same body and witnesses in a
-- three-element array, without the @is_valid@ flag.
m2InDijkstraForm :: String
m2InDijkstraForm = "83" <> drop 2 (take (length musashiM2 - 4) musashiM2) <> "f6"

-- | M2 with its @is_valid@ flag set to false. The flag is not part of the
-- body, so the transaction id is M2's.
m2ScriptInvalid :: String
m2ScriptInvalid = take (length musashiM2 - 4) musashiM2 <> "f4f6"

-- | M2 with a stake registration certificate without a deposit added to its
-- body: a Conway transaction that the Dijkstra decoder refuses, since
-- Dijkstra has only registration certificates with a deposit.
m2WithDepositFreeRegistration :: String
m2WithDepositFreeRegistration =
    "84a500d90102818258203f96dec0219dec266b9f27fceba2d30c708d84229c493374\
    \db04c5ad2182cf8d00018282583900b71edaeec8f0176f32fba6c2045a00ae4a4806\
    \44d3e0c3659be7fffa37479f87a1bde8fb458bd94d06c36d1222321651db381d3897\
    \f4df211a0098968082581d6072fef2baec5c2d799b36eb226518076b463bec7d2262\
    \ad5ddd6e06af1a08eb2b8b021a00030d40048182008200581c37479f87a1bde8fb45\
    \8bd94d06c36d1222321651db381d3897f4df2105a1581de037479f87a1bde8fb458b\
    \d94d06c36d1222321651db381d3897f4df211a00989680a100d90102828258209b2a\
    \a4c84c5d5a3803851d24fba4e48dd4e5c404e64193aa3b4932016ad813985840d813\
    \8f03796304a8d2c64d7719ea91a09d9fff2a81a923849fd081960f9ef5bf3891abdb\
    \01c04b9593927be842a261c07986662ee32d113bd2ffd2dcfee76f0082582081d584\
    \90d9a0092b71bd29ee72e9a7589b93848c2dd380c6a5db63cd2e683d535840210b8c\
    \6f49effe99bf7c03b32fc1bf8f07782e8c43e95a48612d5da882ee9d543187c12dbe\
    \93118461b0b322b22f4fc8f8e6a28dbeda599d0b93d016fa018d0ff5f6"

-- | Build an error the way the Win32 package does.
pipeError :: String -> Errno -> IOError
pipeError loc errno = errnoToIOError loc errno Nothing Nothing
