{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Copyright: © 2026 Cardano Foundation
-- License: Apache-2.0
--
-- The format the wallet writes transactions in on a Dijkstra node: how it is
-- read from the environment, that a value it does not read stops the wallet
-- at start, that the eras the API lists follow it, and that the wallet builds
-- a transaction in the era it reads the transaction back in.
module Cardano.Wallet.TxWriteFormatSpec
    ( spec
    ) where

import Cardano.Balance.Tx.Gen
    ( mockPParams
    )
import Cardano.Ledger.Api.PParams
    ( ppRefScriptCostMultiplierL
    , ppRefScriptCostStrideL
    )
import Cardano.Ledger.BaseTypes
    ( boundRational
    , knownNonZeroBounded
    )
import Cardano.Wallet
    ( ErrWriteTxEra (..)
    , buildEraOf
    , pparamsForTxWrite
    )
import Cardano.Wallet.Address.Derivation
    ( hex
    )
import Cardano.Wallet.Api.Http.Server.Error
    ( IsServerError (..)
    )
import Cardano.Wallet.Api.Types.Era
    ( ApiEra (..)
    , recentErasFor
    )
import Cardano.Wallet.Api.Types.Error
    ( ApiError (..)
    , ApiErrorInfo (..)
    , ApiErrorMessage (ApiErrorMessage)
    , ApiErrorNodeNotYetInRecentEra (ApiErrorNodeNotYetInRecentEra)
    , ApiErrorUnsupportedEra (ApiErrorUnsupportedEra)
    )
import Cardano.Wallet.Application
    ( nullTracers
    , serveWallet
    )
import Cardano.Wallet.DummyTarget.Primitive.Types
    ( dummyLedgerProtocolParameters
    , dummyNetworkParameters
    )
import Cardano.Wallet.Network
    ( ErrPostTx (..)
    , TxWriteFormat (..)
    , readTxWriteFormat
    , txWriteEra
    , txWriteFormatFromEnv
    , txWriteFormatVariable
    )
import Cardano.Wallet.Network.Implementation
    ( Log (..)
    , postSealedTxWith
    )
import Cardano.Wallet.Primitive.NetworkId
    ( NetworkId (..)
    )
import Cardano.Wallet.Primitive.Types.Tx.SealedTx
    ( SealedTx
    , sealedTxFromBytes
    )
import Cardano.Wallet.Shelley.MusashiVectorsSpec
    ( Vector (..)
    , blockTx
    , dijkstraSubmitted
    , m2
    , m5
    , mempoolForm
    , submittedBytes
    )
import Cardano.Wallet.Shelley.Transaction
    ( checkSealedTxForSigning
    )
import Cardano.Wallet.Transaction
    ( ErrSignTx (..)
    )
import Control.Exception
    ( bracket
    )
import Control.Monad
    ( forM_
    )
import Control.Monad.Trans.Except
    ( runExceptT
    )
import Control.Tracer
    ( Tracer (..)
    , emit
    )
import Data.Function
    ( (&)
    )
import Data.Generics.Internal.VL
    ( set
    )
import Data.IORef
    ( modifyIORef
    , newIORef
    , readIORef
    )
import Data.Maybe
    ( fromMaybe
    )
import Data.Text
    ( Text
    )
import Data.Text.Class
    ( ToText (..)
    )
import Servant.Server
    ( ServerError (..)
    )
import System.Environment
    ( lookupEnv
    , setEnv
    , unsetEnv
    )
import System.IO.Error
    ( isUserError
    )
import Test.Hspec
    ( Spec
    , describe
    , errorCall
    , it
    , shouldBe
    , shouldReturn
    , shouldThrow
    )
import Test.QuickCheck
    ( Gen
    , Property
    , counterexample
    , elements
    , forAll
    , forAllShow
    , oneof
    , property
    , (===)
    )
import Prelude

import qualified Cardano.Balance.Tx.Eras as Write
import qualified Cardano.Balance.Tx.Tx as Write
import qualified Cardano.Wallet.Read as Read
import qualified Data.Aeson as Aeson
import qualified Data.Set as Set
import qualified Data.Text.Encoding as T

spec :: Spec
spec = describe "Transaction write format" $ do
    describe "txWriteFormatFromEnv" $ do
        it "writes Conway transactions when the variable is unset" $ do
            txWriteFormatFromEnv Nothing `shouldBe` Right TxWriteConwayOnDijkstra

        it "treats an empty value as unset, as Windows does" $ do
            txWriteFormatFromEnv (Just "")
                `shouldBe` Right TxWriteConwayOnDijkstra

        it "reads dijkstra and conway" $ do
            txWriteFormatFromEnv (Just "dijkstra")
                `shouldBe` Right TxWriteInNodeEra
            txWriteFormatFromEnv (Just "conway")
                `shouldBe` Right TxWriteConwayOnDijkstra

        it "refuses any other value, naming the variable and the value" $ do
            txWriteFormatFromEnv (Just "Dijkstra")
                `shouldBe` Left
                    "CARDANO_WALLET_DIJKSTRA_TX_FORMAT must be \"dijkstra\" or\
                    \ \"conway\", not \"Dijkstra\""
            txWriteFormatFromEnv (Just " dijkstra")
                `shouldBe` Left
                    "CARDANO_WALLET_DIJKSTRA_TX_FORMAT must be \"dijkstra\" or\
                    \ \"conway\", not \" dijkstra\""

    -- These steps set and restore the variable in the process environment.
    -- The suite runs its items in parallel, so the steps share one item and
    -- run in order. No other spec in this suite reads the variable.
    describe "readTxWriteFormat and serveWallet" $ do
        it
            "read the variable, and serveWallet refuses to start on a value\
            \ it does not read"
            $ do
                withFormatVariable Nothing readTxWriteFormat
                    `shouldReturn` TxWriteConwayOnDijkstra
                withFormatVariable (Just "dijkstra") readTxWriteFormat
                    `shouldReturn` TxWriteInNodeEra
                withFormatVariable (Just "conway") readTxWriteFormat
                    `shouldReturn` TxWriteConwayOnDijkstra
                withFormatVariable (Just "dijkstr") readTxWriteFormat
                    `shouldThrow` isUserError
                withFormatVariable (Just "dijkstr") startWallet
                    `shouldThrow` isUserError
                withFormatVariable (Just "conway") startWallet
                    `shouldThrow` errorCall notReachedMessage

    describe "recentErasFor" $ do
        it "lists Conway alone in the Conway format"
            $ recentErasFor TxWriteConwayOnDijkstra
            `shouldBe` Set.fromList [ApiConway]

        it "lists Conway and Dijkstra in the node's era"
            $ recentErasFor TxWriteInNodeEra
            `shouldBe` Set.fromList [ApiConway, ApiDijkstra]

        it "lists the eras a refused Dijkstra transaction may be posted in" $ do
            let refusal format =
                    errorInfo
                        $ ErrPostTxEraUnsupported format (Read.EraValue Read.Dijkstra)
                unsupported eras =
                    Just
                        $ UnsupportedEra
                        $ ApiErrorUnsupportedEra ApiDijkstra (Set.fromList eras)
            refusal TxWriteConwayOnDijkstra `shouldBe` unsupported [ApiConway]
            refusal TxWriteInNodeEra
                `shouldBe` unsupported [ApiConway, ApiDijkstra]

        it "lists the eras the wallet writes in when the node is too old" $ do
            let tooOld format =
                    errorInfo $ ErrNodeNotYetInRecentEra format "Babbage"
                notYet eras =
                    Just
                        $ NodeNotYetInRecentEra
                        $ ApiErrorNodeNotYetInRecentEra ApiBabbage (Set.fromList eras)
            tooOld TxWriteConwayOnDijkstra `shouldBe` notYet [ApiConway]
            tooOld TxWriteInNodeEra `shouldBe` notYet [ApiConway, ApiDijkstra]

    describe "signing a supplied transaction on a Dijkstra node" $ do
        let received = either (error . show) id . sealedTxFromBytes
            signingIn format =
                checkSealedTxForSigning
                    (txWriteEra format (Read.EraValue Read.Dijkstra))
            withDeposits = map (received . submittedBytes) dijkstraSubmitted
            nothingHidden =
                [ received (submittedBytes m2)
                , received (either (error . show) mempoolForm (blockTx m5))
                ]

        it "refuses a transaction only Dijkstra reads, in the Conway format"
            $ forM_ withDeposits
            $ \sealed ->
                signingIn TxWriteConwayOnDijkstra sealed
                    `shouldBe` Left ErrSignTxDijkstraOnly

        it "refuses direct deposits, in the Dijkstra format"
            $ forM_ withDeposits
            $ \sealed ->
                signingIn TxWriteInNodeEra sealed
                    `shouldBe` Left (ErrSignTxFieldsNotDecoded ["direct deposits"])

        it "accepts transactions with nothing hidden, in either format"
            $ forM_ [minBound .. maxBound]
            $ \format ->
                map (signingIn format) nothingHidden
                    `shouldBe` [Right (), Right ()]

        it "answers each refusal as a client error that says why" $ do
            let answer e =
                    ( errHTTPCode (toServerError e)
                    , info <$> decoded e
                    , messageText . message <$> decoded e
                    )
                messageText (ApiErrorMessage text) = text
                decoded :: ErrSignTx -> Maybe ApiError
                decoded = Aeson.decode . errBody . toServerError
            answer ErrSignTxDijkstraOnly
                `shouldBe` ( 403
                           , Just
                                $ UnsupportedEra
                                $ ApiErrorUnsupportedEra
                                    ApiDijkstra
                                    (Set.singleton ApiConway)
                           , Just
                                "The wallet cannot sign this transaction. It can\
                                \ be read only as a Dijkstra transaction, and the\
                                \ wallet writes Conway transactions."
                           )
            answer ErrSignTxNotDijkstra
                `shouldBe` ( 403
                           , Just TxNotInNodeEra
                           , Just
                                "The wallet cannot sign this transaction. The\
                                \ wallet writes Dijkstra transactions, and this one\
                                \ cannot be read as a Dijkstra transaction."
                           )
            answer (ErrSignTxFieldsNotDecoded ["guards", "direct deposits"])
                `shouldBe` ( 400
                           , Just BadRequest
                           , Just
                                "The wallet cannot sign this transaction. It\
                                \ carries guards, direct deposits, which the wallet\
                                \ does not show when it decodes a transaction."
                           )

    describe "postSealedTxWith" $ do
        let sealedM2 =
                either (error . show) id $ sealedTxFromBytes (submittedBytes m2)
            postLine era bytes =
                "Posting transaction "
                    <> T.decodeUtf8 (vectorTxId m2)
                    <> " to the node in the "
                    <> era
                    <> " era, serialized as: "
                    <> T.decodeUtf8 (hex bytes)
            m2Block = either (error . show) id (blockTx m2)

        it "traces M2 posted in the Dijkstra format with its mempool bytes"
            $ tracedPosts TxWriteInNodeEra (Read.EraValue Read.Dijkstra) sealedM2
            `shouldReturn` [postLine "Dijkstra" (mempoolForm m2Block)]

        it "traces M2 posted in the Conway format with its submitted bytes"
            $ tracedPosts
                TxWriteConwayOnDijkstra
                (Read.EraValue Read.Dijkstra)
                sealedM2
            `shouldReturn` [postLine "Conway" (submittedBytes m2)]

    describe "pparamsForTxWrite and txWriteEra" $ do
        it "build a transaction in the era it is read back in"
            $ property prop_buildEraIsReadBackEra

-- | For either format and a node in Conway or Dijkstra, the era of the
-- protocol parameters the wallet builds with is the era 'txWriteEra' reads
-- the sealed transaction back in. The only refusal is the Conway format on a
-- Dijkstra node whose reference script tiers are dearer than Conway's.
prop_buildEraIsReadBackEra :: Property
prop_buildEraIsReadBackEra =
    forAll (elements [minBound .. maxBound]) $ \format ->
        forAllShow genNodePParams (\(tiers, _, _) -> tiers) $ \(_, nodeEra, pp) ->
            counterexample (show (format, nodeEra))
                $ case pparamsForTxWrite format pp of
                    Right built ->
                        buildEraOf built === txWriteEra format nodeEra
                    Left (ErrEraNotYetSupported refusedIn "Dijkstra") ->
                        (refusedIn, format, nodeEra)
                            === ( TxWriteConwayOnDijkstra
                                , TxWriteConwayOnDijkstra
                                , Read.EraValue Read.Dijkstra
                                )
                    Left e ->
                        counterexample (show e) False

-- | Protocol parameters of a node in Conway, or in Dijkstra with reference
-- script tiers cheaper, equal to or dearer than Conway's, with a description
-- of the tiers.
genNodePParams
    :: Gen (String, Read.EraValue Read.Era, Write.PParamsInAnyRecentEra)
genNodePParams =
    oneof
        [ pure
            ( "Conway parameters"
            , Read.EraValue Read.Conway
            , Write.PParamsInAnyRecentEra
                Write.RecentEraConway
                dummyLedgerProtocolParameters
            )
        , do
            multiplier <- elements [1.0, 1.1, 1.2, 1.3]
            stride <-
                elements
                    [ knownNonZeroBounded @20_000
                    , knownNonZeroBounded @25_599
                    , knownNonZeroBounded @25_600
                    , knownNonZeroBounded @30_000
                    ]
            pure
                ( "Dijkstra parameters, multiplier "
                    <> show (multiplier :: Rational)
                    <> ", stride "
                    <> show stride
                , Read.EraValue Read.Dijkstra
                , Write.PParamsInAnyRecentEra Write.RecentEraDijkstra
                    $ mockPParams @Write.Dijkstra
                    & set
                        ppRefScriptCostMultiplierL
                        ( fromMaybe (error "not a positive interval")
                            $ boundRational multiplier
                        )
                    & set ppRefScriptCostStrideL stride
                )
        ]

-- | The text of each post line the network tracer writes when a sealed
-- transaction is posted through 'postSealedTxWith' to a node that accepts it.
tracedPosts
    :: TxWriteFormat -> Read.EraValue Read.Era -> SealedTx -> IO [Text]
tracedPosts format nodeEra sealed = do
    traced <- newIORef []
    let tracer = Tracer $ emit $ \msg -> modifyIORef traced (msg :)
    _ <-
        runExceptT
            $ postSealedTxWith
                tracer
                format
                nodeEra
                (const $ pure $ Right ())
                sealed
    msgs <- reverse <$> readIORef traced
    pure [toText msg | msg@MsgPostGenTx{} <- msgs]

-- | The error information the API answers an error with.
errorInfo :: IsServerError e => e -> Maybe ApiErrorInfo
errorInfo = fmap info . Aeson.decode . errBody . toServerError

-- | Run an action with 'txWriteFormatVariable' set to a value, or unset, and
-- restore it afterwards.
withFormatVariable :: Maybe String -> IO a -> IO a
withFormatVariable value action =
    bracket
        (lookupEnv txWriteFormatVariable)
        (maybe (unsetEnv txWriteFormatVariable) (setEnv txWriteFormatVariable))
        (const $ assign value >> action)
  where
    assign =
        maybe (unsetEnv txWriteFormatVariable) (setEnv txWriteFormatVariable)

-- | Start the wallet with arguments that are never reached when the format
-- check at start refuses.
startWallet :: IO ()
startWallet = do
    _ <-
        serveWallet
            notReached
            dummyNetworkParameters
            notReached
            NMainnet
            []
            nullTracers
            Nothing
            Nothing
            notReached
            notReached
            Nothing
            Nothing
            Nothing
            Nothing
            ""
            notReached
            (const $ pure ())
    pure ()
  where
    notReached :: a
    notReached = error notReachedMessage

notReachedMessage :: String
notReachedMessage = "serveWallet went past the format check at start"
