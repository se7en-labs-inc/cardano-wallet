{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE Rank2Types #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Cardano.Wallet.Api.ServerSpec (spec) where

import Cardano.Balance.Tx.Gen
    ( mockPParams
    )
import Cardano.Ledger.Api.PParams
    ( ppProtocolVersionL
    , ppRefScriptCostMultiplierL
    )
import Cardano.Ledger.BaseTypes
    ( ProtVer (..)
    , boundRational
    , natVersion
    , unsafeNonZero
    )
import Cardano.Ledger.Core
    ( emptyPParams
    )
import Cardano.Slotting.Slot
    ( EpochNo (..)
    )
import Cardano.Wallet.Api.Http.Server.Handlers.NetworkInformation
    ( getNetworkInformationInFormat
    , toApiWalletCapabilities
    )
import Cardano.Wallet.Api.Http.Shelley.Server
    ( IsServerError (..)
    , depositReturnedFromCertificates
    , depositTakenByBody
    , getNetworkClock
    , liftHandler
    , mkApiDirectDeposit
    )
import Cardano.Wallet.Api.Types
    ( ApiDirectDeposit (..)
    , ApiEraBuild (..)
    , ApiEraBuilds (..)
    , ApiNetworkInformation (..)
    , ApiRewardAccount (..)
    , ApiT (..)
    , ApiTxLevel (..)
    , ApiWalletCapabilities (..)
    , ApiWalletFeatures (..)
    , ApiWalletMode (..)
    )
import Cardano.Wallet.Api.Types.Era
    ( ApiEra (..)
    , fromReadEra
    )
import Cardano.Wallet.Application.Server
    ( Listen (..)
    , ListenError (..)
    , withListeningSocket
    )
import Cardano.Wallet.DB.Errors
    ( ErrNoSuchWallet (..)
    )
import Cardano.Wallet.DummyTarget.Primitive.Types
    ( dummyNetworkLayer
    )
import Cardano.Wallet.Network
    ( NetworkLayer (..)
    )
import Cardano.Wallet.Primitive.NetworkId
    ( NetworkDiscriminant (..)
    , NetworkId (..)
    )
import Cardano.Wallet.Primitive.Slotting
    ( PastHorizonException
    , TimeInterpreter
    , currentRelativeTime
    , mkTimeInterpreter
    , neverFails
    )
import Cardano.Wallet.Primitive.SyncProgress
    ( SyncTolerance (..)
    )
import Cardano.Wallet.Primitive.Types
    ( Block (..)
    , Certificate (..)
    , DelegationCertificate (..)
    , NonWalletCertificate (..)
    , PoolCertificate (..)
    , PoolRetirementCertificate (..)
    , SlotNo (..)
    , StartTime (..)
    )
import Cardano.Wallet.Primitive.Types.Address
    ( Address (..)
    )
import Cardano.Wallet.Primitive.Types.Coin
    ( Coin (..)
    )
import Cardano.Wallet.Primitive.Types.Hash
    ( Hash (..)
    )
import Cardano.Wallet.Primitive.Types.RewardAccount
    ( RewardAccount (..)
    )
import Cardano.Wallet.Primitive.Types.Tx.Tx
    ( TxLevel (..)
    )
import Cardano.Wallet.Primitive.Types.Tx.TxIn
    ( TxIn (..)
    )
import Cardano.Wallet.Primitive.Types.Tx.TxMeta
    ( Direction (..)
    )
import Cardano.Wallet.Primitive.Types.Tx.TxOut
    ( TxOut (..)
    )
import Cardano.Wallet.Tracing.Trace
    ( nullTracer
    )
import Cardano.Wallet.Unsafe
    ( unsafeFromText
    )
import Control.Monad
    ( forM_
    , void
    )
import Control.Monad.Trans.Except
    ( ExceptT (..)
    , throwE
    )
import Data.Either
    ( isLeft
    , isRight
    )
import Data.Function
    ( (&)
    )
import Data.Generics.Internal.VL
    ( set
    , (^.)
    )
import Data.Maybe
    ( fromMaybe
    , isJust
    , isNothing
    )
import Data.SOP.Counting
    ( exactlyOne
    )
import Data.Time.Clock
    ( addUTCTime
    , getCurrentTime
    )
import Network.Socket
    ( Family (..)
    , SockAddr (..)
    , SocketType (..)
    , accept
    , connect
    , defaultProtocol
    , getSocketName
    , socket
    , tupleToHostAddress
    )
import Ouroboros.Consensus.BlockchainTime.WallClock.Types
    ( RelativeTime (..)
    , mkSlotLength
    )
import Ouroboros.Consensus.Config.SecurityParam
    ( SecurityParam (..)
    )
import Servant.Server
    ( ServerError (..)
    , runHandler
    )
import Test.Hspec
    ( Spec
    , describe
    , it
    , pendingWith
    , shouldBe
    , shouldReturn
    , shouldSatisfy
    )
import Test.QuickCheck.Modifiers
    ( NonNegative (..)
    )
import Test.QuickCheck.Monadic
    ( PropertyM
    , assert
    , monadicIO
    , monitor
    , run
    )
import Test.QuickCheck.Property
    ( counterexample
    , property
    )
import Test.Utils.Platform
    ( skipOnWindows
    )
import UnliftIO.Async
    ( concurrently_
    , race_
    )
import UnliftIO.Concurrent
    ( threadDelay
    )
import Prelude

import qualified Cardano.Balance.Tx.Eras as Write
import qualified Cardano.Balance.Tx.Tx as Write
import qualified Cardano.Wallet as W
import qualified Cardano.Wallet.Api.Types.Amount as ApiAmount
import qualified Cardano.Wallet.Primitive.SyncProgress as S
import qualified Cardano.Wallet.Primitive.Types.EpochNo as Epoch
import qualified Cardano.Wallet.Primitive.Types.Pool as Pool
import qualified Cardano.Wallet.Primitive.Types.TokenBundle as TokenBundle
import qualified Cardano.Wallet.Read as Read
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import qualified Ouroboros.Consensus.HardFork.History.EraParams as HF
import qualified Ouroboros.Consensus.HardFork.History.Qry as HF
import qualified Ouroboros.Consensus.HardFork.History.Summary as HF

spec :: Spec
spec = do
    serverSpec
    networkInfoSpec
    walletCapabilitiesSpec
    errorHandlingSpec
    depositReturnedSpec
    depositTakenSpec
    directDepositSpec

serverSpec :: Spec
serverSpec = describe "API Server" $ do
    let lo = tupleToHostAddress (0x7f, 0, 0, 1)

    it "binds to the local interface" $ do
        withListeningSocket "127.0.0.1" ListenOnRandomPort $ \case
            Right (port, sock) -> do
                getSocketName sock
                    `shouldReturn` SockAddrInet (fromIntegral port) lo
            Left e -> fail (show e)

    it "can bind on any interface" $ do
        withListeningSocket "0.0.0.0" ListenOnRandomPort $ \case
            Right (port, sock) -> do
                getSocketName sock
                    `shouldReturn` SockAddrInet (fromIntegral port) 0
            Left e -> fail (show e)

    it "listens on the local interface" $ do
        let
            client port = do
                sock <- socket AF_INET Stream defaultProtocol
                connect sock $ SockAddrInet (fromIntegral port) lo

            server sock = do
                threadDelay 1_000_000
                void $ accept sock

            timeout = do
                threadDelay 2_000_000
                fail "test case timed out"

        withListeningSocket "127.0.0.1" ListenOnRandomPort $ \case
            Right (port, sock) ->
                race_ timeout
                    $ concurrently_ (client port) (server sock)
            Left e -> fail (show e)

    -- assuming there is no host "patate"
    it "handles bad host name" $ do
        withListeningSocket "patate" ListenOnRandomPort $ \res ->
            res `shouldBe` Left (ListenErrorHostDoesNotExist "patate")

    -- can't bind to link-local IPv6 address
    it "handles invalid address" $ do
        withListeningSocket "fe80::90c2:786f:431:b721" ListenOnRandomPort $ \res ->
            res
                `shouldBe` Left (ListenErrorInvalidAddress "fe80::90c2:786f:431:b721")

    -- Binding a privileged port is only denied for unprivileged processes.
    -- CI runners may run as root, with CAP_NET_BIND_SERVICE, or with a lowered
    -- net.ipv4.ip_unprivileged_port_start, where the bind succeeds instead —
    -- mark pending there rather than asserting a denial that cannot happen.
    it "handles privileged ports" $ do
        skipOnWindows "Impossible to uniquely detect this error case"
        withListeningSocket "127.0.0.1" (ListenOnPort 23) $ \case
            Right _ ->
                pendingWith "Environment permits binding privileged ports"
            Left e ->
                e `shouldBe` ListenErrorOperationNotPermitted

    it "handles port in use" $ do
        skipOnWindows "Windows permits listening on same port multiple times"
        withListeningSocket "127.0.0.1" ListenOnRandomPort $ \case
            Right (port, _) ->
                withListeningSocket "127.0.0.1" (ListenOnPort port) $ \res ->
                    res `shouldBe` Left (ListenErrorAddressAlreadyInUse (Just port))
            Left e -> fail (show e)

networkInfoSpec :: Spec
networkInfoSpec = describe "getNetworkInformation" $ do
    -- 'getNetworkInformation' reads the write format from the process
    -- environment, which the write format spec changes while this one runs, so
    -- these specs name the format.
    it
        "doesn't return 500 when the time interpreter horizon is behind\
        \ the current time"
        $ property
        $ \(gap' :: (NonNegative Int)) ->
            monadicIO $ do
                let gap = fromRational $ toRational $ getNonNegative gap'
                st <- run $ StartTime . ((negate gap) `addUTCTime`) <$> getCurrentTime
                let ti = forkInterpreter st
                now <- currentRelativeTime ti
                let nodeTip' = SlotNo 0
                let nl = mockNetworkLayer nodeTip' ti now
                Right info <-
                    run
                        $ runHandler
                        $ getNetworkInformationInFormat
                            W.TxWriteConwayOnDijkstra
                            (NTestnet 1)
                            nl
                            Node

                --  0              20
                --  *               |        *
                --  Node tip     Horizon   Network Tip
                --  <------------------------>
                --            gap
                --
                --  20 = epoch length = 10*k
                if gap >= 20
                    then do
                        assertWith "networkTip is Nothing" $ isNothing $ networkTip info
                        assertWith "nextEpoch is Nothing" $ isNothing $ nextEpoch info
                    else do
                        assertWith "networkTip is Just " $ isJust $ networkTip info
                        assertWith "nextEpoch is Just" $ isJust $ nextEpoch info

    it "reports the eras the wallet builds in while the node is in Mary" $ do
        st <- StartTime <$> getCurrentTime
        let ti = forkInterpreter st
        now <- currentRelativeTime ti
        let capabilitiesIn format = do
                Right info <-
                    runHandler
                        $ getNetworkInformationInFormat
                            format
                            (NTestnet 1)
                            (mockNetworkLayer (SlotNo 0) ti now)
                            Node
                pure $ walletCapabilities info
        capabilitiesIn W.TxWriteConwayOnDijkstra
            >>= ( `shouldBe`
                    Just (capabilitiesWith (undecidedIn ApiConway) False)
                )
        capabilitiesIn W.TxWriteInNodeEra
            >>= ( `shouldBe`
                    Just (capabilitiesWith (buildsIn ApiDijkstra) False)
                )
  where
    assertWith :: String -> Bool -> PropertyM IO ()
    assertWith lbl condition = do
        let flag = if condition then "✓" else "✗"
        monitor (counterexample $ lbl <> " " <> flag)
        assert condition

    mockNetworkLayer
        :: SlotNo
        -> TimeInterpreter (ExceptT PastHorizonException IO)
        -> RelativeTime
        -> NetworkLayer IO Block
    mockNetworkLayer sl ti relativeTime =
        dummyNetworkLayer
            { currentNodeEra = pure $ Read.EraValue Read.Mary
            , currentPParams =
                pure $ Read.EraValue $ Read.PParams @Read.Mary emptyPParams
            , currentNodeTip =
                pure
                    $ Read.BlockTip
                        { slotNo = Read.SlotNo $ fromIntegral $ unSlotNo sl
                        , headerHash = mockHash
                        , blockNo = Read.BlockNo $ fromIntegral $ unSlotNo sl
                        }
            , timeInterpreter = ti
            , syncProgress = \slot ->
                S.syncProgress
                    (SyncTolerance 10)
                    (neverFails "syncProgress" ti)
                    slot
                    relativeTime
            }
      where
        mockHash :: Read.RawHeaderHash
        mockHash = Read.mockRawHeaderHash 0

    forkInterpreter startTime =
        let
            start = HF.initBound
            end =
                (HF.initBound)
                    { HF.boundTime = RelativeTime 20
                    , HF.boundSlot = SlotNo 20
                    , HF.boundEpoch = EpochNo 1
                    }

            era1Params =
                HF.defaultEraParams
                    (SecurityParam $ unsafeNonZero 2)
                    (mkSlotLength 1)
                    HF.NoPerasEnabled
            summary =
                HF.summaryWithExactly
                    $ exactlyOne
                    $ HF.EraSummary start (HF.EraEnd end) era1Params
            int = HF.mkInterpreter summary
        in
            mkTimeInterpreter nullTracer startTime (pure int)

walletCapabilitiesSpec :: Spec
walletCapabilitiesSpec = describe "toApiWalletCapabilities" $ do
    let dijkstraPP = mockPParams @Write.Dijkstra
        positive = fromMaybe (error "not a positive interval") . boundRational
        atVersion v = set ppProtocolVersionL (ProtVer v 0)
        inShelley = Read.EraValue $ Read.PParams @Read.Shelley emptyPParams
        inMary = Read.EraValue $ Read.PParams @Read.Mary emptyPParams
        inBabbage = Read.EraValue $ Read.PParams @Read.Babbage emptyPParams
        inConwayAt v =
            Read.EraValue
                $ Read.PParams @Read.Conway
                $ atVersion v
                $ mockPParams @Write.Conway
        inConway = inConwayAt (natVersion @10)
        inDijkstra = Read.EraValue . Read.PParams @Read.Dijkstra
        dearerDijkstraPP =
            dijkstraPP & set ppRefScriptCostMultiplierL (positive 1.3)

        inConwayFormat = toApiWalletCapabilities W.TxWriteConwayOnDijkstra
        inDijkstraFormat = toApiWalletCapabilities W.TxWriteInNodeEra

    it
        "reports Dijkstra as undecided before Dijkstra, in the Conway format"
        $ do
            forM_ [inShelley, inMary, inBabbage] $ \nodePP ->
                inConwayFormat nodePP
                    `shouldBe` capabilitiesWith (undecidedIn ApiConway) False
            inConwayFormat inConway
                `shouldBe` capabilitiesWith (undecidedIn ApiConway) True

    it "reports Dijkstra as built in Conway on a Dijkstra node"
        $ inConwayFormat (inDijkstra dijkstraPP)
        `shouldBe` capabilitiesWith (buildsIn ApiConway) False

    it "reports Dijkstra as not built when its reference tiers are dearer"
        $ inConwayFormat (inDijkstra dearerDijkstraPP)
        `shouldBe` capabilitiesWith noBuild False

    it "reports Dijkstra as built in Dijkstra in the Dijkstra format" $ do
        forM_ [inShelley, inMary, inBabbage] $ \nodePP ->
            inDijkstraFormat nodePP
                `shouldBe` capabilitiesWith (buildsIn ApiDijkstra) False
        inDijkstraFormat inConway
            `shouldBe` capabilitiesWith (buildsIn ApiDijkstra) True
        forM_ [dijkstraPP, dearerDijkstraPP] $ \pp ->
            inDijkstraFormat (inDijkstra pp)
                `shouldBe` capabilitiesWith (buildsIn ApiDijkstra) False

    it "leaves the answer out only for an era whose parameters decide it"
        $ do
            let undecided format =
                    filter
                        (W.buildInEraDependsOnPParams format)
                        Read.knownEras
                builds format =
                    map
                        (isRight . W.pparamsForTxWriteInNodeEra format)
                        [inDijkstra dijkstraPP, inDijkstra dearerDijkstraPP]
            undecided W.TxWriteConwayOnDijkstra
                `shouldBe` [Read.EraValue Read.Dijkstra]
            builds W.TxWriteConwayOnDijkstra `shouldBe` [True, False]
            undecided W.TxWriteInNodeEra `shouldBe` []
            builds W.TxWriteInNodeEra `shouldBe` [True, True]

    it "reports that the wallet applies the DRep rule where it checks it"
        $ forM_ [minBound .. maxBound]
        $ \format -> do
            let nodes =
                    [ inMary
                    , inConwayAt (natVersion @9)
                    , inConwayAt (natVersion @10)
                    , inConwayAt (natVersion @12)
                    , inDijkstra $ atVersion (natVersion @12) dijkstraPP
                    ]
                reported =
                    walletAppliesDrepRule
                        . features
                        . toApiWalletCapabilities format
                checks nodePP =
                    either
                        (const False)
                        (W.withdrawalChecksVote (Read.getEra nodePP) . buildVersion)
                        (W.pparamsForTxWriteInNodeEra format nodePP)
            map reported nodes `shouldBe` [False, False, True, True, False]
            map reported nodes `shouldBe` map checks nodes

    it "reports for the node's era what the build path decides there"
        $ forM_ [minBound .. maxBound]
        $ \format -> do
            let built nodePP =
                    either
                        (const Nothing)
                        (Just . W.buildEraOf)
                        (W.pparamsForTxWriteInNodeEra format nodePP)
                reported entry =
                    entry . eras . toApiWalletCapabilities format
                expected = maybe noBuild (buildsIn . fromReadEra) . built
            reported mary inMary `shouldBe` expected inMary
            reported conway inConway `shouldBe` expected inConway
            forM_ [dijkstraPP, dearerDijkstraPP] $ \pp ->
                reported dijkstra (inDijkstra pp)
                    `shouldBe` expected (inDijkstra pp)
            -- Where the wallet builds, it builds in the era it reads the
            -- transaction back in, which is the era 'W.buildEraInNodeEra'
            -- gives without the parameters.
            forM_ [inConway, inDijkstra dijkstraPP] $ \nodePP -> do
                let writeEra = W.txWriteEra format (Read.getEra nodePP)
                built nodePP `shouldBe` Just writeEra
                W.buildEraInNodeEra format (Read.getEra nodePP)
                    `shouldBe` Just writeEra
            forM_ [inShelley, inMary, inBabbage] $ \nodePP -> do
                built nodePP `shouldBe` Nothing
                W.buildEraInNodeEra format (Read.getEra nodePP)
                    `shouldBe` Nothing

-- | The protocol version of the parameters the wallet builds with.
buildVersion :: Write.PParamsInAnyRecentEra -> ProtVer
buildVersion (Write.PParamsInAnyRecentEra _ pp) = pp ^. ppProtocolVersionL

-- | The report of a wallet that builds in Conway on a Conway node, with the
-- given answer for a Dijkstra node and the given DRep rule.
capabilitiesWith :: ApiEraBuild -> Bool -> ApiWalletCapabilities
capabilitiesWith dijkstraBuild drepRule =
    ApiWalletCapabilities
        { eras =
            ApiEraBuilds
                { byron = noBuild
                , shelley = noBuild
                , allegra = noBuild
                , mary = noBuild
                , alonzo = noBuild
                , babbage = noBuild
                , conway = buildsIn ApiConway
                , dijkstra = dijkstraBuild
                }
        , features =
            ApiWalletFeatures
                { withdrawalAmount = False
                , walletAppliesDrepRule = drepRule
                }
        }

buildsIn :: ApiEra -> ApiEraBuild
buildsIn era = ApiEraBuild{canBuild = Just True, buildEra = Just era}

undecidedIn :: ApiEra -> ApiEraBuild
undecidedIn era = ApiEraBuild{canBuild = Nothing, buildEra = Just era}

noBuild :: ApiEraBuild
noBuild = ApiEraBuild{canBuild = Just False, buildEra = Nothing}

errorHandlingSpec :: Spec
errorHandlingSpec = describe "liftHandler and toServerError" $ do
    let testWalletHandler
            :: IsServerError e
            => ExceptT e IO a
            -> IO (Either ServerError a)
        testWalletHandler = runHandler . liftHandler

    -- Check that an example error handled by the wallet API server produces a
    -- structured JSON error message response.
    it "ErrNoSuchWallet" $ do
        let handler :: ExceptT ErrNoSuchWallet IO ()
            handler = throwE $ ErrNoSuchWallet wid
            wid = unsafeFromText "0000000000000000000000000000000000000000"
        res <- testWalletHandler handler
        res `shouldSatisfy` isLeft
        let Left actualErr = res
        errHTTPCode actualErr `shouldBe` 404
        errReasonPhrase actualErr
            `shouldBe` "Not Found"
        BL.toStrict (errBody actualErr)
            `shouldSatisfy` (B8.isInfixOf "no_such_wallet")
        errHeaders actualErr
            `shouldBe` [("Content-Type", "application/json;charset=utf-8")]

    it "Unhandled exception" $ do
        pendingWith "TODO: ADP-641 catch all exceptions in application"
        let expectedErr =
                ServerError
                    { errHTTPCode = 500
                    , errReasonPhrase = "Internal Server Error"
                    , errBody =
                        mconcat
                            [ "{\"code\":\"internal_server_error\","
                            , "\"message\":\"Something went wrong\"}"
                            ]
                    , errHeaders =
                        [("Content-Type", "application/json;charset=utf-8")]
                    }

        runHandler (getNetworkClock (error "bomb") True)
            `shouldReturn` Left expectedErr

depositReturnedSpec :: Spec
depositReturnedSpec = describe "depositReturnedFromCertificates" $ do
    let
        walletAcct = FromKeyHash ""
        externalAcct = FromKeyHash "external"
        dummyPoolId = Pool.PoolId ""
        refundCert n =
            CertificateOfDelegation (Just (Coin n)) (CertDelegateNone walletAcct)
        externalRefundCert n =
            CertificateOfDelegation
                (Just (Coin n))
                (CertDelegateNone externalAcct)
        registrationCert n =
            CertificateOfDelegation
                (Just (Coin n))
                (CertVoteAndDelegate walletAcct Nothing Nothing)
        registrationAndDelegationCert n =
            CertificateOfDelegation
                (Just (Coin n))
                (CertVoteAndDelegate walletAcct (Just dummyPoolId) Nothing)
        ordinaryDelegationCert =
            CertificateOfDelegation
                Nothing
                (CertVoteAndDelegate walletAcct (Just dummyPoolId) Nothing)
        poolCert =
            CertificateOfPool
                $ Retirement
                $ PoolRetirementCertificate dummyPoolId (Epoch.EpochNo 0)
        governanceCert = CertificateOther RegDRep

    it "absent CBOR contributes 0" $ do
        depositReturnedFromCertificates (Just walletAcct) Nothing `shouldBe` 0

    it "empty certificate lists contribute 0" $ do
        depositReturnedFromCertificates (Just walletAcct) (Just [])
            `shouldBe` 0

    it "one explicit own deregistration refund contributes its exact coin" $ do
        depositReturnedFromCertificates
            (Just walletAcct)
            (Just [refundCert 2_000_000])
            `shouldBe` 2_000_000

    it "deregistrations of external stake credentials contribute 0" $ do
        depositReturnedFromCertificates
            (Just walletAcct)
            (Just [externalRefundCert 2_000_000])
            `shouldBe` 0

    it "an unknown wallet reward account claims no refunds" $ do
        depositReturnedFromCertificates
            Nothing
            (Just [refundCert 2_000_000])
            `shouldBe` 0

    it "registration deposits with an explicit coin contribute 0" $ do
        depositReturnedFromCertificates
            (Just walletAcct)
            ( Just
                [ registrationCert 2_000_000
                , registrationAndDelegationCert 3_000_000
                ]
            )
            `shouldBe` 0

    it "legacy deregistration without an explicit refund contributes 0" $ do
        depositReturnedFromCertificates
            (Just walletAcct)
            ( Just
                [CertificateOfDelegation Nothing (CertDelegateNone walletAcct)]
            )
            `shouldBe` 0

    it
        "pool, governance, and ordinary delegation certificates contribute 0"
        $ do
            depositReturnedFromCertificates
                (Just walletAcct)
                (Just [poolCert, governanceCert, ordinaryDelegationCert])
                `shouldBe` 0

    it "multiple explicit own deregistration refunds sum exactly" $ do
        depositReturnedFromCertificates
            (Just walletAcct)
            ( Just
                [ refundCert 2_000_000
                , registrationCert 5_000_000
                , poolCert
                , externalRefundCert 3_000_000
                , refundCert 500_000
                , governanceCert
                , ordinaryDelegationCert
                , registrationAndDelegationCert 7_000_000
                ]
            )
            `shouldBe` 2_500_000

depositTakenSpec :: Spec
depositTakenSpec = describe "depositTakenByBody" $ do
    let
        ownId = Hash "own"
        otherId = Hash "other"
        account = FromKeyHash "account"
        input n = (TxIn (Hash "source") 0, Just (output n))
        output = TxOut (Address "address") . TokenBundle.fromCoin . Coin
        fee = Just (Coin 200_000)
        depositAt txLevel n = Map.singleton (txLevel, account) (Coin n)

    it "leaves out a direct deposit of a top-level transaction" $ do
        depositTakenByBody
            Outgoing
            ownId
            [input 100_000_000]
            mempty
            [output 79_800_000]
            fee
            (depositAt TopLevel 20_000_000)
            `shouldBe` 0

    it "leaves out a direct deposit that a withdrawal pays for" $ do
        depositTakenByBody
            Outgoing
            ownId
            [input 10_000_000]
            (Map.singleton account (Coin 20_200_000))
            [output 10_000_000]
            fee
            (depositAt TopLevel 20_000_000)
            `shouldBe` 0

    it "keeps a registration deposit next to a direct deposit" $ do
        depositTakenByBody
            Outgoing
            ownId
            [input 100_000_000]
            mempty
            [output 77_800_000]
            fee
            (depositAt TopLevel 20_000_000)
            `shouldBe` 2_000_000

    it "leaves out a direct deposit in the sub-transaction's own entry" $ do
        depositTakenByBody
            Outgoing
            ownId
            [input 30_000_000]
            mempty
            [output 25_000_000]
            (Just (Coin 0))
            (depositAt (SubTxLevel ownId) 5_000_000)
            `shouldBe` 0

    it "counts what a top-level body provides for a sub-transaction" $ do
        depositTakenByBody
            Outgoing
            ownId
            [input 100_000_000]
            mempty
            [output 89_800_000]
            fee
            (depositAt (SubTxLevel otherId) 10_000_000)
            `shouldBe` 10_000_000

    it "is the registration deposit when there are no direct deposits" $ do
        depositTakenByBody
            Outgoing
            ownId
            [input 100_000_000]
            mempty
            [output 97_800_000]
            fee
            mempty
            `shouldBe` 2_000_000

    it "is 0 when the known inputs do not cover the outputs" $ do
        depositTakenByBody
            Outgoing
            ownId
            [input 1_000_000]
            mempty
            [output 97_800_000]
            fee
            mempty
            `shouldBe` 0

    it "is 0 for an incoming transaction" $ do
        depositTakenByBody
            Incoming
            ownId
            [input 100_000_000]
            mempty
            [output 50_000_000]
            fee
            (depositAt TopLevel 20_000_000)
            `shouldBe` 0

directDepositSpec :: Spec
directDepositSpec = describe "mkApiDirectDeposit" $ do
    let
        ourAccount = FromKeyHash "account"
        subTxId = Hash "sub-transaction"
        deposit ourAcct txLevel acct =
            mkApiDirectDeposit
                @('Testnet 0)
                ourAcct
                ((txLevel, acct), Coin 5_000_000)
        expected acct isOurs apiLevel =
            ApiDirectDeposit
                { stakeAddress = ApiRewardAccount acct
                , amount = ApiAmount.fromCoin (Coin 5_000_000)
                , ours = isOurs
                , level = apiLevel
                }

    it "marks a deposit into the wallet's account as ours" $ do
        deposit (Just ourAccount) TopLevel ourAccount
            `shouldBe` expected ourAccount True ApiTopLevel

    it "names the sub-transaction that declares a deposit" $ do
        deposit (Just ourAccount) (SubTxLevel subTxId) ourAccount
            `shouldBe` expected
                ourAccount
                True
                (ApiSubTxLevel (ApiT subTxId))

    it "does not mark a deposit into another account" $ do
        let other = FromKeyHash "other"
        deposit (Just ourAccount) TopLevel other
            `shouldBe` expected other False ApiTopLevel

    it "does not mark a script account with the same hash" $ do
        let script = FromScriptHash "account"
        deposit (Just ourAccount) TopLevel script
            `shouldBe` expected script False ApiTopLevel

    it "marks nothing for a wallet without a reward account" $ do
        deposit Nothing TopLevel ourAccount
            `shouldBe` expected ourAccount False ApiTopLevel
