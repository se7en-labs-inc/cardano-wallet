{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedLabels #-}

module Cardano.Wallet.Api.Http.Server.Handlers.NetworkInformation
    ( getNetworkInformation
    , getNetworkInformationInFormat
    , toApiWalletCapabilities
    , makeApiBlockReferenceFromHeader
    , makeApiSlotReference
    , makeApiBlockReference
    )
where

import Cardano.Wallet.Api.Types
    ( ApiBlockInfo (..)
    , ApiBlockReference (..)
    , ApiNetworkInformation
    , ApiSlotId (..)
    , ApiSlotReference (..)
    , ApiT (..)
    , ApiWalletMode (..)
    )
import Cardano.Wallet.Network
    ( NetworkLayer (..)
    , timeInterpreter
    )
import Cardano.Wallet.Pools
    ( EpochInfo (..)
    )
import Cardano.Wallet.Primitive.NetworkId
    ( NetworkId (..)
    )
import Cardano.Wallet.Primitive.Slotting
    ( RelativeTime
    , TimeInterpreter
    , currentRelativeTime
    , hoistTimeInterpreter
    , interpretQuery
    , neverFails
    , ongoingSlotAt
    , slotToUTCTime
    , timeOfEpoch
    , toSlotId
    )
import Cardano.Wallet.Primitive.Types
    ( BlockHeader (..)
    , SlotId
    , SlotNo (..)
    )
import Cardano.Wallet.Primitive.Types.ProtocolMagic
    ( ProtocolMagic (..)
    , mainnetMagic
    )
import Control.Monad.IO.Class
    ( liftIO
    )
import Control.Monad.Trans.Maybe
    ( MaybeT (..)
    , exceptToMaybeT
    )
import Data.Generics.Internal.VL.Lens
    ( (^.)
    )
import Data.Generics.Labels
    (
    )
import Data.Maybe
    ( isJust
    )
import Data.Quantity
    ( Quantity (..)
    )
import Data.Word
    ( Word32
    )
import GHC.Stack
    ( HasCallStack
    )
import Numeric.Natural
    ( Natural
    )
import Servant.Server
    ( Handler (..)
    )
import Prelude

import qualified Cardano.Wallet as W
import qualified Cardano.Wallet.Api.Types as Api
import qualified Cardano.Wallet.Api.Types.Era as ApiEra
import qualified Cardano.Wallet.Read as Read

getNetworkInformation
    :: HasCallStack
    => NetworkId
    -> NetworkLayer IO block
    -> ApiWalletMode
    -> Handler ApiNetworkInformation
getNetworkInformation nid nl mode = do
    format <- liftIO W.readTxWriteFormat
    getNetworkInformationInFormat format nid nl mode

-- | What 'getNetworkInformation' answers, for a wallet that writes
-- transactions in the given format.
getNetworkInformationInFormat
    :: HasCallStack
    => W.TxWriteFormat
    -> NetworkId
    -> NetworkLayer IO block
    -> ApiWalletMode
    -> Handler ApiNetworkInformation
getNetworkInformationInFormat
    format
    nid
    NetworkLayer
        { syncProgress
        , currentNodeTip
        , currentNodeEra
        , currentPParams
        , timeInterpreter
        }
    mode = liftIO $ do
        now <- currentRelativeTime ti
        nodeTip <- currentNodeTip
        nodeEra <- currentNodeEra
        nodePP <- currentPParams
        apiNodeTip <-
            makeApiBlockReferenceFromTip
                (neverFails "node tip is within safe-zone" timeInterpreter)
                nodeTip
        nowInfo <- runMaybeT $ networkTipInfo now
        let pseudoSlot Read.GenesisTip = SlotNo 0
            pseudoSlot Read.BlockTip{slotNo} =
                SlotNo $ fromIntegral $ Read.unSlotNo slotNo
        progress <- syncProgress $ pseudoSlot nodeTip
        pure
            Api.ApiNetworkInformation
                { Api.syncProgress = ApiT progress
                , Api.nextEpoch = snd <$> nowInfo
                , Api.nodeTip = apiNodeTip
                , Api.networkTip = fst <$> nowInfo
                , Api.nodeEra = ApiEra.fromReadEra nodeEra
                , Api.networkInfo =
                    Api.ApiNetworkInfo
                        ( case nid of
                            NMainnet -> "mainnet"
                            NTestnet _ -> "testnet"
                        )
                        ( case nid of
                            NMainnet ->
                                fromIntegral
                                    $ getProtocolMagic mainnetMagic
                            NTestnet magic -> fromIntegral magic
                        )
                , Api.walletMode = mode
                , Api.walletCapabilities =
                    Just $ toApiWalletCapabilities format nodePP
                }
      where
        ti :: TimeInterpreter (MaybeT IO)
        ti = hoistTimeInterpreter exceptToMaybeT timeInterpreter

        -- (network tip, next epoch)
        -- May be unavailable if the node is still syncing.
        networkTipInfo
            :: RelativeTime -> MaybeT IO (ApiSlotReference, EpochInfo)
        networkTipInfo now = do
            networkTipSlot <- interpretQuery ti $ ongoingSlotAt now
            tip <- makeApiSlotReference ti networkTipSlot
            let curEpoch = tip ^. #slotId . #epochNumber . #getApiT
            (_, nextEpochStart) <- interpretQuery ti $ timeOfEpoch curEpoch
            let nextEpoch = EpochInfo (succ curEpoch) nextEpochStart
            return (tip, nextEpoch)

-- | What the wallet builds in each era a node can be in, given the format it
-- writes transactions in and the node's protocol parameters.
--
-- For the era the node is in, the answer is the build path's decision for the
-- node's parameters. For an era the node is not in and whose parameters
-- decide it ('W.buildInEraDependsOnPParams'), whether the wallet builds is
-- left out, with the format it builds in when it does. For every other era
-- it is 'W.buildEraInNodeEra', the answer for any parameters. So every answer
-- given holds whatever parameters the chain carries when it reaches the era,
-- also while the node is still syncing through earlier eras.
toApiWalletCapabilities
    :: W.TxWriteFormat
    -> Read.EraValue Read.PParams
    -> Api.ApiWalletCapabilities
toApiWalletCapabilities format nodePP =
    Api.ApiWalletCapabilities
        { Api.eras =
            Api.ApiEraBuilds
                { Api.byron = inEra $ Read.EraValue Read.Byron
                , Api.shelley = inEra $ Read.EraValue Read.Shelley
                , Api.allegra = inEra $ Read.EraValue Read.Allegra
                , Api.mary = inEra $ Read.EraValue Read.Mary
                , Api.alonzo = inEra $ Read.EraValue Read.Alonzo
                , Api.babbage = inEra $ Read.EraValue Read.Babbage
                , Api.conway = inEra $ Read.EraValue Read.Conway
                , Api.dijkstra = inEra $ Read.EraValue Read.Dijkstra
                }
        , Api.features =
            Api.ApiWalletFeatures
                { -- A withdrawal request withdraws the whole reward balance.
                  Api.withdrawalAmount = False
                , Api.walletAppliesDrepRule =
                    W.withdrawalChecksVoteOnNode format nodePP
                }
        }
  where
    inEra :: Read.EraValue Read.Era -> Api.ApiEraBuild
    inEra era
        | era == Read.getEra nodePP =
            decided
                $ either (const Nothing) (Just . W.buildEraOf)
                $ W.pparamsForTxWriteInNodeEra format nodePP
        | W.buildInEraDependsOnPParams format era =
            Api.ApiEraBuild
                { Api.canBuild = Nothing
                , Api.buildEra = ApiEra.fromReadEra <$> W.buildEraInNodeEra format era
                }
        | otherwise =
            decided $ W.buildEraInNodeEra format era

    decided :: Maybe (Read.EraValue Read.Era) -> Api.ApiEraBuild
    decided buildEra =
        Api.ApiEraBuild
            { Api.canBuild = Just (isJust buildEra)
            , Api.buildEra = ApiEra.fromReadEra <$> buildEra
            }

makeApiBlockReferenceFromHeader
    :: Monad m
    => TimeInterpreter m
    -> BlockHeader
    -> m ApiBlockReference
makeApiBlockReferenceFromHeader ti tip =
    makeApiBlockReference
        ti
        (tip ^. #slotNo)
        (natural $ tip ^. #blockHeight)

natural :: Quantity q Word32 -> Quantity q Natural
natural = Quantity . fromIntegral . getQuantity

makeApiSlotReference
    :: Monad m
    => TimeInterpreter m
    -> SlotNo
    -> m ApiSlotReference
makeApiSlotReference ti sl =
    ApiSlotReference (ApiT sl)
        <$> fmap apiSlotId (interpretQuery ti $ toSlotId sl)
        <*> interpretQuery ti (slotToUTCTime sl)

apiSlotId :: SlotId -> ApiSlotId
apiSlotId slotId =
    ApiSlotId
        (ApiT $ slotId ^. #epochNumber)
        (ApiT $ slotId ^. #slotNumber)

makeApiBlockReference
    :: Monad m
    => TimeInterpreter m
    -> SlotNo
    -> Quantity "block" Natural
    -> m ApiBlockReference
makeApiBlockReference ti sl height = do
    slotId <- interpretQuery ti (toSlotId sl)
    slotTime <- interpretQuery ti (slotToUTCTime sl)
    pure
        ApiBlockReference
            { absoluteSlotNumber = ApiT sl
            , slotId = apiSlotId slotId
            , time = slotTime
            , block = ApiBlockInfo{height}
            }

makeApiBlockReferenceFromTip
    :: Monad m
    => TimeInterpreter m
    -> Read.ChainTip
    -> m ApiBlockReference
makeApiBlockReferenceFromTip ti Read.GenesisTip =
    makeApiBlockReference ti 0 (Quantity 0)
makeApiBlockReferenceFromTip ti Read.BlockTip{slotNo, blockNo} =
    makeApiBlockReference
        ti
        (fromIntegral $ Read.unSlotNo slotNo)
        (Quantity $ fromIntegral $ Read.unBlockNo blockNo)
