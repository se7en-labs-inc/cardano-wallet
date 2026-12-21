{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Rank2Types #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Cardano.Wallet.Network
    ( -- * Interface
      NetworkLayer (..)

      -- * Errors
    , ErrPostTx (..)
    , ErrFetchBlock (..)

      -- * Transaction format
    , TxWriteFormat (..)
    , txWriteFormatVariable
    , parseTxWriteFormat
    , txWriteFormatFromEnv
    , readTxWriteFormat
    , txWriteEra
    , sealedTxForPosting

      -- * Chain following
    , ChainFollower (..)
    , mapChainFollower
    , ChainFollowLog (..)
    , ChainSyncLog (..)
    , mapChainSyncLog
    , withFollowStatsMonitoring

      -- * Logging (for testing)
    , FollowStats (..)
    , Rearview (..)
    , emptyStats
    , updateStats
    ) where

import Cardano.Balance.Tx.Eras
    ( MaybeInRecentEra
    )
import Cardano.Read.Ledger.Tx.ScriptValidity
    ( getEraScriptValidity
    )
import Cardano.Slotting.Slot
    ( SlotNo (..)
    )
import Cardano.Wallet.Network.Checkpoints.Policy
    ( CheckpointPolicy
    )
import Cardano.Wallet.Network.Logging
    ( ChainFollowLog (..)
    , ChainSyncLog (..)
    , FollowStats (..)
    , Rearview (..)
    , emptyStats
    , mapChainSyncLog
    , updateStats
    , withFollowStatsMonitoring
    )
import Cardano.Wallet.Primitive.Ledger.Read.Tx.Features.ScriptValidity
    ( getScriptValidity
    )
import Cardano.Wallet.Primitive.Slotting
    ( PastHorizonException
    , TimeInterpreter
    )
import Cardano.Wallet.Primitive.SyncProgress
    ( SyncProgress (..)
    )
import Cardano.Wallet.Primitive.Types.Coin
    ( Coin
    )
import Cardano.Wallet.Primitive.Types.DRep
    ( DRepID
    , DRepRegistration
    , VoteDelegation
    )
import Cardano.Wallet.Primitive.Types.ProtocolParameters
    ( ProtocolParameters
    )
import Cardano.Wallet.Primitive.Types.RewardAccount
    ( RewardAccount (..)
    )
import Cardano.Wallet.Primitive.Types.SlottingParameters
    ( SlottingParameters
    )
import Cardano.Wallet.Primitive.Types.StakePoolSummary
    ( StakePoolsSummary
    )
import Cardano.Wallet.Primitive.Types.Tx.SealedTx
    ( SealedTx
    , sealedTxFromBytes'
    , serialisedTx
    , unsafeReadTx
    )
import Cardano.Wallet.Primitive.Types.Tx.Tx
    ( TxScriptValidity (..)
    )
import Control.Exception
    ( throwIO
    )
import Control.Monad.Trans.Except
    ( ExceptT (..)
    )
import Control.Tracer
    ( Tracer
    )
import Data.List.NonEmpty
    ( NonEmpty (..)
    )
import Data.Map
    ( Map
    )
import Data.Set
    ( Set
    )
import Data.Text
    ( Text
    )
import Data.Text.Class
    ( ToText (..)
    )
import GHC.Generics
    ( Generic
    )
import System.Environment
    ( lookupEnv
    )
import Prelude

import qualified Cardano.Balance.Tx.Tx as Write
import qualified Cardano.Wallet.Read as Read
import qualified Data.Text as T

{-----------------------------------------------------------------------------
    NetworkLayer
------------------------------------------------------------------------------}

-- | Interface for network capabilities.
data NetworkLayer m block = NetworkLayer
    { chainSync
        :: Tracer IO ChainFollowLog
        -> ChainFollower m Read.ChainPoint Read.ChainTip (NonEmpty block)
        -> m ()
    -- ^ Connect to the node and run the ChainSync protocol.
    -- The callbacks provided in the 'ChainFollower' argument
    -- are used to handle intersection finding,
    -- the arrival of new blocks, and rollbacks.
    , fetchNextBlock
        :: Read.ChainPoint
        -> m (Either ErrFetchBlock block)
    -- ^ Connect to the node,
    -- try to retrieve the block at a given 'ChainPoint',
    -- and close the connection again.
    , currentNodeTip
        :: m Read.ChainTip
    -- ^ Get the current tip from the chain producer
    , currentNodeEra
        :: m (Read.EraValue Read.Era)
    -- ^ Get the era the node is currently in.
    , currentPParams
        :: m (Read.EraValue Read.PParams)
    -- ^ Get the last known protocol parameters. In principle, these can
    -- only change once per epoch.
    , currentProtocolParameters
        :: m ProtocolParameters
    -- ^ Get the last known protocol parameters. In principle, these can
    -- only change once per epoch.
    , currentSlottingParameters
        :: m SlottingParameters
    -- ^ Get the last known slotting parameters. In principle, these can
    -- only change once per era.
    , watchNodeTip
        :: (Read.ChainTip -> m ())
        -> m ()
    -- ^ Register a callback for when the node tip changes.
    -- This function should never finish, unless the callback throws an
    -- exception, which will be rethrown by this function.
    , postSealedTx
        :: SealedTx
        -> ExceptT ErrPostTx m ()
    -- ^ Broadcast a transaction to the chain producer (legacy types)
    , postTx
        :: forall era
         . Read.IsEra era
        => Read.Tx era
        -> ExceptT ErrPostTx m ()
    -- ^ Broadcast a transaction to the chain producer
    , listDReps
        :: m (Maybe [DRepRegistration])
    -- ^ Query all registered DReps with their voting power and status.
    -- Returns 'Nothing' when the connected node is running a pre-Conway era.
    , isDRepRegistered
        :: DRepID
        -> m (Maybe Bool)
    -- ^ Query whether the ledger holds a DRep as registered, with the DRep's
    -- credential only. Nothing is cached: every call queries the node.
    --
    -- A registered DRep past its expiry epoch is registered. Returns
    -- 'Nothing' when the connected node is running a pre-Conway era.
    , stakeDistribution
        :: Coin -- Stake to consider for rewards
        -> m StakePoolsSummary
    , getUTxOByTxIn
        :: Set Write.TxIn
        -> m (MaybeInRecentEra Write.UTxO)
    , getStakeDelegDeposits
        :: Set Write.StakeCredential
        -> m (Map Write.StakeCredential Write.Coin)
    , getCachedRewardAccountBalance
        :: RewardAccount
        -- Either reward account from key hash or script hash
        -> m Coin
    -- ^ Return the cached reward balance of an account.
    --
    -- If there is no cached value, it will return `Coin 0`, and add the
    -- account to the internal set of observed account, such that it will be
    -- fetched later.
    , watchRewardAccountBalance
        :: RewardAccount
        -> (Read.ChainTip -> Coin -> m ())
        -> m ()
    -- ^ Observe the cached reward balance of an account.
    --
    -- The cache that 'getCachedRewardAccountBalance' reads is refreshed from
    -- the ledger after each change of the node tip. The callback runs after
    -- a completed refresh, not necessarily after every one, when the cache
    -- holds a balance for the account. It receives the balance the cache
    -- holds then and the tip of a completed refresh at or before the one
    -- that fetched that balance, so the balance is never older than the tip
    -- it comes with. The account is added to the observed accounts, so the
    -- refresh after the next change of tip includes it.
    --
    -- This function should never finish, unless the callback throws an
    -- exception, which will be rethrown by this function.
    , getCachedVoteDelegation
        :: RewardAccount
        -> m (Maybe VoteDelegation)
    -- ^ Return the cached vote delegation of an account, which comes from
    -- the same read of the ledger as its cached reward balance.
    --
    -- Returns 'Nothing' if there is no cached value, or if the node was in
    -- an era before Conway at the last read. In the first case, it adds the
    -- account to the internal set of observed accounts, such that it will be
    -- fetched later.
    , fetchRewardAccountBalances
        :: Set RewardAccount
        -> m (Map RewardAccount Coin)
    -- ^ Fetch the reward account balance of a set of accounts without
    -- any caching.
    , timeInterpreter
        :: TimeInterpreter (ExceptT PastHorizonException m)
    , syncProgress
        :: SlotNo
        -> m (SyncProgress)
    -- ^ Compute the ratio between the provided 'SlotNo' and the slot
    -- corresponding to the current wall-clock time.
    --
    -- Unlike using 'Cardano.Wallet.Primitive.SyncProgress.syncProgress'
    -- after retrieving a 'timeInterpreter', this function will return
    -- 'NotResponding' rather than block in the edge case when the era
    -- history has not yet been fetched from the node on startup.
    }

instance Functor m => Functor (NetworkLayer m) where
    fmap f nl =
        nl
            { chainSync = \tr follower ->
                chainSync nl tr $ mapChainFollower id id id (fmap f) follower
            , fetchNextBlock =
                fmap (fmap f) . fetchNextBlock nl
            }

{-----------------------------------------------------------------------------
    ChainFollower
------------------------------------------------------------------------------}

-- | A collection of callbacks to use with the 'chainSync' function.
data ChainFollower m point tip blocks = ChainFollower
    { checkpointPolicy :: Integer -> CheckpointPolicy
    -- ^ The policy for creating and pruning checkpoints that
    -- is used by the 'ChainFollower'.
    -- The argument of this field is the @epochStability@.
    --
    -- Exposing this policy here enables any chain synchronizer
    -- which does not retrieve full blocks, such as 'lightSync',
    -- to specifically target those block heights at which
    -- the 'ChainFollower' intends to create checkpoints.
    , readChainPoints :: m [point]
    -- ^ Callback for reading the local tip. Used to negotiate the
    -- intersection with the node.
    --
    -- A response of [] is interpreted as `Origin` -- i.e. the chain will be
    -- served from genesis.
    , rollForward :: blocks -> tip -> m ()
    -- ^ Callback for rolling forward.
    --
    -- Implementors _may_ delete old checkpoints while rolling forward.
    , rollBackward :: point -> m point
    -- ^ Roll back to the requested slot, or further, and return the point
    -- actually rolled back to.
    --
    -- __Example 1:__
    --
    -- If the follower stores checkpoints for all blocks, we can always roll
    -- back to the requested point exactly.
    --
    -- @
    -- -- If
    -- knownSlots follower `shouldReturn` [0,1,2,3]
    -- let requested = SlotNo 2
    -- -- Then
    -- actual <- rollBackward follower requested
    -- knownSlots follower shouldReturn` [0,1,2]
    -- actual `shouldBe` SlotNo 2
    -- @
    --
    -- Note that the slotNos are unlikely to be consecutive in real life,
    -- but this doesn't matter, as ouroboros-network asks us to rollback to
    -- points, corresponding to blocks.
    --
    -- __Example 2:__
    --
    -- @
    -- -- If
    -- knownSlots follower `shouldReturn` [0,9,10]
    -- let requested = SlotNo 2
    -- -- Then
    -- actual <- rollBackward follower requested
    -- knownSlots follower shouldReturn` [0]
    -- actual `shouldBe` SlotNo 0
    -- @
    }

mapChainFollower
    :: Functor m
    => (point1 -> point2)
    -- ^ Covariant
    -> (point2 -> point1)
    -- ^ Contravariant
    -> (tip2 -> tip1)
    -- ^ Contravariant
    -> (blocks2 -> blocks1)
    -- ^ Contravariant
    -> ChainFollower m point1 tip1 blocks1
    -> ChainFollower m point2 tip2 blocks2
mapChainFollower fpoint12 fpoint21 ftip fblocks cf =
    ChainFollower
        { checkpointPolicy = checkpointPolicy cf
        , readChainPoints = map fpoint12 <$> readChainPoints cf
        , rollForward = \bs tip -> rollForward cf (fblocks bs) (ftip tip)
        , rollBackward = fmap fpoint12 . rollBackward cf . fpoint21
        }

{-------------------------------------------------------------------------------
    Errors
-------------------------------------------------------------------------------}

-- | Error while trying to send a transaction
data ErrPostTx
    = ErrPostTxValidationError Text
    | ErrPostTxMempoolFull
    | -- | The transaction is in an era the wallet does not post in with the
      -- given format.
      ErrPostTxEraUnsupported TxWriteFormat (Read.EraValue Read.Era)
    | -- | The bytes are not a transaction of the node's era, the era the
      -- wallet posts in with 'TxWriteInNodeEra'.
      ErrPostTxNotInNodeEra (Read.EraValue Read.Era)
    | -- | The transaction's @is_valid@ flag is false, which a Dijkstra node
      -- does not accept in a submitted transaction.
      ErrPostTxScriptInvalidInDijkstra
    deriving (Generic, Show, Eq)

instance ToText ErrPostTx where
    toText = \case
        ErrPostTxValidationError msg -> msg
        ErrPostTxMempoolFull ->
            "mempool was full and refused posted transaction"
        ErrPostTxEraUnsupported format (Read.EraValue unsupported) ->
            "Submitted transaction was in "
                <> T.pack (show unsupported)
                <> " era, which is not supported"
                <> case (format, unsupported) of
                    (TxWriteConwayOnDijkstra, Read.Dijkstra) ->
                        "; the wallet posts transactions in the Dijkstra"
                            <> " format only when "
                            <> T.pack txWriteFormatVariable
                            <> " is dijkstra"
                    _ -> ""
        ErrPostTxNotInNodeEra (Read.EraValue nodeEra) ->
            "The transaction cannot be read as a transaction of the "
                <> T.pack (show nodeEra)
                <> " era, the era of the node, so it was not posted."
        ErrPostTxScriptInvalidInDijkstra ->
            "The transaction's is_valid flag is false. A Dijkstra node"
                <> " accepts a submitted transaction only without the flag or"
                <> " with the flag true, so it was not posted."

{-------------------------------------------------------------------------------
    Transaction format
-------------------------------------------------------------------------------}

-- | The format the wallet writes transactions in when the node is in
-- Dijkstra.
data TxWriteFormat
    = -- | Write transactions in the node's era, so in the Dijkstra format on
      -- a Dijkstra node.
      TxWriteInNodeEra
    | -- | Write transactions in the Conway format, also on a Dijkstra node,
      -- which accepts a Conway transaction whose @is_valid@ flag is true.
      TxWriteConwayOnDijkstra
    deriving (Bounded, Enum, Eq, Show)

-- | The environment variable that selects the 'TxWriteFormat': @conway@ for
-- 'TxWriteConwayOnDijkstra', the default, or @dijkstra@ for
-- 'TxWriteInNodeEra'.
txWriteFormatVariable :: String
txWriteFormatVariable = "CARDANO_WALLET_DIJKSTRA_TX_FORMAT"

parseTxWriteFormat :: String -> Maybe TxWriteFormat
parseTxWriteFormat = \case
    "dijkstra" -> Just TxWriteInNodeEra
    "conway" -> Just TxWriteConwayOnDijkstra
    _ -> Nothing

-- | The 'TxWriteFormat' that a value of 'txWriteFormatVariable' selects.
--
-- An unset variable selects 'TxWriteConwayOnDijkstra', and so does an empty
-- value: assigning an empty value removes the variable on Windows, so an empty
-- value is unset on every platform. Any value other than @dijkstra@ or
-- @conway@ is refused, so that a misspelt setting does not silently select a
-- format.
txWriteFormatFromEnv :: Maybe String -> Either String TxWriteFormat
txWriteFormatFromEnv = \case
    Nothing -> Right TxWriteConwayOnDijkstra
    Just "" -> Right TxWriteConwayOnDijkstra
    Just value ->
        maybe (Left $ invalid value) Right (parseTxWriteFormat value)
  where
    invalid value =
        txWriteFormatVariable
            <> " must be \"dijkstra\" or \"conway\", not "
            <> show value

-- | Read the 'TxWriteFormat' from 'txWriteFormatVariable', as
-- 'txWriteFormatFromEnv' decides. A refused value is thrown as a user error.
readTxWriteFormat :: IO TxWriteFormat
readTxWriteFormat =
    lookupEnv txWriteFormatVariable
        >>= either (throwIO . userError) pure . txWriteFormatFromEnv

-- | The latest era in which the wallet reads back a transaction it has sealed,
-- given the node's era.
--
-- With 'TxWriteInNodeEra' that is the node's era, so on a Dijkstra node a
-- transaction is read back, signed, decoded and submitted as a Dijkstra
-- transaction.
--
-- With 'TxWriteConwayOnDijkstra' the wallet writes transactions in the Conway
-- format, also when the node is in Dijkstra. The Dijkstra decoder accepts
-- Conway's encoding, so with the node's era as the latest candidate a sealed
-- Conway transaction would be read back as a Dijkstra transaction, then
-- signed, decoded and submitted as one. Reading no later than Conway keeps it
-- a Conway transaction throughout.
txWriteEra
    :: TxWriteFormat -> Read.EraValue Read.Era -> Read.EraValue Read.Era
txWriteEra TxWriteInNodeEra era = era
txWriteEra TxWriteConwayOnDijkstra era = case era of
    Read.EraValue Read.Dijkstra -> Read.EraValue Read.Conway
    _ -> era

-- | The transaction the wallet posts to the node for a sealed transaction,
-- given the format and the node's era. Every transaction that the network
-- layer posts is chosen here, whether the wallet built it, a client
-- submitted its bytes or it was read back from the database for
-- resubmission.
--
-- With 'TxWriteConwayOnDijkstra' a transaction is posted in the era it is held
-- in, and a transaction held as Dijkstra, which only bytes Conway cannot
-- decode give, is refused, so that nothing is posted in the Dijkstra format.
--
-- With 'TxWriteInNodeEra' the bytes are read again with the node's era as the
-- latest. A transaction is then posted in the node's era whatever era it is
-- held in: 'sealedTxFromBytes' reads bytes that both Conway and Dijkstra
-- accept as Conway, and that is how transactions submitted as bytes and
-- transactions read back from the database are held. On a Dijkstra node a
-- transaction that the Dijkstra decoder refuses is not posted. Its
-- @is_valid@ flag may be false, which a Dijkstra mempool does not accept, or
-- it may hold something Dijkstra no longer has, such as a registration
-- certificate without a deposit.
sealedTxForPosting
    :: TxWriteFormat
    -> Read.EraValue Read.Era
    -- ^ The node's era.
    -> SealedTx
    -> Either ErrPostTx (Read.EraValue Read.Tx)
sealedTxForPosting format nodeEra sealed = case format of
    TxWriteConwayOnDijkstra -> case unsafeReadTx sealed of
        Read.EraValue (tx :: Read.Tx era) -> case Read.theEra @era of
            Read.Dijkstra ->
                Left
                    $ ErrPostTxEraUnsupported format (Read.EraValue Read.Dijkstra)
            _ -> Right (Read.EraValue tx)
    TxWriteInNodeEra ->
        case sealedTxFromBytes' nodeEra (serialisedTx sealed) of
            Left _ -> Left $ ErrPostTxNotInNodeEra nodeEra
            Right resealed -> case (nodeEra, unsafeReadTx resealed) of
                (Read.EraValue Read.Dijkstra, Read.EraValue (tx :: Read.Tx era)) ->
                    case Read.theEra @era of
                        Read.Dijkstra -> Right (Read.EraValue tx)
                        Read.Conway
                            | scriptInvalid tx ->
                                Left ErrPostTxScriptInvalidInDijkstra
                        _ -> Left $ ErrPostTxNotInNodeEra nodeEra
                (_, tx) -> Right tx
  where
    scriptInvalid :: Read.IsEra era => Read.Tx era -> Bool
    scriptInvalid tx =
        getScriptValidity (getEraScriptValidity tx) == Just TxScriptInvalid

-- | Error while trying to retrieve a block
newtype ErrFetchBlock = ErrNoBlockAt Read.ChainPoint
    deriving (Generic, Show, Eq)

instance ToText ErrFetchBlock where
    toText = \case
        ErrNoBlockAt pt ->
            "no block found at ChainPoint " <> T.pack (show pt)
