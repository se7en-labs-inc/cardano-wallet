{-# LANGUAGE GADTs #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

module Cardano.Wallet.Delegation
    ( joinStakePoolDelegationAction
    , joinStakePoolActions
    , abstainOnJoin
    , guardJoin
    , guardQuit
    , guardVoting
    , repeatedVoteRefusal
    , quitStakePoolDelegationAction
    , joinDRepVotingAction
    , guardDRepRegistered
    , effectiveDelegationStatus
    , voteRequestFor
    , ledgerVoteRequestFor
    , DelegationRequest (..)
    , VoteRequest (..)
    ) where

import Cardano.Pool.Types
    ( PoolId (..)
    )
import Cardano.Wallet
    ( ErrCannotQuit (..)
    , ErrCannotVote (..)
    , ErrStakePoolDelegation (..)
    , PoolRetirementEpochInfo (..)
    , withdrawalVoteRuleInNodeEra
    )
import Cardano.Wallet.DB.Store.Delegations.Layer
    ( CurrentEpochSlotting
    )
import Cardano.Wallet.Primitive.Types
    ( IsDelegatingTo (..)
    , PoolLifeCycleStatus
    , WalletDelegation (..)
    )
import Cardano.Wallet.Primitive.Types.Coin
    ( Coin (..)
    )
import Cardano.Wallet.Primitive.Types.DRep
    ( DRep (..)
    , VoteDelegation (..)
    )
import Cardano.Wallet.Transaction
    ( ErrCannotJoin (..)
    , Withdrawal (..)
    )
import Control.Error
    ( lastMay
    )
import Control.Monad
    ( forM_
    , when
    )
import Data.Bifunctor
    ( first
    , second
    )
import Data.Generics.Internal.VL.Lens
    ( view
    , (^.)
    )
import Data.Maybe
    ( fromJust
    , isJust
    , isNothing
    )
import Data.Set
    ( Set
    )
import Prelude

import qualified Cardano.Balance.Tx.Eras as Write
import qualified Cardano.Wallet.DB.Store.Delegations.Layer as Dlgs
import qualified Cardano.Wallet.DB.WalletState as WalletState
import qualified Cardano.Wallet.Primitive.Types as W
import qualified Cardano.Wallet.Read as Read
import qualified Cardano.Wallet.Transaction as Tx
import qualified Data.Set as Set

-- | The data type that represents client's delegation request.
-- Stake key registration is made implicit by design:
-- the library figures out if stake key needs to be registered first
-- so that clients don't have to worry about this concern.
data DelegationRequest
    = -- | Delegate to a pool using the default staking key (derivation index 0),
      -- registering the stake key if needed.
      Join PoolId
    | -- | Stop delegating if the wallet is delegating.
      Quit
    deriving (Eq, Show)

data VoteRequest
    = NotVotedYet
    | VotedSameAsBefore
    | VotedDifferently
    | NotVotedThisTime
    deriving (Eq, Show)

{-----------------------------------------------------------------------------
    Join stake pool
------------------------------------------------------------------------------}

-- | The delegation action of a join, and the vote that goes with it.
--
-- On a Conway node a join also delegates the vote to Abstain when the wallet
-- holds no vote delegation, because the Conway ledger refuses a withdrawal
-- from a reward account that holds none. The Dijkstra ledger has no such rule,
-- so on a Dijkstra node a join delegates only the stake and leaves the vote as
-- it is. The era the wallet writes the transaction in makes no difference.
joinStakePoolDelegationAction
    :: Read.EraValue Read.Era
    -- ^ The era the node is in.
    -> WalletState.WalletState s
    -> CurrentEpochSlotting
    -> Set PoolId
    -> PoolId
    -> PoolLifeCycleStatus
    -> VoteRequest
    -> Either
        ErrStakePoolDelegation
        (Tx.DelegationAction, Maybe Tx.VotingAction)
joinStakePoolDelegationAction
    nodeEra
    wallet
    currentEpochSlotting
    knownPools
    poolId
    poolStatus
    votingRequest =
        first ErrStakePoolJoin
            $ joinStakePoolActions
                nodeEra
                stakeKeyIsRegistered
                delegation
                knownPools
                poolId
                retirementInfo
                votingRequest
      where
        stakeKeyIsRegistered =
            Dlgs.isStakeKeyRegistered
                $ WalletState.delegations wallet
        delegation =
            Dlgs.readDelegation currentEpochSlotting
                $ WalletState.delegations wallet
        retirementInfo =
            PoolRetirementEpochInfo (currentEpochSlotting ^. #currentEpoch)
                . view #retirementEpoch
                <$> W.getPoolRetirementCertificate poolStatus

-- | The delegation certificate and the vote delegation of a join, or why
-- the join is refused.
--
-- 'guardJoin' decides whether the join is refused and 'abstainOnJoin' the vote
-- delegation it adds, both from the era the node is in.
joinStakePoolActions
    :: Read.EraValue Read.Era
    -- ^ The era the node is in.
    -> Bool
    -- ^ Whether the stake key is registered.
    -> WalletDelegation
    -> Set PoolId
    -> PoolId
    -> Maybe PoolRetirementEpochInfo
    -> VoteRequest
    -> Either ErrCannotJoin (Tx.DelegationAction, Maybe Tx.VotingAction)
joinStakePoolActions
    nodeEra
    stakeKeyIsRegistered
    delegation
    knownPools
    poolId
    retirementInfo
    votingRequest = do
        guardJoin
            nodeEra
            knownPools
            delegation
            poolId
            retirementInfo
            votingRequest
        pure
            ( if stakeKeyIsRegistered
                then Tx.Join poolId
                else Tx.JoinRegisteringKey poolId
            , abstainOnJoin nodeEra stakeKeyIsRegistered votingRequest
            )

-- | The vote delegation that a join adds for a request that names none,
-- given the era the node is in: Abstain where the ledger rules of that era
-- refuse a withdrawal without a vote delegation
-- ('withdrawalVoteRuleInNodeEra'), so that later withdrawals pass, unless the
-- wallet already votes; nothing in any other era.
abstainOnJoin
    :: Read.EraValue Read.Era
    -- ^ The era the node is in.
    -> Bool
    -- ^ Whether the stake key is registered.
    -> VoteRequest
    -> Maybe Tx.VotingAction
abstainOnJoin nodeEra stakeKeyIsRegistered votingRequest
    | not (withdrawalVoteRuleInNodeEra nodeEra) = Nothing
    | not stakeKeyIsRegistered = Just $ Tx.VoteRegisteringKey Abstain
    | votingRequest /= NotVotedThisTime = Just $ Tx.Vote Abstain
    | otherwise = Nothing

-- | Refuse a join that the ledger would refuse or that would change nothing.
--
-- A join of the pool the wallet already delegates to changes something only
-- when it comes with a vote delegation that is new. A request that names no
-- vote ('NotVotedYet') is therefore allowed only where 'abstainOnJoin' adds
-- Abstain to it, which is where the ledger rules of the era the node is in
-- refuse a withdrawal without a vote delegation
-- ('withdrawalVoteRuleInNodeEra'). Anywhere else the join would pay a fee for
-- a certificate that changes nothing.
guardJoin
    :: Read.EraValue Read.Era
    -- ^ The era the node is in.
    -> Set PoolId
    -> WalletDelegation
    -> PoolId
    -> Maybe PoolRetirementEpochInfo
    -> VoteRequest
    -> Either ErrCannotJoin ()
guardJoin nodeEra knownPools delegation pid mRetirementEpochInfo votingRequest = do
    when (pid `Set.notMember` knownPools)
        $ Left (ErrNoSuchPool pid)

    forM_ mRetirementEpochInfo $ \info ->
        when (currentEpoch info >= retirementEpoch info)
            $ Left (ErrNoSuchPool pid)

    when ((null next) && isDelegatingTo (== pid) active) rejoinVerdict

    when
        (not (null next) && isDelegatingTo (== pid) (last next))
        rejoinVerdict
  where
    WalletDelegation{active, next} = delegation
    rejoinVerdict = case votingRequest of
        NotVotedYet
            | withdrawalVoteRuleInNodeEra nodeEra -> pure ()
            | otherwise -> Left (ErrAlreadyDelegating pid)
        NotVotedThisTime -> Left (ErrAlreadyDelegating pid)
        VotedSameAsBefore -> Left (ErrAlreadyDelegatingVoting pid)
        VotedDifferently -> pure ()

{-----------------------------------------------------------------------------
    Quit stake pool
------------------------------------------------------------------------------}

-- | Given the state of the wallet,
-- return a 'DelegationAction' for quitting the current stake pool.
quitStakePoolDelegationAction
    :: forall s
     . ()
    => WalletState.WalletState s
    -> Coin
    -- ^ Reward balance of the wallet
    -> CurrentEpochSlotting
    -> Withdrawal
    -> Either ErrStakePoolDelegation Tx.DelegationAction
quitStakePoolDelegationAction wallet rewards currentEpochSlotting withdrawal =
    case guardQuit delegation withdrawal rewards voting of
        Left e -> Left $ ErrStakePoolQuit e
        Right () -> Right Tx.Quit
  where
    voting =
        isJust
            $ Dlgs.getVoting
            $ WalletState.delegations wallet
    delegation =
        Dlgs.readDelegation currentEpochSlotting
            $ WalletState.delegations wallet

guardQuit
    :: WalletDelegation
    -> Withdrawal
    -> Coin
    -> Bool
    -> Either ErrCannotQuit ()
guardQuit WalletDelegation{active, next} wdrl rewards voting = do
    let last_ = maybe active (view #status) $ lastMay next
    let anyone _ = True
    when (not (isDelegatingTo anyone last_) && not voting)
        $ Left ErrNotDelegatingOrAboutTo
    case wdrl of
        WithdrawalSelf{} -> Right ()
        _
            | rewards == Coin 0 -> Right ()
            | otherwise -> Left $ ErrNonNullRewards rewards

guardVoting
    :: Maybe DelegationRequest
    -> Maybe (Bool, DRep)
    -> Either ErrCannotVote ()
guardVoting optionalDelegationAction votingSameAgainM = do
    when
        ( isNothing optionalDelegationAction
            && (fst <$> votingSameAgainM) == Just True
        )
        $ Left
        $ ErrAlreadyVoted
        $ snd (fromJust votingSameAgainM)

-- | The refusal of a vote that repeats the vote delegation in force, in the
-- era the transaction is built in. Conway answers with 'ErrWrongEra', the
-- error its API clients receive for a repeated vote; Dijkstra answers with
-- 'ErrAlreadyVoted' and the repeated target.
repeatedVoteRefusal :: Write.RecentEra era -> DRep -> ErrCannotVote
repeatedVoteRefusal era target = case era of
    Write.RecentEraConway -> ErrWrongEra
    Write.RecentEraDijkstra -> ErrAlreadyVoted target

-- | Last scheduled 'next' status when present, otherwise 'active'.
effectiveDelegationStatus
    :: W.WalletDelegation
    -> W.WalletDelegationStatus
effectiveDelegationStatus (W.WalletDelegation current coming) =
    maybe current (view #status) (lastMay coming)

-- | Duplicate-vote classification from 'effectiveDelegationStatus'.
voteRequestFor
    :: DRep
    -> W.WalletDelegation
    -> VoteRequest
voteRequestFor target dlg =
    if drepMatches (effectiveDelegationStatus dlg)
        then VotedSameAsBefore
        else VotedDifferently
  where
    drepMatches status = case status of
        W.Voting drep -> drep == target
        W.DelegatingVoting _ drep -> drep == target
        _ -> False

-- | Duplicate-vote classification from the vote delegation that the ledger
-- holds, when it has been read, and otherwise from 'voteRequestFor'.
--
-- A known ledger value decides alone: the request repeats the delegation in
-- force exactly when the ledger holds a delegation to the target, whatever
-- the wallet's history records.
ledgerVoteRequestFor
    :: DRep
    -> Maybe VoteDelegation
    -- ^ The vote delegation that the ledger holds, if it has been read.
    -> W.WalletDelegation
    -> VoteRequest
ledgerVoteRequestFor target ledger dlg = case ledger of
    Just (VoteDelegatedTo drep)
        | drep == target -> VotedSameAsBefore
        | otherwise -> VotedDifferently
    Just VoteNotDelegated -> VotedDifferently
    Nothing -> voteRequestFor target dlg

-- | Refuse a vote delegation to a DRep credential that the ledger does not
-- hold as registered, which the ledger refuses from protocol version 10.
--
-- 'Abstain' and 'NoConfidence' need no registration, and nothing is refused
-- in the Conway bootstrap phase or without an answer about the registration.
guardDRepRegistered
    :: Bool
    -- ^ Whether the protocol version is in the Conway bootstrap phase.
    -> DRep
    -> Maybe Bool
    -- ^ Whether the ledger holds the target as registered, if known.
    -> Either ErrCannotVote ()
guardDRepRegistered bootstrap target registered = case target of
    FromDRepID drep
        | not bootstrap && registered == Just False ->
            Left $ ErrDRepNotRegistered drep
    _ -> Right ()

joinDRepVotingAction
    :: forall era
     . Write.IsRecentEra era
    => Write.RecentEra era
    -> DRep
    -> Maybe VoteDelegation
    -- ^ The vote delegation that the ledger holds, if it has been read.
    -> W.WalletDelegation
    -> Bool
    -> Either ErrCannotVote Tx.VotingAction
joinDRepVotingAction era targetDRep ledger dlg stakeKeyIsRegistered = do
    when (ledgerVoteRequestFor targetDRep ledger dlg == VotedSameAsBefore)
        $ Left
        $ ErrAlreadyVoted targetDRep
    second (const votingAction) $ guardEraHasVoteDelegation era
  where
    -- Both recent eras delegate a vote with the Conway delegation
    -- certificate, which Dijkstra keeps.
    guardEraHasVoteDelegation
        :: Write.IsRecentEra era
        => Write.RecentEra era
        -> Either ErrCannotVote ()
    guardEraHasVoteDelegation Write.RecentEraConway =
        Right ()
    guardEraHasVoteDelegation Write.RecentEraDijkstra =
        Right ()

    votingAction =
        if stakeKeyIsRegistered
            then Tx.Vote targetDRep
            else Tx.VoteRegisteringKey targetDRep
