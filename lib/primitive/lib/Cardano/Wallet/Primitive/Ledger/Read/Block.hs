{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DataKinds #-}

module Cardano.Wallet.Primitive.Ledger.Read.Block
    ( primitiveBlock
    , fromCardanoBlock
    )
where

import Cardano.Read.Ledger.Block.Txs
    ( getEraTransactions
    )
import Cardano.Read.Ledger.Tx.Certificates
    ( getEraCertificates
    )
import Cardano.Wallet.Primitive.Ledger.Read.Block.Header
    ( primitiveBlockHeader
    )
import Cardano.Wallet.Primitive.Ledger.Read.Tx
    ( getSubTransactions
    , getSubTxCertificates
    , primitiveSubTx
    , primitiveTx
    )
import Cardano.Wallet.Primitive.Ledger.Read.Tx.Features.Certificates
    ( getCertificates
    )
import Cardano.Wallet.Read
    ( Block
    , ConsensusBlock
    , IsEra
    , fromConsensusBlock
    )
import Cardano.Wallet.Read.Eras
    ( applyEraFun
    )
import Control.Category
    ( Category (..)
    )
import Control.Error
    ( partitionEithers
    )
import Prelude hiding
    ( id
    , (.)
    )

import qualified Cardano.Wallet.Primitive.Types.Block as W
import qualified Cardano.Wallet.Primitive.Types.Certificates as W
import qualified Cardano.Wallet.Primitive.Types.Hash as W
import qualified Cardano.Wallet.Primitive.Types.Tx as W

-- | Compute a wallet primitive  'W.Block' from a ledger 'Block'
primitiveBlock
    :: IsEra era
    => W.Hash "Genesis"
    -> Block era
    -> (W.Block, [W.PoolCertificate])
primitiveBlock hg = do
    header <- primitiveBlockHeader hg
    (transactions, certificates) <- unzip <$> getTxsAndCertificates
    let (delegations, pools) = pickWalletCertificates $ concat certificates
    pure
        ( W.Block header transactions delegations
        , pools
        )

-- | The transactions of a block with their certificates, in the order in
-- which the ledger applies them. The sub-transactions of a transaction come
-- before it, as the ledger applies them first.
getTxsAndCertificates
    :: IsEra era => Block era -> [(W.Tx, [W.Certificate])]
getTxsAndCertificates block = concatMap withSubTxs $ getEraTransactions block
  where
    withSubTxs tx =
        [ (primitiveSubTx sub, getCertificates (getSubTxCertificates sub))
        | sub <- getSubTransactions tx
        ]
            <> [(primitiveTx tx, getCertificates (getEraCertificates tx))]

pickWalletCertificates
    :: [W.Certificate]
    -> ([W.DelegationCertificate], [W.PoolCertificate])
pickWalletCertificates xs = partitionEithers $ do
    x <- xs
    case x of
        W.CertificateOfDelegation _ cert -> pure $ Left cert
        W.CertificateOfPool cert -> pure $ Right cert
        _otherCerts -> []

fromCardanoBlock
    :: W.Hash "Genesis"
    -> ConsensusBlock
    -> (W.Block, [W.PoolCertificate])
fromCardanoBlock gp = applyEraFun (primitiveBlock gp) . fromConsensusBlock
