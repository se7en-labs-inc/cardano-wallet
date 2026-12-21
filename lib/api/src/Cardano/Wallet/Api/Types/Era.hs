{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}

-- |
-- Copyright:
--    © 2018-2023 IOHK
--    © 2023-2024 Cardano Foundation
-- License:
--    Apache-2.0
--
-- This module provides API types and functions relating to eras.
module Cardano.Wallet.Api.Types.Era
    ( ApiEra (..)
    , fromAnyCardanoEra
    , fromReadEra
    , toAnyCardanoEra
    , recentErasFor
    )
where

import Cardano.Api
    ( AnyCardanoEra (AnyCardanoEra)
    , CardanoEra (..)
    )
import Cardano.Wallet.Network
    ( TxWriteFormat
    , txWriteEra
    )
import Control.DeepSeq
    ( NFData
    )
import Data.Aeson
    ( FromJSON (parseJSON)
    , Options (constructorTagModifier)
    , ToJSON (toJSON)
    , camelTo2
    , genericParseJSON
    , genericToJSON
    )
import Data.Data
    ( Data
    )
import Data.Eq
    ( Eq
    )
import Data.Function
    ( ($)
    , (.)
    )
import Data.List
    ( drop
    )
import Data.Ord
    ( Ord
    )
import Data.Set
    ( Set
    )
import GHC.Generics
    ( Generic
    )
import Text.Show
    ( Show
    )
import Prelude
    ( Bounded
    , Enum
    )

import qualified Cardano.Balance.Tx.Eras as Write
import qualified Cardano.Wallet.Read as Read
import qualified Data.Aeson as Aeson
import qualified Data.Set as Set

data ApiEra
    = ApiByron
    | ApiShelley
    | ApiAllegra
    | ApiMary
    | ApiAlonzo
    | ApiBabbage
    | ApiConway
    | ApiDijkstra
    deriving (Data, Show, Eq, Generic, Enum, Ord, Bounded)
    deriving anyclass (NFData)

instance FromJSON ApiEra where
    parseJSON =
        genericParseJSON
            $ Aeson.defaultOptions
                { constructorTagModifier = drop 4 . camelTo2 '_'
                }

instance ToJSON ApiEra where
    toJSON =
        genericToJSON
            $ Aeson.defaultOptions
                { constructorTagModifier = drop 4 . camelTo2 '_'
                }

fromReadEra :: Read.EraValue Read.Era -> ApiEra
fromReadEra (Read.EraValue era) = case era of
    Read.Byron -> ApiByron
    Read.Shelley -> ApiShelley
    Read.Allegra -> ApiAllegra
    Read.Mary -> ApiMary
    Read.Alonzo -> ApiAlonzo
    Read.Babbage -> ApiBabbage
    Read.Conway -> ApiConway
    Read.Dijkstra -> ApiDijkstra

fromAnyCardanoEra :: AnyCardanoEra -> ApiEra
fromAnyCardanoEra = \case
    AnyCardanoEra ByronEra -> ApiByron
    AnyCardanoEra ShelleyEra -> ApiShelley
    AnyCardanoEra AllegraEra -> ApiAllegra
    AnyCardanoEra MaryEra -> ApiMary
    AnyCardanoEra AlonzoEra -> ApiAlonzo
    AnyCardanoEra BabbageEra -> ApiBabbage
    AnyCardanoEra ConwayEra -> ApiConway
    AnyCardanoEra DijkstraEra -> ApiDijkstra

toAnyCardanoEra :: ApiEra -> AnyCardanoEra
toAnyCardanoEra = \case
    ApiByron -> AnyCardanoEra ByronEra
    ApiShelley -> AnyCardanoEra ShelleyEra
    ApiAllegra -> AnyCardanoEra AllegraEra
    ApiMary -> AnyCardanoEra MaryEra
    ApiAlonzo -> AnyCardanoEra AlonzoEra
    ApiBabbage -> AnyCardanoEra BabbageEra
    ApiConway -> AnyCardanoEra ConwayEra
    ApiDijkstra -> AnyCardanoEra DijkstraEra

-- | The eras in which this wallet builds transactions in the given format:
-- for each recent era of the node, the era 'txWriteEra' writes in. With
-- 'TxWriteConwayOnDijkstra' that is Conway alone, and with 'TxWriteInNodeEra'
-- it is Conway and Dijkstra.
recentErasFor :: TxWriteFormat -> Set ApiEra
recentErasFor format =
    Set.map
        (fromReadEra . txWriteEra format . toReadEra)
        Write.allRecentEras
  where
    toReadEra :: Write.AnyRecentEra -> Read.EraValue Read.Era
    toReadEra = \case
        Write.AnyRecentEra Write.RecentEraConway -> Read.EraValue Read.Conway
        Write.AnyRecentEra Write.RecentEraDijkstra -> Read.EraValue Read.Dijkstra
