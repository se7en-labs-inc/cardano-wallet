{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE Rank2Types #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE TypeSynonymInstances #-}

-- |
-- Copyright: © 2023 IOHK
-- License: Apache-2.0
--
-- Small library for database migrations.
-- Features: Typed versions, version checks, and backups.
module Cardano.Wallet.DB.Migration
    ( -- * Build migrations
      Migration
    , VersionT
    , mkMigration
    , mkMigrationTo
    , hoistMigration

      -- * Run migrations
    , Version (..)
    , getTargetVersion
    , MigrationInterface (..)
    , runMigrations
    , checkVersion
    , ErrWrongVersion (..)
    ) where

import Control.Category
    ( Category (..)
    )
import Control.Exception
    ( Exception
    )
import Control.Monad
    ( forM_
    )
import Control.Monad.Class.MonadThrow
    ( MonadThrow (throwIO)
    )
import Control.Monad.Reader
    ( ReaderT (runReaderT)
    )
import Data.List
    ( intersperse
    )
import Data.Proxy
    ( Proxy (..)
    )
import Fmt
    ( Buildable (..)
    )
import GHC.Natural
    ( Natural
    )
import GHC.TypeNats
    ( KnownNat
    , Nat
    , natVal
    , type (+)
    )
import Prelude hiding
    ( (.)
    )

--------------------------------------------------------------------------------
-------  public ----------------------------------------------------------------
--------------------------------------------------------------------------------

-- | A version number at type level.
type VersionT = Nat

-- | A version number at value level.
newtype Version = Version Natural
    deriving newtype (Show, Eq, Enum, Num, Ord)

instance Buildable Version where
    build = build . show

-- | A migration path between two database versions.
--
-- This path contains the migration steps that lead from version @from@ to
-- version @to@, in order. Each step starts at the version where the previous
-- one ends. A step may span several versions; the versions in between are not
-- part of the path.
newtype Migration m (from :: VersionT) (to :: VersionT) = Migration [Step m]

-- | A single migration step, with the version it starts from and the version
-- it produces.
data Step m = Step
    { stepFrom :: Version
    , stepTo :: Version
    , stepAction :: m ()
    }

hoistMigration
    :: (forall x. m x -> n x)
    -> Migration m from to
    -> Migration n from to
hoistMigration f (Migration steps) =
    Migration [Step from to (f action) | Step from to action <- steps]

-- | A migration path between two consecutive versions.
mkMigration :: forall v m. KnownNat v => m () -> Migration m v (v + 1)
mkMigration action = Migration [Step from (from + 1) action]
  where
    from = Version $ natVal (Proxy :: Proxy v)

-- | A migration path that goes from one version to a later one in a single
-- step.
--
-- The database never has a version between the two, and 'checkVersion' does
-- not accept one that does.
mkMigrationTo
    :: forall from to m
     . (KnownNat from, KnownNat to)
    => m ()
    -> Migration m from to
mkMigrationTo action = Migration [Step from to action]
  where
    from = Version $ natVal (Proxy :: Proxy from)
    to = Version $ natVal (Proxy :: Proxy to)

instance Category (Migration m) where
    id = Migration []
    Migration s2 . Migration s1 = Migration (s1 <> s2)

-- | Target version of a 'Migration', on the value level.
getTargetVersion
    :: forall m vmin vtarget
     . KnownNat vtarget
    => Migration m vmin vtarget
    -> Version
getTargetVersion _ = Version $ natVal (Proxy :: Proxy vtarget)

-- | Functions to interact with the database.
data MigrationInterface m handle = MigrationInterface
    { backupDatabaseFile :: FilePath -> Version -> m ()
    -- ^ Back up the (closed) database file.
    -- The 'Version' argument can be used to find a new file path
    -- for the backup copy.
    , withDatabaseFile :: forall r. FilePath -> (handle -> m r) -> m r
    -- ^ Open a database file and close it after use or on exception.
    , getVersion :: handle -> m Version
    -- ^ Get the current version.
    , setVersion :: handle -> Version -> m ()
    -- ^ Set the current version.
    }

-- | Check that a database of the given version can be brought to the target
-- version of the migration path, or is there already.
--
-- A version that no step starts from and that is not the target is unknown:
-- the database was written by a wallet with other migrations, and its content
-- cannot be interpreted. This holds for a version above the target and for one
-- that a step passes over.
--
-- A version below the start of the path is not unknown, only too old for the
-- path. 'runMigrations' reports it.
checkVersion
    :: forall m vmin vtarget
     . (KnownNat vmin, KnownNat vtarget)
    => Migration m vmin vtarget
    -> Version
    -> Either ErrWrongVersion ()
checkVersion migration@(Migration steps) version
    | version < Version (natVal (Proxy :: Proxy vmin)) = Right ()
    | version `elem` supported = Right ()
    | otherwise = Left $ ErrUnknownVersion supported version
  where
    supported = map stepFrom steps <> [getTargetVersion migration]

-- | Migrate the given database file.
--
-- Throw 'ErrWrongVersion' if the version of the database file
-- is too old for the given migration path, and 'ErrUnknownVersion' if it is
-- not a version of the path.
runMigrations
    :: forall m vmin vtarget handle
     . (MonadThrow m, KnownNat vmin, KnownNat vtarget)
    => MigrationInterface m handle
    -- ^ Functions to interact with the database.
    -> FilePath
    -- ^ File path of database to run migrations on.
    -> Migration (ReaderT handle m) vmin vtarget
    -- ^ Migration path to run.
    --
    -- @vmin@ is the minimum version that a database can be
    -- migrated from.
    --
    -- @vtarget@ is the version to which the database is migrated.
    -> m ()
runMigrations interface filepath migration@(Migration steps) =
    forM_ steps
        $ runMigrationStep interface filepath (checkVersion migration)

-- | Error if the database version is not the expected one.
data ErrWrongVersion
    = -- | The version is older than the migration path.
      ErrWrongVersion
        { expectedVersion :: Version
        , actualVersion :: Version
        }
    | -- | The version is not part of the migration path.
      ErrUnknownVersion
        { supportedVersions :: [Version]
        , actualVersion :: Version
        }
    deriving (Show, Eq, Exception)

instance Buildable ErrWrongVersion where
    build (ErrWrongVersion expected actual) =
        "Expected database version "
            <> build expected
            <> ", but found "
            <> build actual
            <> "."
    build (ErrUnknownVersion supported actual) =
        "Database version "
            <> build actual
            <> " is not supported by this wallet. Supported versions: "
            <> mconcat (intersperse ", " $ map build supported)
            <> "."

--------------------------------------------------------------------------------
-------  internal --------------------------------------------------------------
--------------------------------------------------------------------------------

runMigrationStep
    :: MonadThrow m
    => MigrationInterface m handle
    -> FilePath
    -> (Version -> Either ErrWrongVersion ())
    -> Step (ReaderT handle m)
    -> m ()
runMigrationStep MigrationInterface{..} filepath check Step{..} = do
    actualVersion <- withDatabaseFile filepath getVersion
    either throwIO pure $ check actualVersion
    case actualVersion `compare` stepFrom of
        LT -> throwIO $ ErrWrongVersion stepFrom actualVersion
        GT -> skip
        EQ -> do
            backupDatabaseFile filepath actualVersion
            withDatabaseFile filepath $ \handle -> do
                runReaderT stepAction handle
                setVersion handle stepTo
  where
    skip = pure ()
