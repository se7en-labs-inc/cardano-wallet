{-# LANGUAGE DataKinds #-}

-- | Migration from version 5 to version 8 of the database schema, which adds
-- the table of the direct deposits that transactions declare.
module Cardano.Wallet.DB.Store.Transactions.Migrations.V8.Migration
    ( migrateDirectDeposits
    ) where

import Cardano.DB.Sqlite
    ( ReadDBHandle
    , dbConn
    )
import Cardano.Wallet.DB.Migration
    ( Migration
    , mkMigrationTo
    )
import Control.Monad.Reader
    ( ReaderT (..)
    )
import Data.Text
    ( Text
    )
import Prelude

import qualified Database.Sqlite as Sqlite

-- | Create the @tx_direct_deposit@ table.
--
-- An existing wallet database is opened without the automatic schema
-- migration that creates the tables of a new one, so the table has to be
-- created here. SQLite keeps the statement's text, which is compared with
-- the one the schema definition produces, so the two have to agree down to
-- the spaces.
-- It does nothing if the table exists, so that the step can be run again
-- if it was interrupted before the schema version was updated. Until then the
-- version is still 5.
migrateDirectDeposits :: Migration (ReadDBHandle IO) 5 8
migrateDirectDeposits =
    mkMigrationTo $ ReaderT $ createDirectDepositTable . dbConn

createDirectDepositTable :: Sqlite.Connection -> IO ()
createDirectDepositTable conn = do
    query <- Sqlite.prepare conn createTable
    _ <- Sqlite.step query
    Sqlite.finalize query

createTable :: Text
createTable =
    "CREATE TABLE IF NOT EXISTS \"tx_direct_deposit\"\
    \(\"tx_id\" VARCHAR NOT NULL\
    \,\"level\" VARCHAR NOT NULL\
    \,\"account\" VARCHAR NOT NULL\
    \,\"amount\" INTEGER NOT NULL\
    \, PRIMARY KEY (\"tx_id\",\"level\",\"account\"));"
