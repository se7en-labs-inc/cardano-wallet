{-# LANGUAGE DataKinds #-}

module Cardano.Wallet.DB.Sqlite.Migration.New
    ( -- * Specific migrations
      newStyleMigrations
    , latestVersion
    , runNewStyleMigrations
    , refuseUnknownVersion

      -- * Operating on database
    , newMigrationInterface
    ) where

import Cardano.DB.Sqlite
    ( DBHandle (..)
    , DBLog
    , ReadDBHandle
    , withDBHandle
    , withReadOnlyConnection
    )
import Cardano.Wallet.DB.Migration
    ( Migration
    , MigrationInterface (..)
    , Version (..)
    , checkVersion
    , getTargetVersion
    , hoistMigration
    , runMigrations
    )
import Cardano.Wallet.DB.Sqlite.Migration.Old
    ( getSchemaVersion
    , lookupSchemaVersion
    , putSchemaVersion
    )
import Cardano.Wallet.DB.Store.Checkpoints.Migration
    ( migratePrologue
    )
import Control.Category
    ( (.)
    )
import Control.Exception
    ( throwIO
    )
import Control.Monad
    ( when
    )
import Control.Monad.Reader
    ( withReaderT
    )
import Control.Tracer
    ( Tracer
    )
import Database.Persist.Sqlite
    ( SqlPersistT
    )
import Database.Sqlite
    ( Connection
    )
import System.Directory
    ( copyFile
    , doesFileExist
    )
import Prelude hiding
    ( id
    , (.)
    )

import qualified Cardano.Wallet.DB.Sqlite.Migration.Old as Old
import qualified Cardano.Wallet.DB.Store.Delegations.Migrations.V3.Migration as V3
import qualified Cardano.Wallet.DB.Store.Delegations.Migrations.V5.Migration as V5
import qualified Cardano.Wallet.DB.Store.Transactions.Migrations.V8.Migration as V8

{-----------------------------------------------------------------------------
    Specific migrations
------------------------------------------------------------------------------}

-- | The versions of the wallet database and the steps between them.
--
-- Versions 6 and 7 belong to a released line of this wallet that stores
-- submissions in another way. No step here may start from them or produce
-- them, so a database at 5 goes to 8 directly.
newStyleMigrations :: Migration (ReadDBHandle IO) 2 8
newStyleMigrations =
    V8.migrateDirectDeposits
        . V5.migrateDelegations
        . migratePrologue
        . V3.migrateDelegations

latestVersion :: Version
latestVersion = getTargetVersion newStyleMigrations

runNewStyleMigrations :: Tracer IO DBLog -> FilePath -> IO ()
runNewStyleMigrations tr fp =
    runMigrations (newMigrationInterface tr) fp newStyleMigrations

-- | Throw 'ErrUnknownVersion' if the schema version of the database file is
-- not one that this wallet opens.
--
-- The file is only read, except that SQLite rolls back a transaction that was
-- interrupted in rollback-journal mode (see 'withReadOnlyConnection'). This
-- has to run before anything that opens the file for writing, because even
-- opening it can change it: the connection turns on the write-ahead log and
-- merges a log that is left over from a crash.
--
-- A file that does not exist or has no schema version passes.
refuseUnknownVersion :: Tracer IO DBLog -> FilePath -> IO ()
refuseUnknownVersion tr fp = do
    exists <- doesFileExist fp
    when exists $ do
        version <- withReadOnlyConnection tr fp lookupSchemaVersion
        mapM_
            (either throwIO pure . checkVersion newStyleMigrations)
            (oldToNewSchemaVersion <$> version)

_useSqlBackend
    :: Migration (SqlPersistT m) from to
    -> Migration (ReadDBHandle m) from to
_useSqlBackend = hoistMigration $ withReaderT dbBackend

{-----------------------------------------------------------------------------
    Migration Interface
------------------------------------------------------------------------------}

newMigrationInterface
    :: Tracer IO DBLog
    -> MigrationInterface IO DBHandle
newMigrationInterface tr =
    MigrationInterface
        { backupDatabaseFile = \fp v -> do
            let backupFile = fp <> ".v" <> show v <> ".bak"
            copyFile fp backupFile
        , withDatabaseFile = withDBHandle tr
        , getVersion = getVersionNew . dbConn
        , setVersion = setVersionNew . dbConn
        }

oldToNewSchemaVersion :: Old.SchemaVersion -> Version
oldToNewSchemaVersion (Old.SchemaVersion v) = Version v

newToOldSchemaVersion :: Version -> Old.SchemaVersion
newToOldSchemaVersion (Version v) = Old.SchemaVersion v

getVersionNew :: Connection -> IO Version
getVersionNew = fmap oldToNewSchemaVersion . getSchemaVersion

setVersionNew :: Connection -> Version -> IO ()
setVersionNew conn = putSchemaVersion conn . newToOldSchemaVersion
