{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NumericUnderscores #-}

-- | The migration of an existing wallet database to schema version 8, which
-- adds the table of direct deposits.
module Cardano.Wallet.DB.Store.Transactions.Migrations.V8Spec
    ( spec
    ) where

import Cardano.DB.Sqlite
    ( DBHandle
    , ReadDBHandle
    )
import Cardano.Wallet.DB.LayerSpec
    ( withinCopiedFile
    )
import Cardano.Wallet.DB.Migration
    ( Migration
    , MigrationInterface (..)
    , Version (..)
    , runMigrations
    )
import Cardano.Wallet.DB.Sqlite.Migration.New
    ( newMigrationInterface
    , newStyleMigrations
    )
import Cardano.Wallet.DB.Sqlite.Schema
    ( EntityField (..)
    , TxDirectDeposit (..)
    , migrateAll
    )
import Cardano.Wallet.DB.Sqlite.Types
    ( TxId (..)
    )
import Cardano.Wallet.DB.Store.Checkpoints.Migration
    ( migratePrologue
    )
import Control.Category
    ( (.)
    )
import Control.Monad
    ( forM_
    )
import Control.Monad.IO.Class
    ( liftIO
    )
import Control.Tracer
    ( nullTracer
    )
import Data.List
    ( sort
    )
import Data.Text
    ( Text
    )
import Database.Persist.Sql
    ( Entity (..)
    , Single (..)
    , getMigration
    , insert_
    , rawSql
    , selectList
    , (==.)
    )
import Database.Persist.Sqlite
    ( runSqlite
    )
import System.Directory
    ( doesFileExist
    )
import Test.Hspec
    ( Spec
    , describe
    , it
    , shouldBe
    , shouldMatchList
    , shouldReturn
    , shouldThrow
    )
import UnliftIO.Exception
    ( throwIO
    )
import Prelude hiding
    ( id
    , (.)
    )

import qualified Cardano.Wallet.DB.Store.Delegations.Migrations.V3.Migration as V3
import qualified Cardano.Wallet.DB.Store.Delegations.Migrations.V5.Migration as V5
import qualified Cardano.Wallet.Primitive.Types.Coin as W
import qualified Cardano.Wallet.Primitive.Types.Hash as W
import qualified Cardano.Wallet.Primitive.Types.RewardAccount as W
import qualified Cardano.Wallet.Primitive.Types.Tx.Tx as W
import qualified Data.ByteString as BS
import qualified Data.Text as T

spec :: Spec
spec = describe "Direct deposits table migration" $ do
    it "adds the table to a version 5 database and keeps every other row"
        $ fmap snd
        $ withinCopiedFile walletFile
        $ \path _ -> do
            runMigrations interface path toVersion5
            withDatabaseFile interface path (getVersion interface)
                `shouldReturn` Version 5
            tablesBefore <- tables path
            elem "tx_direct_deposit" tablesBefore `shouldBe` False
            countsBefore <- mapM (rowCount path) tablesBefore

            runMigrations interface path newStyleMigrations

            withDatabaseFile interface path (getVersion interface)
                `shouldReturn` Version 8
            doesFileExist (path <> ".v5.bak") `shouldReturn` True
            tables path
                `shouldReturn` sort ("tx_direct_deposit" : tablesBefore)
            mapM (rowCount path) tablesBefore `shouldReturn` countsBefore
            rowCount path "tx_direct_deposit" `shouldReturn` 0

    forM_ olderVersions $ \(fixture, version, migrateToVersion) ->
        it ("brings a version " <> show version <> " database to version 8")
            $ fmap snd
            $ withinCopiedFile fixture
            $ \path _ -> do
                migrateToVersion path
                withDatabaseFile interface path (getVersion interface)
                    `shouldReturn` version
                runMigrations interface path newStyleMigrations
                withDatabaseFile interface path (getVersion interface)
                    `shouldReturn` Version 8
                elem "tx_direct_deposit" <$> tables path `shouldReturn` True

    it "stays at version 5 when interrupted, and completes when run again"
        $ fmap snd
        $ withinCopiedFile walletFile
        $ \path _ -> do
            runMigrations interface path toVersion5
            tablesBefore <- tables path
            countsBefore <- mapM (rowCount path) tablesBefore

            -- The step has created the table, but the version is not set.
            let interrupted =
                    interface
                        { setVersion = \_ _ -> throwIO $ userError "interrupted"
                        }
            runMigrations interrupted path newStyleMigrations
                `shouldThrow` (== userError "interrupted")
            withDatabaseFile interface path (getVersion interface)
                `shouldReturn` Version 5
            elem "tx_direct_deposit" <$> tables path `shouldReturn` True

            runMigrations interface path newStyleMigrations
            withDatabaseFile interface path (getVersion interface)
                `shouldReturn` Version 8
            mapM (rowCount path) tablesBefore `shouldReturn` countsBefore

    it "creates the table that the schema definition describes"
        $ fmap snd
        $ withinCopiedFile walletFile
        $ \path _ -> do
            runMigrations interface path newStyleMigrations
            statements <- runSqlite (T.pack path) $ getMigration migrateAll
            filter ("tx_direct_deposit" `T.isInfixOf`) statements `shouldBe` []

    it "stores deposits in the table it creates"
        $ fmap snd
        $ withinCopiedFile walletFile
        $ \path _ -> do
            runMigrations interface path newStyleMigrations
            let tid = TxId (W.Hash (BS.replicate 32 1))
                deposits =
                    [ TxDirectDeposit
                        tid
                        W.TopLevel
                        (W.FromKeyHash (BS.replicate 28 2))
                        (W.Coin 50_000_000)
                    , TxDirectDeposit
                        tid
                        (W.SubTxLevel (W.Hash (BS.replicate 32 3)))
                        (W.FromScriptHash (BS.replicate 28 4))
                        (W.Coin 1)
                    ]
            stored <- runSqlite (T.pack path) $ do
                mapM_ insert_ deposits
                fmap entityVal
                    <$> selectList [TxDirectDepositTxId ==. tid] []
            stored `shouldMatchList` deposits

    it "leaves a version 8 database as it is"
        $ fmap snd
        $ withinCopiedFile walletFile
        $ \path _ -> do
            runMigrations interface path newStyleMigrations
            before <- BS.readFile path
            runMigrations interface path newStyleMigrations
            unchanged <- (== before) <$> BS.readFile path
            unchanged `shouldBe` True
            doesFileExist (path <> ".v8.bak") `shouldReturn` False
  where
    walletFile = "api-bench/she.1ceb45b37a94c7022837b5ca14045f11a5927c65.sqlite"
    -- Of the two databases, the first is at version 2 and the other one is at
    -- version 3.
    olderVersions =
        [ ("before_new_delegation.sqlite", Version 2, \_ -> pure ())
        , (walletFile, Version 3, \_ -> pure ())
        ,
            ( walletFile
            , Version 4
            , \path -> runMigrations interface path toVersion4
            )
        ,
            ( walletFile
            , Version 5
            , \path -> runMigrations interface path toVersion5
            )
        ]

interface :: MigrationInterface IO DBHandle
interface = newMigrationInterface nullTracer

-- | The migrations that come before the one that adds the table.
toVersion5 :: Migration (ReadDBHandle IO) 2 5
toVersion5 = V5.migrateDelegations . toVersion4

toVersion4 :: Migration (ReadDBHandle IO) 2 4
toVersion4 = migratePrologue . V3.migrateDelegations

tables :: FilePath -> IO [Text]
tables path =
    fmap unSingle
        <$> runSqlite
            (T.pack path)
            ( rawSql
                "SELECT name FROM sqlite_master WHERE type = 'table' \
                \ORDER BY name"
                []
            )

rowCount :: FilePath -> Text -> IO Int
rowCount path table = runSqlite (T.pack path) $ do
    rows <- rawSql ("SELECT COUNT(*) FROM \"" <> table <> "\"") []
    liftIO $ case rows of
        [Single n] -> pure n
        _ -> fail "no count"
