{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Copyright: © 2026 Cardano Foundation
-- License: Apache-2.0
--
-- A wallet whose worker has exited is still listed, with the state
-- @not_responding@, and its database is opened once per request.
module Cardano.Wallet.Api.DeadWalletListingSpec
    ( spec
    ) where

import Cardano.Address.Derivation
    ( XPrv
    , toXPub
    )
import Cardano.Address.Script
    ( Cosigner (..)
    , Script (..)
    , ScriptTemplate (..)
    )
import Cardano.DB.Sqlite
    ( DBLog (..)
    , SqliteContext (..)
    , noAutoMigrations
    , noManualMigration
    , withSqliteContextFile
    )
import Cardano.DB.Sqlite.Migration.Old
    ( MigrationError (..)
    )
import Cardano.Mnemonic
    ( SomeMnemonic (..)
    )
import Cardano.Wallet.Address.Derivation
    ( Depth (..)
    )
import Cardano.Wallet.Address.Derivation.Byron
    ( ByronKey
    )
import Cardano.Wallet.Address.Derivation.SharedKey
    ( SharedKey (SharedKey)
    )
import Cardano.Wallet.Address.Derivation.Shelley
    ( ShelleyKey (..)
    , generateKeyFromSeed
    )
import Cardano.Wallet.Address.Discovery
    ( ChangeAddressMode (..)
    , IsOurs
    )
import Cardano.Wallet.Address.Discovery.Random
    ( RndState
    , mkRndState
    )
import Cardano.Wallet.Address.Discovery.Sequential
    ( SeqState
    , defaultAddressPoolGap
    , purposeCIP1852
    )
import Cardano.Wallet.Address.Discovery.Shared
    ( SharedState
    )
import Cardano.Wallet.Address.Keys.SequentialAny
    ( mkSeqStateFromRootXPrv
    )
import Cardano.Wallet.Address.Keys.Shared
    ( mkSharedStateFromAccountXPub
    )
import Cardano.Wallet.Api
    ( ApiLayer (..)
    )
import Cardano.Wallet.Api.Http.Shelley.Server
    ( getWallet
    , listWallets
    , mkLegacyWallet
    , mkSharedWallet
    , mkShelleyWallet
    , newApiLayer
    )
import Cardano.Wallet.Api.Types
    ( ApiActiveSharedWallet
    , ApiByronWallet
    , ApiSharedWallet (..)
    , ApiT (..)
    , ApiWallet
    )
import Cardano.Wallet.DB
    ( DBFactory (..)
    , DBLayerParams (..)
    )
import Cardano.Wallet.DB.Layer
    ( DBFactoryLog (..)
    , DefaultFieldValues (..)
    , PersistAddressBook
    , WalletDBLog (..)
    , newDBFactory
    )
import Cardano.Wallet.DummyTarget.Primitive.Types
    ( block0
    , dummyGenesisParameters
    , dummyNetworkLayer
    , dummyNetworkParameters
    , dummyTimeInterpreter
    )
import Cardano.Wallet.Flavor
    ( CredFromOf
    , KeyFlavorS (..)
    , KeyOf
    , WalletFlavorS (..)
    )
import Cardano.Wallet.Network
    ( NetworkLayer (..)
    )
import Cardano.Wallet.Network.RestorationMode
    ( RestorationPoint (..)
    )
import Cardano.Wallet.Primitive.Model
    ( initWallet
    )
import Cardano.Wallet.Primitive.NetworkId
    ( NetworkDiscriminant (..)
    )
import Cardano.Wallet.Primitive.Passphrase
    ( Passphrase (..)
    , PassphraseScheme (..)
    , WalletPassphraseInfo (..)
    )
import Cardano.Wallet.Primitive.SyncProgress
    ( SyncProgress (..)
    )
import Cardano.Wallet.Primitive.Types
    ( ActiveSlotCoefficient (..)
    , WalletId (..)
    , WalletMetadata (..)
    , WalletName (..)
    )
import Cardano.Wallet.Primitive.Types.Address
    ( Address
    )
import Cardano.Wallet.Primitive.Types.Coin
    ( Coin (..)
    )
import Cardano.Wallet.Primitive.Types.Credentials
    ( RootCredentials (..)
    )
import Cardano.Wallet.Primitive.Types.RewardAccount
    ( RewardAccount
    )
import Cardano.Wallet.Primitive.Types.Tx.SealedTx
    ( SealedTx
    )
import Cardano.Wallet.Shelley.Transaction
    ( newTransactionLayer
    )
import Cardano.Wallet.TokenMetadata
    ( newMetadataClient
    )
import Cardano.Wallet.Transaction
    ( TransactionLayer
    )
import Cardano.Wallet.Unsafe
    ( someDummyMnemonic
    )
import Control.Concurrent
    ( threadDelay
    )
import Control.Concurrent.Concierge
    ( newConcierge
    )
import Control.Exception
    ( SomeException
    , bracket
    , finally
    , try
    )
import Control.Lens
    ( (^.)
    )
import Control.Monad
    ( forM_
    , forever
    )
import Control.Tracer
    ( Tracer (..)
    , emit
    , nullTracer
    )
import Cryptography.Hash.Core
    ( hash
    )
import Data.ByteString
    ( ByteString
    )
import Data.Either
    ( isLeft
    )
import Data.IORef
    ( IORef
    , modifyIORef'
    , newIORef
    , readIORef
    , writeIORef
    )
import Data.List
    ( isSuffixOf
    )
import Data.Maybe
    ( isJust
    )
import Data.Proxy
    ( Proxy (..)
    )
import Data.Text
    ( Text
    )
import Data.Time.Clock
    ( UTCTime
    )
import Database.Persist.Sqlite
    ( PersistValue (..)
    , rawExecute
    )
import Servant.Server
    ( runHandler
    )
import System.Directory
    ( doesFileExist
    , listDirectory
    )
import System.FilePath
    ( takeExtension
    , (</>)
    )
import System.IO.Temp
    ( withSystemTempDirectory
    )
import Test.Hspec
    ( Spec
    , describe
    , it
    , shouldBe
    , shouldReturn
    , shouldSatisfy
    , shouldThrow
    )
import Prelude

import qualified Cardano.Api as Cardano
import qualified Cardano.Wallet.Address.Derivation.Byron as Byron
import qualified Cardano.Wallet.Read as Read
import qualified Cardano.Wallet.Registry as Registry
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Database.Sqlite as Sqlite

spec :: Spec
spec = describe "A wallet whose worker has exited" $ do
    describe "Shelley" $ do
        it "is listed with the state not_responding"
            $ withDeadWallet shelleyFixture
            $ \fx -> do
                ws <- runHandler' $ listWallets (ctx fx) mkShelleyWallet
                map (stateOf . fst) ws `shouldBe` [NotResponding]
        it "is returned by get with the state not_responding"
            $ withDeadWallet shelleyFixture
            $ \fx -> do
                (w, _) <-
                    runHandler' $ getWallet (ctx fx) mkShelleyWallet (ApiT (wid fx))
                stateOf w `shouldBe` NotResponding
        it "opens its database once per list request"
            $ withDeadWallet shelleyFixture
            $ \fx -> do
                _ <- runHandler $ listWallets (ctx fx) mkShelleyWallet
                readIORef (opens fx) >>= (`shouldBe` 1)
        it "opens its database once per get request"
            $ withDeadWallet shelleyFixture
            $ \fx -> do
                _ <- runHandler $ getWallet (ctx fx) mkShelleyWallet (ApiT (wid fx))
                readIORef (opens fx) >>= (`shouldBe` 1)
        it "opens its database once per request after a restart"
            $ withDeadWallet shelleyFixture
            $ \fx -> do
                -- A new factory over the existing file has not seen the
                -- file migrated, so its first load runs the migrations.
                fx' <- restart fx
                _ <- runHandler $ listWallets (ctx fx') mkShelleyWallet
                firstLoad <- readIORef (opens fx')
                firstLoad `shouldSatisfy` (> 1)
                writeIORef (opens fx') 0
                _ <- runHandler $ listWallets (ctx fx') mkShelleyWallet
                readIORef (opens fx') >>= (`shouldBe` 1)
    describe "Shared" $ do
        it "is listed with the state not_responding"
            $ withDeadWallet sharedFixture
            $ \fx -> do
                ws <- runHandler' $ listWallets (ctx fx) mkSharedWallet
                map (sharedStateOf . fst) ws `shouldBe` [Just NotResponding]
        it "is returned by get with the state not_responding"
            $ withDeadWallet sharedFixture
            $ \fx -> do
                (w, _) <-
                    runHandler' $ getWallet (ctx fx) mkSharedWallet (ApiT (wid fx))
                sharedStateOf w `shouldBe` Just NotResponding
    describe "Byron with an Argon2id V2 passphrase" $ do
        it "is listed with the state not_responding"
            $ withDeadWallet byronFixture
            $ \fx -> do
                ws <- runHandler' $ listWallets (ctx fx) mkLegacyWallet
                map (stateOf' . fst) ws `shouldBe` [NotResponding]
        it "is returned by get with the state not_responding"
            $ withDeadWallet byronFixture
            $ \fx -> do
                (w, _) <-
                    runHandler' $ getWallet (ctx fx) mkLegacyWallet (ApiT (wid fx))
                stateOf' w `shouldBe` NotResponding
    describe "The database factory" $ do
        let load fx = withDatabaseLoad (factory fx) (wid fx) (\_ -> pure ())
            countOpens fx act = do
                writeIORef (opens fx) 0
                _ <- act
                readIORef (opens fx)
            dbFile fx = do
                names <- listDirectory (dir fx)
                case filter ((== ".sqlite") . takeExtension) names of
                    [name] -> pure (dir fx </> name)
                    other -> fail ("unexpected files: " <> show other)
            runSql file sql params =
                withSqliteContextFile
                    nullTracer
                    file
                    noManualMigration
                    noAutoMigrations
                    (\c -> runQuery c $ rawExecute sql params)
                    >>= either (fail . show) pure
            -- Make the file claim a schema version.
            setVersion file v =
                runSql
                    file
                    "UPDATE database_schema_version SET version = ?"
                    [PersistInt64 v]
        it "closes every connection it opens, created or loaded"
            $ withDeadWallet shelleyFixture
            $ \fx -> do
                -- created by the boot
                fst (boot fx) `shouldSatisfy` (> 0)
                uncurry shouldBe (boot fx)
                -- recorded by the boot
                _ <- load fx
                -- not recorded by a new factory
                fx' <- restart fx
                _ <- load fx'
                _ <- load fx'
                (,) <$> readIORef (opens fx) <*> readIORef (closes fx)
                    >>= uncurry shouldBe
                (,) <$> readIORef (opens fx') <*> readIORef (closes fx')
                    >>= uncurry shouldBe
        it "loads a recorded wallet with one open"
            $ withDeadWallet shelleyFixture
            $ \fx -> countOpens fx (load fx) >>= (`shouldBe` 1)
        it "runs the migration step again after removeDatabase"
            $ withDeadWallet shelleyFixture
            $ \fx -> do
                file <- dbFile fx
                saved <- BS.readFile file
                removeDatabase (factory fx) (wid fx)
                BS.writeFile file saved
                countOpens fx (load fx) >>= (`shouldSatisfy` (> 1))
        it "does not record a wallet whose migration failed"
            $ withDeadWallet shelleyFixture
            $ \fx -> do
                file <- dbFile fx
                saved <- BS.readFile file
                fx' <- restart fx
                setVersion file 1
                failed <- try @SomeException (load fx')
                failed `shouldSatisfy` isLeft
                BS.writeFile file saved
                countOpens fx' (load fx') >>= (`shouldSatisfy` (> 1))
        it "falls back and closes its connection when the version read fails"
            $ withDeadWallet shelleyFixture
            $ \fx -> do
                file <- dbFile fx
                runSql file "DROP TABLE database_schema_version" []
                writeIORef (opens fx) 0
                writeIORef (closes fx) 0
                -- Whether the full load succeeds is not the point.
                _ <- try @SomeException (load fx)
                o <- readIORef (opens fx)
                o `shouldSatisfy` (> 1)
                readIORef (closes fx) >>= (`shouldBe` o)
        it "runs the migration step when a recorded file is no longer current"
            $ withDeadWallet shelleyFixture
            $ \fx -> do
                file <- dbFile fx
                setVersion file 5
                countOpens fx (load fx) >>= (`shouldSatisfy` (> 1))
        -- Versions 6 and 7 belong to another line of the wallet, and 9 is
        -- newer than this wallet.
        let refusedVersions = [6, 7, 9]
            isRefusalOf v (MigrationError msg) =
                all
                    (`T.isInfixOf` msg)
                    [ "version " <> T.pack (show v) <> " "
                    , "Supported versions: 2, 3, 4, 5, 8."
                    ]
            Wallet _ _ params = shelleyFixture
            create fx = withDatabaseBoot (factory fx) (wid fx) params (\_ -> pure ())
            shouldBeUnchanged file before = do
                same <- (== before) <$> BS.readFile file
                same `shouldBe` True
        forM_ refusedVersions $ \v -> do
            it
                ( "refuses to load a version "
                    <> show v
                    <> " file and leaves it as it is"
                )
                $ withDeadWallet shelleyFixture
                $ \fx -> do
                    file <- dbFile fx
                    setVersion file v
                    before <- BS.readFile file
                    -- recorded as migrated by the boot
                    load fx `shouldThrow` isRefusalOf v
                    file `shouldBeUnchanged` before
                    -- not recorded by a new factory
                    fx' <- restart fx
                    load fx' `shouldThrow` isRefusalOf v
                    file `shouldBeUnchanged` before
                    names <- listDirectory (dir fx)
                    filter (".bak" `isSuffixOf`) names `shouldBe` []
            it ("refuses to create a wallet over a version " <> show v <> " file")
                $ withDeadWallet shelleyFixture
                $ \fx -> do
                    file <- dbFile fx
                    setVersion file v
                    before <- BS.readFile file
                    create fx `shouldThrow` isRefusalOf v
                    file `shouldBeUnchanged` before
        it "refuses a file by the version in its write-ahead log"
            $ withDeadWallet shelleyFixture
            $ \fx -> do
                file <- dbFile fx
                let wal = file <> "-wal"
                -- The files as a crash leaves them: the version is changed in
                -- the log only.
                (main, logged) <-
                    withSqliteContextFile
                        nullTracer
                        file
                        noManualMigration
                        noAutoMigrations
                        ( \c -> do
                            runQuery c
                                $ rawExecute
                                    "UPDATE database_schema_version SET version = 7"
                                    []
                            (,) <$> BS.readFile file <*> BS.readFile wal
                        )
                        >>= either (fail . show) pure
                BS.writeFile file main
                BS.writeFile wal logged
                fx' <- restart fx
                load fx' `shouldThrow` isRefusalOf (7 :: Int)
                file `shouldBeUnchanged` main
                doesFileExist wal `shouldReturn` True
                wal `shouldBeUnchanged` logged
        -- The crash is after the pages of a transaction are written and before
        -- the journal is deleted, so the file shows the version of a
        -- transaction that did not complete.
        it "loads a version 5 file after rolling back its journal"
            $ withDeadWallet shelleyFixture
            $ \fx -> do
                file <- dbFile fx
                setVersion file 5
                names <- queryFile file "SELECT name FROM wallet"
                interruptVersionChange file 7
                fx' <- restart fx
                load fx'
                queryFile file "SELECT version FROM database_schema_version"
                    `shouldReturn` [PersistInt64 8]
                queryFile file "SELECT name FROM wallet" `shouldReturn` names
                (,) <$> readIORef (opens fx') <*> readIORef (closes fx')
                    >>= uncurry shouldBe
        it "refuses a version 7 file after rolling back its journal"
            $ withDeadWallet shelleyFixture
            $ \fx -> do
                file <- dbFile fx
                setVersion file 7
                names <- queryFile file "SELECT name FROM wallet"
                interruptVersionChange file 5
                fx' <- restart fx
                load fx' `shouldThrow` isRefusalOf (7 :: Int)
                queryFile file "SELECT version FROM database_schema_version"
                    `shouldReturn` [PersistInt64 7]
                queryFile file "SELECT name FROM wallet" `shouldReturn` names
                files <- listDirectory (dir fx)
                filter (".bak" `isSuffixOf`) files `shouldBe` []
        it "starts the API with the other wallets when one file is refused"
            $ withDeadWallet shelleyFixture
            $ \fx -> do
                refused <- dbFile fx
                let other = WalletId (hash ("other-wallet" :: ByteString))
                withDatabaseBoot (factory fx) other params (\_ -> pure ())
                setVersion refused 7
                before <- BS.readFile refused
                fx' <- restart fx
                let never = forever $ threadDelay maxBound
                    ApiLayer{netParams, netLayer, txLayer, _tokenMetadataClient} =
                        ctx fx'
                api <-
                    newApiLayer
                        nullTracer
                        netParams
                        -- The worker of a wallet that loads keeps running.
                        netLayer
                            { chainSync = \_ _ -> never
                            , watchNodeTip = const never
                            }
                        txLayer
                        (factory fx')
                        _tokenMetadataClient
                        (\_ _ -> never)
                let registry = _workerRegistry api
                    isRegistered = fmap isJust . Registry.lookup registry
                (mapM isRegistered [wid fx, other] `shouldReturn` [False, True])
                    `finally` Registry.drain registry
                ws <- runHandler' $ listWallets (ctx fx') mkShelleyWallet
                map (getApiT . (^. #id) . fst) (ws :: [(ApiWallet, UTCTime)])
                    `shouldBe` [other]
                refused `shouldBeUnchanged` before
  where
    stateOf :: ApiWallet -> SyncProgress
    stateOf w = getApiT (w ^. #state)

    stateOf' :: ApiByronWallet -> SyncProgress
    stateOf' w = getApiT (w ^. #state)

    sharedStateOf :: ApiSharedWallet -> Maybe SyncProgress
    sharedStateOf = \case
        ApiSharedWallet (Right (w :: ApiActiveSharedWallet)) ->
            Just $ getApiT (w ^. #state)
        ApiSharedWallet (Left _) -> Nothing

    runHandler' h =
        runHandler h >>= either (fail . show) pure

{-------------------------------------------------------------------------------
    Database files
-------------------------------------------------------------------------------}

-- | The first row that a statement returns, on a plain SQLite connection.
queryConnection :: Sqlite.Connection -> Text -> IO [PersistValue]
queryConnection conn sql =
    bracket (Sqlite.prepare conn sql) Sqlite.finalize $ \statement ->
        Sqlite.step statement >>= \case
            Sqlite.Row -> Sqlite.columns statement
            Sqlite.Done -> pure []

-- | The first row that a statement returns.
queryFile :: FilePath -> Text -> IO [PersistValue]
queryFile file sql =
    bracket
        (Sqlite.open (T.pack file))
        Sqlite.close
        (`queryConnection` sql)

-- | Set the schema version of a database in a transaction that is interrupted
-- in rollback-journal mode after its pages are written and before its journal
-- is deleted.
interruptVersionChange :: FilePath -> Int -> IO ()
interruptVersionChange file version = do
    let journal = file <> "-journal"
    leftover <-
        bracket (Sqlite.open (T.pack file)) Sqlite.close $ \conn -> do
            queryConnection conn "PRAGMA journal_mode = DELETE"
                `shouldReturn` [PersistText "delete"]
            -- The journal is complete without a sync.
            _ <- queryConnection conn "PRAGMA synchronous = OFF"
            _ <- queryConnection conn "BEGIN IMMEDIATE"
            _ <-
                queryConnection conn
                    $ "UPDATE database_schema_version SET version = "
                        <> T.pack (show version)
            content <- BS.readFile journal
            _ <- queryConnection conn "COMMIT"
            pure content
    BS.writeFile journal leftover

{-------------------------------------------------------------------------------
    Fixture
-------------------------------------------------------------------------------}

-- | An API layer with an empty worker registry over a directory that holds
-- the database of one wallet, so that the wallet's worker is gone.
data Fixture s = Fixture
    { ctx :: ApiLayer s
    , factory :: DBFactory IO s
    , wid :: WalletId
    , dir :: FilePath
    , opens :: IORef Int
    -- ^ Number of times a database file was opened since last reset.
    , closes :: IORef Int
    -- ^ Number of times a database file was closed.
    , boot :: (Int, Int)
    -- ^ Opens and closes made while the wallet's database was created.
    , restart :: IO (Fixture s)
    -- ^ The same directory behind a new database factory and an empty counter.
    }

-- | Flavor, transaction layer and database parameters of a test wallet.
data Wallet s
    = Wallet
        (WalletFlavorS s)
        (TransactionLayer (KeyOf s) (CredFromOf s) SealedTx)
        (DBLayerParams s)

withDeadWallet
    :: forall s a
     . PersistAddressBook s
    => Wallet s
    -> (Fixture s -> IO a)
    -> IO a
withDeadWallet (Wallet wf tl ps) action =
    withSystemTempDirectory "dead-wallet" $ \tmp -> do
        let walletId = WalletId (hash ("dead-wallet" :: ByteString))
            mk = do
                counter <- newIORef 0
                closed <- newIORef 0
                let tr = Tracer $ emit $ \case
                        MsgWalletDB _ (MsgDB (MsgOpenSingleConnection _)) ->
                            modifyIORef' counter (+ 1)
                        MsgWalletDB _ (MsgDB (MsgCloseSingleConnection _)) ->
                            modifyIORef' closed (+ 1)
                        _ -> pure ()
                df <-
                    newDBFactory wf tr defaultFieldValues dummyTimeInterpreter (Just tmp)
                registry <- Registry.empty
                tokenMetadata <- newMetadataClient nullTracer Nothing
                locks <- newConcierge
                let api =
                        ApiLayer
                            nullTracer
                            nullTracer
                            (block0, dummyNetworkParameters)
                            networkLayer
                            tl
                            df
                            registry
                            locks
                            tokenMetadata
                pure
                    Fixture
                        { ctx = api
                        , factory = df
                        , wid = walletId
                        , dir = tmp
                        , opens = counter
                        , closes = closed
                        , boot = (0, 0)
                        , restart = mk
                        }
        fx <- mk
        withDatabaseBoot (factory fx) walletId ps (\_ -> pure ())
        booted <- (,) <$> readIORef (opens fx) <*> readIORef (closes fx)
        writeIORef (opens fx) 0
        writeIORef (closes fx) 0
        action fx{boot = booted}
  where
    networkLayer =
        dummyNetworkLayer
            { timeInterpreter = dummyTimeInterpreter
            , currentNodeTip = pure Read.GenesisTip
            , getCachedVoteDelegation = const (pure Nothing)
            }

shelleyFixture :: Wallet (SeqState 'Mainnet ShelleyKey)
shelleyFixture =
    Wallet
        ShelleyWallet
        (newTransactionLayer ShelleyKeyS Cardano.Mainnet)
        (dbParams state Nothing)
  where
    state =
        mkSeqStateFromRootXPrv
            ShelleyKeyS
            (RootCredentials rootXPrv mempty)
            purposeCIP1852
            defaultAddressPoolGap
            IncreasingChangeAddresses

sharedFixture :: Wallet (SharedState 'Mainnet SharedKey)
sharedFixture =
    Wallet
        SharedWallet
        (newTransactionLayer SharedKeyS Cardano.Mainnet)
        (dbParams state Nothing)
  where
    accXPub = toXPub (getKey rootXPrv)
    template =
        ScriptTemplate
            (Map.fromList [(Cosigner 0, accXPub)])
            (RequireAllOf [RequireSignatureOf (Cosigner 0)])
    state =
        mkSharedStateFromAccountXPub
            SharedKeyS
            (SharedKey accXPub)
            minBound
            IncreasingChangeAddresses
            defaultAddressPoolGap
            template
            Nothing

byronFixture :: Wallet (RndState 'Mainnet)
byronFixture =
    Wallet
        ByronWallet
        (newTransactionLayer ByronKeyS Cardano.Mainnet)
        (dbParams state (Just argon2))
  where
    state = mkRndState byronKey 0
    byronKey :: ByronKey 'RootK XPrv
    byronKey = Byron.generateKeyFromSeed mnemonic (Passphrase mempty)
    argon2 = WalletPassphraseInfo epoch EncryptWithArgon2idV2
    epoch = read "2026-01-01 00:00:00 UTC"

dbParams
    :: forall s
     . (IsOurs s Address, IsOurs s RewardAccount)
    => s
    -> Maybe WalletPassphraseInfo
    -> DBLayerParams s
dbParams state passphraseInfo =
    DBLayerParams
        (snd $ initWallet block0 state)
        RestorationPointAtGenesis
        WalletMetadata
            { name = WalletName "dead wallet"
            , creationTime = read "2026-01-01 00:00:00 UTC"
            , passphraseInfo
            }
        mempty
        dummyGenesisParameters

mnemonic :: SomeMnemonic
mnemonic = someDummyMnemonic (Proxy @15)

rootXPrv :: ShelleyKey 'RootK XPrv
rootXPrv = generateKeyFromSeed (mnemonic, Nothing) mempty

defaultFieldValues :: DefaultFieldValues
defaultFieldValues =
    DefaultFieldValues
        { defaultActiveSlotCoefficient = ActiveSlotCoefficient 1.0
        , defaultDesiredNumberOfPool = 0
        , defaultMinimumUTxOValue = Coin 1_000_000
        , defaultHardforkEpoch = Nothing
        , defaultKeyDeposit = Coin 2_000_000
        }
