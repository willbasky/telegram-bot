{-# LANGUAGE TemplateHaskell #-}

module Bot.Backup where

import qualified Codec.Serialise as Serialise
import Control.Concurrent.STM.TVar (TVar)
import qualified Control.Concurrent.STM.TVar as TVar
import Control.Exception (throwIO)
import Control.Monad
import Control.Monad.IO.Class (liftIO)
import Control.Monad.STM (atomically)
import Data.Attoparsec.ByteString.Char8
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Foldable (foldl')
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Word
import Database.Redis (Cursor, Redis)
import qualified Database.Redis as Redis
import Telegram.Bot.API
import Witch (Utf8S, into, unsafeInto, via)

-- import Codec.CBOR.Write

import Bot.Types

backupModel :: AppEnv -> Model -> IO ()
backupModel env model = do
    let logB = envLog env
    let modelStored = BS.toStrict $ Serialise.serialise $ V2 model
    -- BSC8.writeFile "../model_v2.cbor" $ toStrictByteString $ Serialise.encode $ V2 model
    case mChatId model of
        Nothing -> pure () -- TODO: error?
        Just cId@(ChatId chId) -> do
            let key = mkRedisKey chId
            Redis.runRedis (envRedisConn env) $ do
                eStatus <- Redis.set key modelStored
                case eStatus of
                    Left err -> do
                        -- we ignoring these kind of errors
                        liftIO
                            $ logB
                            $ ToLog
                                Warn
                                (Just cId)
                                ("redis set failed" <> into @Text (show err))
                    Right _ -> do
                        pure ()

-- Right status -> do
--     liftIO
--         $ logB
--         $ "Model backup for key: "
--             <> key
--             <> " with status: "
--             <> via @Utf8S (show status)
--             <> "\n\n"

restoreModel :: AppEnv -> TVar (HashMap (Maybe ChatId) Model) -> IO ()
restoreModel env tVarModels = do
    let logB = envLog env
    botKeys <- getKeys env "bot:*"
    restoreCounter <- TVar.newTVarIO (0 :: Word32)
    unless (null botKeys) $ do
        mModels <- getModels env botKeys
        forM_ mModels $ \(rawKey, rawModel) -> do
            let eDecoded = Serialise.deserialiseOrFail $ BS.fromStrict rawModel
            -- logB $ "decoding result: " <> via @Utf8S (show eDecoded) <> "\n\n"
            case eDecoded of
                Left err -> do
                    logB
                        $ ToLog Error Nothing ("model deserializing failed" <> into @Text (show err))
                    throwIO err
                Right modelVersion -> do
                    let (doMigrate, model) = case modelVersion of
                            V1 m -> (True, m)
                            V2 m -> (False, m)
                    key <- parseBotKeyIO env rawKey
                    let mChId = Just $ ChatId key
                    -- logB $ ToLog Debug mChId "deserialized model : " <> into @Text (show modelVersion)
                    atomically $ TVar.modifyTVar' tVarModels $ \models ->
                        HashMap.insert mChId model models
                    atomically $ TVar.modifyTVar' restoreCounter $ \n -> n + 1
                    when doMigrate $ do
                        backupModel env model
                        logB $ ToLog Info mChId "migrating model to v2"
        restoredModels <- into @Text . show <$> TVar.readTVarIO restoreCounter
        logB $ ToLog Info Nothing ("Restored models: " <> restoredModels)

getKeys :: AppEnv -> ByteString -> IO [ByteString]
getKeys env pat =
    Set.toList
        <$> Redis.runRedis (envRedisConn env) (go env Redis.cursor0 Set.empty)
    where
        go :: AppEnv -> Cursor -> Set ByteString -> Redis (Set ByteString)
        go env' cursor acc = do
            let logB = envLog env'
            eRes <- Redis.scanOpts cursor (Redis.ScanOpts (Just pat) (Just 100))
            case eRes of
                Left err -> do
                    liftIO
                        $ logB
                        $ ToLog Error Nothing ("scanOpts failed" <> into @Text (show err))
                    fail $ show err
                Right (nextCursor, keys) -> do
                    let updatedAcc = foldl' (flip Set.insert) acc keys
                    if nextCursor == Redis.cursor0
                        then pure updatedAcc
                        else go env' nextCursor updatedAcc

getModels :: AppEnv -> [ByteString] -> IO [(ByteString, ByteString)]
getModels env botKeys = do
    let logB = envLog env
    emModels <- Redis.runRedis (envRedisConn env) $ Redis.mget botKeys
    case emModels of
        Left err -> do
            logB $ ToLog Error Nothing ("redis mget failed" <> into @Text (show err))
            fail $ show err
        Right models -> do
            let zipped = zip botKeys models
            pure $ mapMaybe (\(k, mM) -> maybe Nothing (\m -> Just (k, m)) mM) zipped

botKeyParser :: Parser Integer
botKeyParser = do
    _ <- string "bot:"
    res <- decimal
    _ <- endOfInput
    pure res

parseBotKey :: ByteString -> Either String Integer
parseBotKey = parseOnly botKeyParser

parseBotKeyIO :: AppEnv -> ByteString -> IO Integer
parseBotKeyIO env rawKey = do
    let logB = envLog env
    case parseBotKey rawKey of
        Right key -> pure key
        Left err -> do
            logB
                $ ToLog Error Nothing
                    $ "parsing key: " 
                    <> unsafeInto @Text (into @Utf8S rawKey) 
                    <> " failed with error: "
                    <> into @Text err
            fail err

mkRedisKey :: Integer -> ByteString
mkRedisKey n = via @Utf8S $ "bot" <> ":" <> show n
