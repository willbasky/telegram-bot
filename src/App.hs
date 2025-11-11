module App where

import Control.Concurrent.STM.TBQueue (TBQueue)
import qualified Control.Concurrent.STM.TBQueue as Queue
import qualified Control.Concurrent.STM.TVar as TVar
import Control.Exception (finally)
import Control.Monad (forever, void)
import Control.Monad.STM (atomically)
import qualified Data.ByteString.Char8 as BSC8
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import Data.Text (Text)
import qualified Database.Redis as Redis
import Ki
import Network.Wai.Handler.Warp (run)
import Servant.Client
import System.Log.FastLogger
import Telegram.Bot.API
import Telegram.Bot.Simple
import Telegram.Bot.Simple.BotApp.Internal
import Telegram.Bot.Simple.Debug
import Telegram.Bot.Simple.Webhook
import Witch (Utf8S, into, unsafeInto)

import Bot
import Bot.Backup
import Bot.Config
import Bot.Log
import Bot.Types

app :: IO ()
app = do
    conf <- getConfig "config.dhall"
    BSC8.putStrLn "Running bot in Push (webhook) mode"
    runBot conf

runBot :: Config -> IO ()
runBot conf = do
    fTime <- newTimeCache "%Y-%m-%d %T"
    let (doTrace, url, port, mHost, lPath) = case confRunMode conf of
            Dev (ModeConfig hookUrl (into @Int -> hookPort) redisHost logP) ->
                (traceBotDefault, hookUrl, hookPort, redisHost, logP)
            Prod (ModeConfig hookUrl (into @Int -> hookPort) redisHost logP) ->
                (id, hookUrl, hookPort, redisHost, logP)
    withTimedFastLogger fTime (LogFileNoRotate lPath defaultBufSize) $ \logger -> do
        env <- defaultTelegramClientEnv $ confTelegramToken conf
        Ki.scoped $ \scope -> do
            queue <- Queue.newTBQueueIO 1024
            let redisConnInfo = case mHost of
                    Nothing -> Redis.defaultConnectInfo
                    Just host -> Redis.defaultConnectInfo {Redis.connectHost = host}
            conn <- Redis.checkedConnect redisConnInfo
            let logB toLog = logger $ \time -> logStr 
                    (confPepperV1 conf) 
                    toLog $ unsafeInto @Text $ into @Utf8S time
            let appEnv =
                    AppEnv
                        (confApiKey conf)
                        scope
                        queue
                        (confPepperV1 conf)
                        (coreServer $ confCorePlace conf)
                        conn
                        logB
            let bot = conversationBot updateChatId $ doTrace $ botApp appEnv
            botEnv <- startBotEnv bot env

            restoreModel appEnv $ botModelVar botEnv

            void $ Ki.fork scope $ forever $ issueForkedActions botEnv queue

            void $ setUpWebhook (defSetWebhook url) env
            -- void $ setUpWebhook
            --     ( (defSetWebhook url)
            --         { setWebhookAllowedUpdates = Just ["message", "callback_query", "inline_query"] }
            --     ) env
            run port (webhookApp bot botEnv) `finally` deleteWebhook env

issueForkedActions ::
    BotEnv (HashMap (Maybe ChatId) Model) (Maybe ChatId, Action)
    -> TBQueue Action
    -> IO ()
issueForkedActions botEnv queue = do
    action@(RenderResultAction (MonitorResultForRender mChatId _ mNav _)) <-
        atomically $ Queue.readTBQueue queue

    let mNewPagination = case mNav of
            Nothing -> Nothing
            Just (_, cur, ps) -> Just (cur, ps)

    let updateM model = case model of
            Nothing -> Nothing
            Just m -> Just m {mPagination = Pagination mNewPagination}

    atomically $ TVar.modifyTVar' (botModelVar botEnv) $ \mModel ->
        HashMap.alter updateM mChatId mModel

    issueAction botEnv Nothing (Just (mChatId, action))

startBotEnv :: BotApp model action -> ClientEnv -> IO (BotEnv model action)
startBotEnv bot env = do
    botEnv <- defaultBotEnv bot env
    _jobThreadIds <- scheduleBotJobs botEnv (botJobs bot)
    _actionsThreadId <- processActionsIndefinitely bot botEnv
    return botEnv
