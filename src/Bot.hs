{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE OverloadedStrings #-}

module Bot where

import qualified Control.Concurrent.STM.TBQueue as Queue
import Control.Monad (void, when)
import Control.Monad.Reader
import Control.Monad.STM (atomically)
import Data.Maybe (isJust)
import Data.Text (Text)
import Ki
import Servant.Client (ClientError)
import Telegram.Bot.API
import Telegram.Bot.Simple
import Telegram.Bot.Simple.UpdateParser
import Text.Read (readMaybe)
import Witch

import Api.Client
import Api.Monitor.Types
import Bot.Backup
import Bot.Hash
import Bot.Monitor.Filters
import Bot.Monitor.Render
import Bot.Types
import Util

botApp :: AppEnv -> BotApp Model Action
botApp env =
    BotApp
        { botInitialModel = initialModel
        , botAction = flip updateToAction
        , botHandler = handleAction env
        , botJobs = []
        }

updateToAction :: Model -> Update -> Maybe Action
updateToAction _ update
    | isJust $ parseUpdate (command "start") update = do
        cId <- chatId . messageChat <$> updateMessage update
        Just $ ClickStartAction cId
    | isJust $ updateCallbackQuery update = do
        query <- updateCallbackQuery update
        let queryId = callbackQueryId query
        queryData <- callbackQueryData query
        action <- readMaybe $ into @String queryData
        case action of
            MonitorFilterClickAction txt -> Just $ MonitorFilterAction txt queryId
            SectionMonitorClickAction -> Just $ MonitorSectionAction queryId
            MonitorResetClickAction -> Just $ MonitorResetAction queryId
            _ -> Just action
    | otherwise = Nothing

handleAction :: AppEnv -> Action -> Model -> Eff Action Model
handleAction env action model = case action of
    DoNothingAction _ -> pure model
    MonitorFilterClickAction _ -> pure model
    SectionMonitorClickAction -> pure model
    MonitorResetClickAction -> pure model
    ClickStartAction cId -> do
        let newModel = initialModel {mChatId = Just cId}
        let newAction = do
                logStart env cId
                pure ProductAction
        withBackupModelEffect
            env
            (model /= newModel)
            newAction
            newModel
    ProductAction ->
        model <# do
            setupMenuButton
            replyOrEdit
                (toEditMessage productMessage)
                    { editMessageReplyMarkup = Just (SomeInlineKeyboardMarkup productMenu)
                    }
    MonitorResetAction qId -> do
        let mChId = mChatId model
            newModel = defaultMonitorModel mChId
        withBackupModelEffect
            env
            True
            (stopWaitIOS qId >> logReset env mChId "Monitor" >> pure RenderMenuAction)
            newModel
    MonitorSectionAction qId -> do
        let mChId = mChatId model
            newModel = if mFilters model == NoFilters 
                then defaultMonitorModel mChId
                else model {mPagination = defaultPagination}
        withBackupModelEffect
            env
            True
            (stopWaitIOS qId >> logOpenSection env mChId "Monitor" >> pure RenderMenuAction)
            newModel
    MonitorFilterAction txt qId -> do
        let updatedModel = updateMonitorModel model txt
        let isNewModel = updatedModel /= model
        let (newAction, newModel) =
                if isNewModel
                    then (RenderMenuAction, updatedModel)
                    else (DoNothingAction "MonitorFilterClickAction: updatedModel /= model", model)
        withBackupModelEffect
            env
            isNewModel
            (stopWaitIOS qId >> pure newAction)
            newModel
    RenderMenuAction ->
        model <# do
            replyOrEdit
                $ (toEditMessage $ renderModelMessage model)
                    { editMessageReplyMarkup = Just (SomeInlineKeyboardMarkup $ renderMenu model)
                    }
            pure $ DoNothingAction "RenderMenuAction"
    ResultApplyAction ->
        model <# do
            logResult env (mChatId model) "Monitor"
            resultAction env model NextClick
    ResultNextAction -> model <# resultAction env model NextClick
    ResultBackAction -> model <# resultAction env model BackClick
    RenderResultAction (MonitorResultForRender _ results nav editMesId) -> do
        let newAction = do
                editMessage editMesId
                    $ (toEditMessage $ renderResultMessages (mFilters model) results)
                        { editMessageReplyMarkup = Just (SomeInlineKeyboardMarkup $ renderResultMenu nav)
                        , editMessageParseMode = Just HTML
                        , editMessageLinkPreviewOptions =
                            Just
                                $ LinkPreviewOptions
                                    (Just True)
                                    Nothing
                                    Nothing
                                    Nothing
                                    Nothing
                        }
                pure $ DoNothingAction "RenderResultAction"
        withBackupModelEffect env True newAction model
    SectionStorageClickAction ->
        model <# do
            logOpenSection env (mChatId model) "Storage"
            replyOrEdit
                $ (toEditMessage storageMsg)
                    { editMessageReplyMarkup = Just (SomeInlineKeyboardMarkup returnProductMenu)
                    }

resultAction :: AppEnv -> Model -> ClickDirection -> BotM Action
resultAction env model clickedDirection = do
    case getMonitorFilters model of
        Nothing -> do
            replyOrEdit (toEditMessage "Expecting the monitor section")
            pure $ DoNothingAction "Error: resultAction: getMonitorFilters: Nothing"
        Just fs -> do
            let (Pagination mOldAndNum) = mPagination model
            let (newNavButton, currentPage) = case (mOldAndNum, clickedDirection) of
                    (Nothing, _) -> (Next, 1)
                    (Just (oldPage, pageNum), NextClick)
                        | oldPage + 1 < pageNum -> (Both, oldPage + 1)
                        | oldPage + 1 == pageNum -> (Back, oldPage + 1)
                        | otherwise -> (Back, oldPage) -- should never happen
                    (Just (oldPage, _), BackClick)
                        | oldPage - 1 > 1 -> (Both, oldPage - 1)
                        | oldPage - 1 == 1 -> (Next, oldPage - 1)
                        | otherwise -> (Next, oldPage) -- should never happen
            let mcId = mChatId model
            let chatHash = case mcId of
                    Nothing -> "unknown_user_id"
                    Just cId -> hashUserIdBlake2b (envPepper env) cId

            let monitorRequest =
                    MonitorRequest
                        (toMonitorFilterRequest fs)
                        (PaginationRequest currentPage 5)
                        (SessionRequest 123 chatHash)

            replyOrEdit
                (toEditMessage "⏳ Request is handling...")

            mEditMessageId <- getEditMessageId
            case mEditMessageId of
                Nothing -> do
                    replyOrEdit $ toEditMessage "mEditMessageId is absent"
                    pure $ DoNothingAction "RenderResultAction: Nothing"
                Just editMesId ->
                    requestMonitorResultsPushMode
                        env
                        mcId
                        newNavButton
                        monitorRequest
                        editMesId

requestMonitorResultsPushMode ::
    AppEnv
    -> Maybe ChatId
    -> ResultDirection
    -> MonitorRequest
    -> EditMessageId
    -> BotM Action
requestMonitorResultsPushMode env mChatId newNavButton monitorRequest editMesId = do
    void $ liftIO $ Ki.fork (envKiScope env) $ do
        eRes <- getMonitorsReq (envApiKeyHeader env) (envCoreServer env) monitorRequest
        atomically
            $ Queue.writeTBQueue (envQueue env)
            $ fromMonitorResponse editMesId newNavButton eRes mChatId
    pure $ DoNothingAction "requestMonitorResultsPushMode"

fromMonitorResponse ::
    EditMessageId
    -> ResultDirection
    -> Either ClientError MonitorResponse
    -> Maybe ChatId
    -> Action
fromMonitorResponse editMesId newNavButton eRes mChatId =
    case eRes of
        Left _ ->
            RenderResultAction
                $ MonitorResultForRender
                    mChatId
                    (Left "The error occurred during request 👾")
                    Nothing
                    editMesId
        Right (MonitorResponse items (PaginationResponse current _ pages _) _) -> case items of
            [] ->
                RenderResultAction
                    $ MonitorResultForRender mChatId (Left "Nothing found") Nothing editMesId
            _ ->
                RenderResultAction
                    $ MonitorResultForRender
                        mChatId
                        (Right $ toMonitorResult <$> items)
                        (if pages == 1 then Nothing else Just (newNavButton, current, pages))
                        editMesId

getUserId :: BotM (Maybe UserId)
getUserId =
    asks
        (fmap userId . (messageFrom =<<) . (extractUpdateMessage =<<) . botContextUpdate)

updateMonitorModel :: Model -> Text -> Model
updateMonitorModel model txt = case mFilters model of
    FMonitor monitorSection -> case parseMonitorParameter txt of
        Just param ->
            model
                { mFilters =
                    FMonitor
                        $ MonitorSection
                            { msMonitorFilters = updateMonitorFilters (msMonitorFilters monitorSection) param
                            , msCurrentTab = msCurrentTab monitorSection
                            }
                }
        Nothing -> case parseMonitorTab txt of
            Nothing -> model -- TODO: handle exception
            Just tab ->
                model
                    { mFilters =
                        FMonitor
                            $ MonitorSection
                                { msMonitorFilters = msMonitorFilters monitorSection
                                , msCurrentTab = tab
                                }
                    }
    FSmartphone -> model
    NoFilters -> model

withBackupModelEffect ::
    AppEnv -> Bool -> BotM Action -> Model -> Eff Action Model
withBackupModelEffect env isNewModel action model =
    model <# do
        liftIO $ when isNewModel do
            void $ Ki.fork (envKiScope env) $ backupModel env model
        action

stopWaitIOS :: CallbackQueryId -> BotM ()
stopWaitIOS = void . runTG . defAnswerCallbackQuery

setupMenuButton :: BotM ()
setupMenuButton = do 
    void $ runTG $ defSetMyCommands [ BotCommand "start" "Products" ]
    void $ runTG $ defSetChatMenuButton { setChatMenuButtonRequestMenuButton = Just MenuButtonCommands }

logStart :: AppEnv -> ChatId -> BotM ()
logStart env chatId = do
    let logB = envLog env
    liftIO $ logB $ ToLog Info (Just chatId) "Start bot"

logReset :: AppEnv -> Maybe ChatId -> Text ->  BotM ()
logReset env mChatId section = do
    let logB = envLog env
    liftIO $ logB $ ToLog Info mChatId $ "Reset" <~> section <~> "parameters"

logOpenSection :: AppEnv -> Maybe ChatId -> Text -> BotM ()
logOpenSection env mChatId section = do
    let logB = envLog env
    liftIO $ logB $ ToLog Info mChatId $ "Open" <~> section <~> "section" 

logResult :: AppEnv -> Maybe ChatId -> Text -> BotM ()
logResult env mChatId section = do
    let logB = envLog env
    liftIO $ logB $ ToLog Info mChatId $ "Apply" <~> section <~> "searching"
