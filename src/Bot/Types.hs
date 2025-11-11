{-# LANGUAGE DeriveAnyClass #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Bot.Types where

import Codec.Serialise (Serialise (..))
import Codec.Serialise.Decoding
import Codec.Serialise.Encoding
import Control.Concurrent.STM.TBQueue (TBQueue)
import Data.Text (Text)
import Data.Word
import qualified Database.Redis as Redis
import GHC.Generics (Generic)
import Ki
import Telegram.Bot.API
import Telegram.Bot.Simple

import Bot.Monitor.Filters

data CoreServer = Local | Remote

data AppEnv = AppEnv
    { envApiKeyHeader :: Text
    , envKiScope :: Scope
    , envQueue :: TBQueue Action
    , envPepper :: Text
    , envCoreServer :: CoreServer
    , envRedisConn :: Redis.Connection
    , envLog :: ToLog -> IO ()
    }

data Filters
    = FMonitor MonitorSection
    | FSmartphone
    | NoFilters
    deriving stock (Eq, Show, Read, Generic)
    deriving anyclass (Serialise)

data ModelVersion
    = V1 Model
    | V2 Model -- current version
    deriving stock (Eq, Show, Read, Generic)

-- deriving anyclass (Serialise)

instance Serialise ModelVersion where
    encode = encodeModelVersion
    decode = decodeModelVersion

encodeModelVersion :: ModelVersion -> Encoding
encodeModelVersion = \case
    V1 model -> encodeListLen 2 <> encodeWord 0 <> encode model
    V2 model -> encodeListLen 2 <> encodeWord 1 <> encode model

decodeModelVersion :: Decoder s ModelVersion
decodeModelVersion = do
    len <- decodeListLen
    tag <- decodeWord
    case (len, tag) of
        (2, 0) -> V1 <$> decode
        (2, 1) -> V2 <$> decode
        -- \^ for backward compatibility
        _ -> fail "invalid ModelVersion encoding"

data Model = Model
    { mFilters :: Filters
    , mPagination :: Pagination
    , mChatId :: Maybe ChatId
    }
    deriving stock (Eq, Show, Read, Generic)
    deriving anyclass (Serialise)

deriving stock instance Generic ChatId
deriving anyclass instance Serialise ChatId

initialModel :: Model
initialModel =
    Model
        { mFilters = NoFilters
        , mPagination = Pagination Nothing
        , mChatId = Nothing
        }

defaultMonitorModel :: Maybe ChatId -> Model
defaultMonitorModel chatId =
    Model
        { mFilters = FMonitor defaultMonitorSection
        , mPagination = defaultPagination
        , mChatId = chatId
        }

data Pagination = Pagination
    { pOldAndTotal :: Maybe (Word8, Word8) -- (oldPage, pageNum)
    }
    deriving stock (Eq, Show, Read, Generic)
    deriving anyclass (Serialise)

defaultPagination :: Pagination
defaultPagination = Pagination Nothing

data ResultDirection
    = Back
    | Next
    | Both
    deriving stock (Eq, Show, Read)

data ClickDirection
    = BackClick
    | NextClick
    deriving (Eq, Show, Read)

data MonitorResultForRender = MonitorResultForRender
    { mrChatId :: Maybe ChatId
    , mrResult :: Either Text [MonitorResult]
    , mrDirection :: Maybe (ResultDirection, Word8, Word8)
    , mrEditId :: EditMessageId
    }
    deriving (Show, Read)

data Action
    = ClickStartAction ChatId
    | ProductAction
    | -- | True - reset model, False - hold filters, reset pagination
      SectionMonitorClickAction
    | -- | True - reset model, False - hold filters, reset pagination
      MonitorSectionAction CallbackQueryId
    | MonitorResetAction CallbackQueryId
    | MonitorResetClickAction 
    | SectionStorageClickAction
    | MonitorFilterClickAction Text
    | MonitorFilterAction Text CallbackQueryId
    | ResultApplyAction
    | ResultNextAction
    | ResultBackAction
    | RenderResultAction MonitorResultForRender
    | RenderMenuAction
    | DoNothingAction Text
    deriving (Show, Read)

deriving instance Show EditMessageId
deriving instance Read EditMessageId
deriving instance Read SomeChatId
deriving instance Read ChatId
deriving instance Read MessageId
deriving instance Read InlineMessageId
deriving instance Read CallbackQueryId

getMonitorFilters :: Model -> Maybe MonitorFilters
getMonitorFilters model = case mFilters model of
    FMonitor (MonitorSection monitorFilters _) -> Just monitorFilters
    _ -> Nothing

data ToLog = ToLog
    { logLevel :: Level
    , logChatId :: Maybe ChatId
    , logMessage :: Text
    }
    deriving stock (Show, Eq)

data Level = Debug | Info | Warn | Error
    deriving stock (Show, Eq)
