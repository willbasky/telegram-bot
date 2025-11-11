module Bot.Log where

import Data.Aeson
import Data.Aeson.Encode.Pretty
import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import GHC.Generics (Generic)
import System.Log.FastLogger
import Witch

import Bot.Types
import Bot.Hash
import Util

data Log = Log
    { logTime :: Text
    , logLevel :: Text
    , logChatId :: Maybe Text
    , logMessage :: Text
    }
    deriving stock (Show, Eq, Generic)

instance ToJSON Log where
    toJSON =
        genericToJSON
            defaultOptions
                { fieldLabelModifier = camelTo2 '_' . lower1 . drop 3
                , omitNothingFields = True
                }

logStr :: Text -> ToLog -> Text -> LogStr
logStr pepper (ToLog level mChId mes) time =
    toLogStr @LazyByteString
        $ encodePretty'
            defConfig
                { confIndent = Spaces 0
                , confCompare = keyOrder ["time", "level", "chat_id", "message"]
                }
            (Log time (into @Text $ show level) (hashUserIdBlake2b pepper <$> mChId) mes)
            <> "\n"
