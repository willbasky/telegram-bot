module Bot.Hash where

import Crypto.Hash.BLAKE2.BLAKE2b (hash)
import Data.Base64.Types
import qualified Data.ByteString.Base64.URL as B64
import Data.Text (Text)
import Witch (Utf8S, via)
import Telegram.Bot.API

-- import Crypto.Random (getRandomBytes) -- from crypton

-- newSecretPepper :: IO Text
-- newSecretPepper = extractBase64 <$> B64.encodeBase64 <$> getRandomBytes 24 -- 256-битный секрет

hashUserIdBlake2b :: Text -> ChatId -> Text
hashUserIdBlake2b pepper (ChatId chatId) =
    let ctx = "stats:v1|"
        userIdBS = via @Utf8S $ show chatId
        raw = hash 20 (via @Utf8S pepper) (ctx <> userIdBS) -- keyed BLAKE2b
        hex = extractBase64 $ B64.encodeBase64 raw
     in hex
