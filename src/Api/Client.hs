{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Api.Client where

import Api.Monitor.Types
import Bot.Types

import Network.HTTP.Client (newManager)
import Servant.API
import Servant.Client
import Data.Proxy (Proxy(..))
import Data.Text (Text)
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Client (defaultManagerSettings)

botApiPathV1, coreLocalhost, coreRemoteHost :: String
botApiPathV1 = "/api/v1/bot"
coreLocalhost = "core"
coreRemoteHost = "staging.texpartes.com"

localUrl, remoteUrl :: BaseUrl
localUrl = BaseUrl Http coreLocalhost 8080 botApiPathV1
remoteUrl = BaseUrl Https coreRemoteHost 443 botApiPathV1

type MonitorAPI =
    "monitors"
        :> "items"
        :> Header "X-API-Key" Text
        :> ReqBody '[JSON] MonitorRequest
        :> Post '[JSON] MonitorResponse

monitorApi :: Proxy MonitorAPI
monitorApi = Proxy

getMonitors :: Maybe Text -> MonitorRequest -> ClientM MonitorResponse
getMonitors = client monitorApi

getMonitorsReq :: Text -> CoreServer -> MonitorRequest -> IO (Either ClientError MonitorResponse)
getMonitorsReq apiKeyHeader core monitorRequest = do
    (mgr, url) <- case core of 
      Local -> do 
        mgr <- newManager defaultManagerSettings
        pure (mgr, localUrl)
      Remote -> do 
        mgr <- newManager tlsManagerSettings
        pure (mgr, remoteUrl)
    let env = mkClientEnv mgr url
    runClientM (getMonitors (Just apiKeyHeader) monitorRequest) env
