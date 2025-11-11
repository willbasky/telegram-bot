{-# LANGUAGE DeriveAnyClass #-}

module Bot.Monitor.Hub where 

import Codec.Serialise (Serialise (..))
import GHC.Generics (Generic)

-- Buffer for migration types

data RefreshRate_V1 
    = Refresh60
    | Refresh61to74
    | Refresh75
    | Refresh76to99
    | Refresh100
    | Refresh120
    | Refresh144
    | Refresh145toMore
    deriving stock (Eq, Show, Read, Generic)
    deriving anyclass (Serialise)

-- instance Serialise MonitorFilters where
--     encode = encodeMonitorFilters
--     decode = decodeMonitorFilters

-- encodeMonitorFilters :: MonitorFilters -> Encoding
-- encodeMonitorFilters (MonitorFilters brand panel ratio rate resolution size price) =
--     encodeListLen 8
--         <> encodeWord 0
--         <> encode brand
--         <> encode panel
--         <> encode ratio
--         <> encode rate
--         <> encode resolution
--         <> encode size
--         <> encode price

-- decodeMonitorFilters :: Decoder s MonitorFilters
-- decodeMonitorFilters = do
--     len <- decodeListLen
--     tag <- decodeWord
--     case (len, tag) of
--         (7, 0) ->
--             MonitorFilters
--                 <$> decode
--                 <*> decode
--                 <*> decode
--                 <*> decodeRefreshRateVector
--                 -- \^ for backward compatibility
--                 <*> decode
--                 <*> decode
--                 <*> pure (mkVector (Proxy :: Proxy Price))
--                 -- \^ for backward compatibility
--         (8, 0) ->
--             MonitorFilters
--                 <$> decode
--                 <*> decode
--                 <*> decode
--                 <*> decode
--                 <*> decode
--                 <*> decode
--                 <*> decode
--         _ -> fail "invalid MonitorFilters decoding"

-- decodeRefreshRateVector :: Decoder s (Vector (Maybe RefreshRate))
-- decodeRefreshRateVector = do 
--     listLen <- decodeListLen
--     case listLen of
--       4 -> do
--         mRates <- V.replicateM 4 decode  
--         pure mRates
--       8 -> do
--         oldRates <- V.replicateM 8 (decode @(Maybe Hub.RefreshRate_V1))  
--         pure $ mapRefreshRate oldRates
--       _ -> fail "invalid refresh rate length"

-- mapRefreshRate :: Vector (Maybe Hub.RefreshRate_V1) -> Vector (Maybe RefreshRate)
-- mapRefreshRate v = 
--     let newVec = V.replicate 4 Nothing
--         r60 = Refresh60 <$ v ! 0
--         r75 = Refresh75 <$ (asum [v ! 1, v ! 2, v ! 3])
--         r120 = Refresh120to144 <$ (asum [v ! 4, v ! 5, v ! 6])
--         r160 = Refresh165toMore <$ v ! 7
--      in newVec // [(0, r60), (1, r75), (2, r120), (3, r160)]

{-
    = Refresh60 -> Refresh60
    | Refresh61to74 -> Refresh75
    | Refresh75 -> Refresh75
    | Refresh76to99 -> Refresh75
    | Refresh100 -> Refresh120to144
    | Refresh120 -> Refresh120to144
    | Refresh144 -> Refresh120to144
    | Refresh145toMore -> Refresh165toMore

    = Refresh60
    | Refresh75
    | Refresh120to144
    | Refresh165toMore
-}

-- example
-- instance Serialise ModelVersion where
--     encode = encodeModelVersion
--     decode = decodeModelVersion

-- encodeModelVersion :: ModelVersion -> Encoding
-- encodeModelVersion = \case
--     V1 model -> encodeListLen 2 <> encodeWord 0 <> encode model
--     V2 model -> encodeListLen 2 <> encodeWord 1 <> encode model

-- decodeModelVersion :: Decoder s ModelVersion
-- decodeModelVersion = do
--     len <- decodeListLen
--     tag <- decodeWord
--     case (len, tag) of
--         (2, 0) -> V1 <$> decode
--         (2, 1) -> V2 <$> decode
--         -- \^ for backward compatibility
--         _ -> fail "invalid ModelVersion encoding"