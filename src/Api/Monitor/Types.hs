{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NamedFieldPuns #-}

{-
API types to communicate with core API
-}

module Api.Monitor.Types where

import Data.Aeson
import Data.List (sortOn)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Format.Numbers
import qualified Data.Vector as V
import Data.Word
import GHC.Generics
import Witch (into)

import Bot.Monitor.Filters
import Util

-- Request

data MonitorRequest = MonitorRequest
    { mreqFilters :: MonitorFilterRequest
    , mreqPagination :: PaginationRequest
    , mreqSession :: SessionRequest
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON MonitorRequest where
    toJSON = genericToJSON defaultOptions {fieldLabelModifier = lower1 . drop 4}

data MonitorFilterRequest = MonitorFilterRequest
    { mfrBrand :: Maybe [Text]
    , mfrPanel :: Maybe [Text]
    , mfrRatio :: Maybe [Text]
    , mfrRefreshRate :: Maybe [RefreshRange]
    , mfrResolution :: Maybe [Text]
    , mfrSize :: Maybe [ScreenSizeRange]
    , mfrPrice :: Maybe [PriceRange]
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON MonitorFilterRequest where
    toJSON =
        genericToJSON
            defaultOptions
                { fieldLabelModifier = camelTo2 '_' . lower1 . drop 3
                , omitNothingFields = True
                }

toMonitorFilterRequest :: MonitorFilters -> MonitorFilterRequest
toMonitorFilterRequest monitorFilters =
    MonitorFilterRequest
        { mfrBrand =
            toM $ mapMaybe (fmap textScreenBrand) $ V.toList $ mpScreenBrand monitorFilters
        , mfrPanel =
            toM $ mapMaybe (fmap textPanelType) $ V.toList $ mpPanelType monitorFilters
        , mfrRatio =
            toM $ mapMaybe (fmap textAspectRatio) $ V.toList $ mpAspectRatio monitorFilters
        , mfrRefreshRate =
            toM
                $ mapMaybe (fmap screenRefreshRange)
                $ V.toList
                $ mpRefreshRate monitorFilters
        , mfrResolution =
            toM
                $ mapMaybe (fmap textResolutionReq)
                $ V.toList
                $ mpScreenResolution monitorFilters
        , mfrSize =
            toM $ mapMaybe (fmap screenSizeToRange) $ V.toList $ mpScreenSize monitorFilters
        , mfrPrice =
            toM $ mapMaybe (fmap priceRange) $ V.toList $ mpPrice monitorFilters
        }
    where
        toM [] = Nothing
        toM list = Just list
        textResolutionReq sr =
            let (ScreenResolutionDetail _ w h) = screenResolutionDetail sr
             in into @Text $ show w <> "x" <> show h

-- ScreenSizeRange

data ScreenSizeRange = ScreenSizeRange
    { srrFrom :: (Word8, Maybe Word8)
    , srrTo :: (Word8, Maybe Word8)
    }
    deriving stock (Eq, Show)

instance ToJSON ScreenSizeRange where
    toJSON ScreenSizeRange {srrFrom, srrTo} =
        object
            [ "from" .= toFloat srrFrom
            , "to" .= toFloat srrTo
            ]

toFloat :: (Word8, Maybe Word8) -> Float
toFloat (w, mDecimal) = case mDecimal of
    Nothing -> into @Float w
    Just d -> (into @Float w) + (into @Float d) / 10

screenSizeToRange :: ScreenSize -> ScreenSizeRange
screenSizeToRange size = case size of
    Size21_5to24 -> ScreenSizeRange (21, Just 5) (24, Nothing)
    Size24_5to27 -> ScreenSizeRange (24, Just 5) (27, Nothing)
    Size27to29_5 -> ScreenSizeRange (27, Nothing) (29, Just 5)
    Size31_5to35 -> ScreenSizeRange (31, Just 5) (35, Nothing)
    Size35_1toMore -> ScreenSizeRange (35, Just 1) (255, Nothing)

-- RefreshRange

data RefreshRange = RefreshRange
    { rrFrom :: Word16
    , rrTo :: Word16
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON RefreshRange where
    toJSON = genericToJSON defaultOptions {fieldLabelModifier = lower1 . drop 2}

screenRefreshRange :: RefreshRate -> RefreshRange
screenRefreshRange size = case size of
    Refresh60 -> RefreshRange 60 60
    Refresh75 -> RefreshRange 75 75
    Refresh120to144 -> RefreshRange 120 144
    Refresh165toMore -> RefreshRange 165 600

-- Price

data PriceRange = PriceRange
    { priceFrom :: Word32
    , priceTo :: Word32
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON PriceRange where
    toJSON = genericToJSON defaultOptions {fieldLabelModifier = lower1 . drop 5}

priceRange :: Price -> PriceRange
priceRange size = case size of
    PriceLess200K -> PriceRange 1 200000
    Price200Kto400K -> PriceRange 200001 400000
    Price400Kto600K -> PriceRange 400001 600000
    Price600Kto1M -> PriceRange 600001 1000000
    Price1MtoMore -> PriceRange 1000001 20000000

-- Other

data SessionRequest = SessionRequest
    { sessionUserId :: Word32
    , sessionUserHash :: Text
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON SessionRequest where
    toJSON =
        genericToJSON
            defaultOptions {fieldLabelModifier = camelTo2 '_' . lower1 . drop 7}

data PaginationRequest = PaginationRequest
    { prPage :: Word8
    , prPageSize :: Word8
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON PaginationRequest where
    toJSON =
        genericToJSON
            defaultOptions {fieldLabelModifier = camelTo2 '_' . lower1 . drop 2}

-- Response

data MonitorResponse = MonitorResponse
    { mresItems :: [MonitorItemResponse]
    , mresPagination :: PaginationResponse
    , mresSession :: SessionResponse
    }
    deriving stock (Eq, Show, Generic)

instance FromJSON MonitorResponse where
    parseJSON = genericParseJSON defaultOptions {fieldLabelModifier = lower1 . drop 4}

data SessionResponse = SessionResponse
    { sresUserId :: Word
    }
    deriving stock (Eq, Show, Generic)

instance FromJSON SessionResponse where
    parseJSON =
        genericParseJSON
            defaultOptions
                { fieldLabelModifier = camelTo2 '_' . lower1 . drop 4
                }

data PaginationResponse = PaginationResponse
    { presPage :: Word8
    , presPageSize :: Word8
    , presPages :: Word8
    , presTotal :: Word16
    }
    deriving stock (Eq, Show, Generic)

instance FromJSON PaginationResponse where
    parseJSON =
        genericParseJSON
            defaultOptions
                { fieldLabelModifier = camelTo2 '_' . lower1 . drop 4
                }

data MonitorItemResponse = MonitorItemResponse
    { itemAspectRatio :: Maybe Text
    , itemBrand :: Maybe Text
    , itemId :: Maybe Word32
    , itemPanelType :: Maybe Text
    , itemRefreshRate :: Maybe Text
    , itemResolution :: Maybe ResolutionResponse
    , itemShops :: Maybe [ShopResponse]
    , itemSize :: Maybe Text
    , itemTitle :: Maybe Text
    , itemUrl :: Maybe Text
    }
    deriving stock (Eq, Show, Generic)

toMonitorResult :: MonitorItemResponse -> MonitorResult
toMonitorResult MonitorItemResponse {..} =
    MonitorResult
        { mrTitle = fromMaybe "" itemTitle
        , mrSpec = fromMaybe "https://texpartes.com" itemUrl
        , mrResume = resumeList
        , mrShopList =
            map mkShopResume $ sortOn (priceValue . shopPrice) $ fromMaybe [] itemShops
        }
    where
        resumeList =
            mapMaybe
                (\mText -> (\t -> if T.null t then Nothing else Just t) =<< mText)
                [ itemSize
                , rrName <$> itemResolution
                , itemPanelType
                , itemRefreshRate
                , itemAspectRatio
                ]
        mkShopResume :: ShopResponse -> (Text, Text, Text, Text)
        mkShopResume shop =
            let price = prettyF (PrettyCfg 0 (Just '.') '.') $ priceValue $ shopPrice shop
             in (priceSymbol $ shopPrice shop, price, shopShopName shop, shopUrl shop)

instance FromJSON MonitorItemResponse where
    parseJSON =
        genericParseJSON
            defaultOptions
                { fieldLabelModifier = camelTo2 '_' . lower1 . drop 4
                , omitNothingFields = True
                }

data ShopResponse = ShopResponse
    { shopShopName :: Text
    , shopUrl :: Text
    , shopPrice :: PriceResponse
    }
    deriving stock (Eq, Show, Generic)

instance FromJSON ShopResponse where
    parseJSON =
        genericParseJSON
            defaultOptions
                { fieldLabelModifier = camelTo2 '_' . lower1 . drop 4
                }

data PriceResponse = PriceResponse
    { priceCode :: Text
    , priceSymbol :: Text
    , priceValue :: Float
    }
    deriving stock (Eq, Show, Generic)

instance FromJSON PriceResponse where
    parseJSON = genericParseJSON defaultOptions {fieldLabelModifier = lower1 . drop 5}

data ResolutionResponse = ResolutionResponse
    { rrName :: Text
    , rrValue :: Text
    }
    deriving stock (Eq, Show, Generic)

instance FromJSON ResolutionResponse where
    parseJSON = genericParseJSON defaultOptions {fieldLabelModifier = lower1 . drop 2}
