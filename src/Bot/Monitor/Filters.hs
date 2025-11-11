{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}

module Bot.Monitor.Filters where

import Codec.Serialise (Serialise (..))
import Codec.Serialise.Decoding
import Codec.Serialise.Encoding
import Control.Applicative (asum)
import Data.Maybe (isNothing)
import Data.Proxy
import Data.Text (Text)
import qualified Data.Text as T
import Data.Vector (Vector, (!), (//))
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as MV
import Data.Word (Word16)
import GHC.Generics (Generic)
import Witch (into)

import qualified Bot.Monitor.Hub as Hub

data MonitorSection = MonitorSection
    { msMonitorFilters :: MonitorFilters
    , msCurrentTab :: MonitorTab
    }
    deriving stock (Eq, Show, Read, Generic)
    deriving anyclass (Serialise)

defaultMonitorSection :: MonitorSection
defaultMonitorSection = MonitorSection defaultMonitorFilters MonitorTabBrand

data MonitorFilters = MonitorFilters
    { mpScreenBrand :: Vector (Maybe ScreenBrand)
    , mpPanelType :: Vector (Maybe PanelType)
    , mpAspectRatio :: Vector (Maybe AspectRatio)
    , mpRefreshRate :: Vector (Maybe RefreshRate)
    , mpScreenResolution :: Vector (Maybe ScreenResolution)
    , mpScreenSize :: Vector (Maybe ScreenSize)
    , mpPrice :: Vector (Maybe Price)
    }
    deriving stock (Eq, Show, Read, Generic)

-- deriving anyclass (Serialise)

instance Serialise MonitorFilters where
    encode = encodeMonitorFilters
    decode = decodeMonitorFilters

encodeMonitorFilters :: MonitorFilters -> Encoding
encodeMonitorFilters (MonitorFilters brand panel ratio rate resolution size price) =
    encodeListLen 8
        <> encodeWord 0
        <> encode brand
        <> encode panel
        <> encode ratio
        <> encode rate
        <> encode resolution
        <> encode size
        <> encode price

decodeMonitorFilters :: Decoder s MonitorFilters
decodeMonitorFilters = do
    len <- decodeListLen
    tag <- decodeWord
    case (len, tag) of
        (7, 0) ->
            MonitorFilters
                <$> decode
                <*> decode
                <*> decode
                <*> decodeRefreshRateVector
                -- \^ for backward compatibility
                <*> decode
                <*> decode
                <*> pure (mkVector (Proxy :: Proxy Price))
        -- \^ for backward compatibility
        (8, 0) ->
            MonitorFilters
                <$> decode
                <*> decode
                <*> decode
                <*> decode
                <*> decode
                <*> decode
                <*> decode
        _ -> fail "invalid MonitorFilters decoding"

decodeRefreshRateVector :: Decoder s (Vector (Maybe RefreshRate))
decodeRefreshRateVector = do
    listLen <- decodeListLen
    case listLen of
        4 -> do
            mRates <- V.replicateM 4 decode
            pure mRates
        8 -> do
            oldRates <- V.replicateM 8 (decode @(Maybe Hub.RefreshRate_V1))
            pure $ mapRefreshRate oldRates
        _ -> fail "invalid refresh rate length"

mapRefreshRate ::
    Vector (Maybe Hub.RefreshRate_V1) -> Vector (Maybe RefreshRate)
mapRefreshRate v =
    let newVec = V.replicate 4 Nothing
        r60 = Refresh60 <$ v ! 0
        r75 = Refresh75 <$ (asum [v ! 1, v ! 2, v ! 3])
        r120 = Refresh120to144 <$ (asum [v ! 4, v ! 5, v ! 6])
        r160 = Refresh165toMore <$ v ! 7
     in newVec // [(0, r60), (1, r75), (2, r120), (3, r160)]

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

defaultMonitorFilters :: MonitorFilters
defaultMonitorFilters =
    MonitorFilters
        { mpScreenBrand = mkVector (Proxy :: Proxy ScreenBrand)
        , mpPanelType = mkVector (Proxy :: Proxy PanelType)
        , mpAspectRatio = mkVector (Proxy :: Proxy AspectRatio)
        , mpRefreshRate = mkVector (Proxy :: Proxy RefreshRate)
        , mpScreenResolution = mkVector (Proxy :: Proxy ScreenResolution)
        , mpScreenSize = mkVector (Proxy :: Proxy ScreenSize)
        , mpPrice = mkVector (Proxy :: Proxy Price)
        }

mkVector :: forall a. (Enum a, Bounded a) => Proxy a -> Vector (Maybe a)
mkVector _ = V.replicate (fromEnum (maxBound :: a) + 1) Nothing

data MonitorParameter
    = Brand ScreenBrand
    | Panel PanelType
    | Ratio AspectRatio
    | Refresh RefreshRate
    | Resolution ScreenResolution
    | Size ScreenSize
    | Price Price
    deriving stock (Eq, Show, Read, Generic)
    deriving anyclass (Serialise)

parseMonitorParameter :: Text -> Maybe MonitorParameter
parseMonitorParameter text = case parameterT of
    "Brand" -> Brand <$> parseScreenBrand subParameterT
    "Panel" -> Panel <$> parsePanelType subParameterT
    "Ratio" -> Ratio <$> parseAspectRatio subParameterT
    "Refresh" -> Refresh <$> parseRefreshRate subParameterT
    "Resolution" -> Resolution <$> parseScreenResolution subParameterT
    "Size" -> Size <$> parseScreenSize subParameterT
    "Price" -> Price <$> parsePrice subParameterT
    _ -> Nothing
    where
        (parameterT, subParameterT) = splitText text

textMonitorParameter :: MonitorParameter -> Text
textMonitorParameter = \case
    Brand p -> "Brand" <> "@" <> textScreenBrand p
    Panel p -> "Panel" <> "@" <> textPanelType p
    Ratio p -> "Ratio" <> "@" <> textAspectRatio p
    Refresh p -> "Refresh" <> "@" <> textRefreshRate p
    Resolution p -> "Resolution" <> "@" <> textScreenResolution p
    Size p -> "Size" <> "@" <> textScreenSize p
    Price p -> "Price" <> "@" <> textPrice p

updateMonitorFilters :: MonitorFilters -> MonitorParameter -> MonitorFilters
updateMonitorFilters monitorFilters parameter = case parameter of
    Brand br ->
        monitorFilters
            { mpScreenBrand = updateParameter br $ mpScreenBrand monitorFilters
            }
    Panel pan ->
        monitorFilters
            { mpPanelType = updateParameter pan $ mpPanelType monitorFilters
            }
    Ratio rat ->
        monitorFilters
            { mpAspectRatio = updateParameter rat $ mpAspectRatio monitorFilters
            }
    Refresh surf ->
        monitorFilters
            { mpRefreshRate = updateParameter surf $ mpRefreshRate monitorFilters
            }
    Resolution res ->
        monitorFilters
            { mpScreenResolution = updateParameter res $ mpScreenResolution monitorFilters
            }
    Size size ->
        monitorFilters
            { mpScreenSize = updateParameter size $ mpScreenSize monitorFilters
            }
    Price price ->
        monitorFilters
            { mpPrice = updateParameter price $ mpPrice monitorFilters
            }
    where
        updateParameter ::
            forall a. (Enum a) => a -> Vector (Maybe a) -> Vector (Maybe a)
        updateParameter p v =
            V.modify
                ( \mv ->
                    MV.modify
                        mv
                        (\mParam -> if isNothing mParam then Just p else Nothing)
                        (fromEnum p)
                )
                v

-- MonitorTab

data MonitorTab
    = MonitorTabBrand
    | MonitorTabPanel
    | MonitorTabRatio
    | MonitorTabRefresh
    | MonitorTabResolution
    | MonitorTabSize
    | MonitorTabPrice
    deriving stock (Eq, Show, Read, Enum, Bounded, Generic)
    deriving anyclass (Serialise)

textMonitorTab :: MonitorTab -> Text
textMonitorTab = \case
    MonitorTabBrand -> "Brand"
    MonitorTabPanel -> "Panel"
    MonitorTabRatio -> "Ratio"
    MonitorTabRefresh -> "Refresh Rate"
    MonitorTabResolution -> "Resolution"
    MonitorTabSize -> "Size"
    MonitorTabPrice -> "Price"

parseMonitorTab :: Text -> Maybe MonitorTab
parseMonitorTab text = case parameterT of
    "Tab" -> case subParameterT of
        "Brand" -> Just MonitorTabBrand
        "Panel" -> Just MonitorTabPanel
        "Ratio" -> Just MonitorTabRatio
        "Refresh Rate" -> Just MonitorTabRefresh
        "Resolution" -> Just MonitorTabResolution
        "Size" -> Just MonitorTabSize
        "Price" -> Just MonitorTabPrice
        _ -> Nothing
    _ -> Nothing
    where
        (parameterT, subParameterT) = splitText text

splitText :: Text -> (Text, Text)
splitText text = (T.takeWhile (/= '@') text, T.takeWhileEnd (/= '@') text)

-- ScreenBrand

data ScreenBrand
    = BrandAOC
    | BrandAsus
    | BrandBenq
    | BrandGigabyte
    | BrandLG
    | BrandMSI
    | BrandPhilips
    | BrandSamsung
    | BrandViewSonic
    deriving stock (Eq, Show, Read, Enum, Bounded, Generic)
    deriving anyclass (Serialise)

textScreenBrand :: ScreenBrand -> Text
textScreenBrand = \case
    BrandAOC -> "AOC"
    BrandAsus -> "Asus"
    BrandBenq -> "Benq"
    BrandGigabyte -> "Gigabyte"
    BrandLG -> "LG"
    BrandMSI -> "MSI"
    BrandPhilips -> "Philips"
    BrandSamsung -> "Samsung"
    BrandViewSonic -> "ViewSonic"

parseScreenBrand :: Text -> Maybe ScreenBrand
parseScreenBrand = \case
    "AOC" -> Just BrandAOC
    "Asus" -> Just BrandAsus
    "Benq" -> Just BrandBenq
    "Gigabyte" -> Just BrandGigabyte
    "LG" -> Just BrandLG
    "MSI" -> Just BrandMSI
    "Philips" -> Just BrandPhilips
    "Samsung" -> Just BrandSamsung
    "ViewSonic" -> Just BrandViewSonic
    _ -> Nothing

-- ScreenSize

data ScreenSize
    = Size21_5to24
    | Size24_5to27
    | Size27to29_5
    | Size31_5to35
    | Size35_1toMore
    deriving stock (Eq, Show, Read, Enum, Bounded, Generic)
    deriving anyclass (Serialise)

textScreenSize :: ScreenSize -> Text
textScreenSize = \case
    Size21_5to24 -> "21.5 - 24”"
    Size24_5to27 -> "24.5 - 27”"
    Size27to29_5 -> "27 - 29.5”"
    Size31_5to35 -> "31.5 - 35”"
    Size35_1toMore -> "> 35.1”"

parseScreenSize :: Text -> Maybe ScreenSize
parseScreenSize = \case
    "21.5 - 24”" -> Just Size21_5to24
    "24.5 - 27”" -> Just Size24_5to27
    "27 - 29.5”" -> Just Size27to29_5
    "31.5 - 35”" -> Just Size31_5to35
    "> 35.1”" -> Just Size35_1toMore
    _ -> Nothing

-- AspectRatio

data AspectRatio
    = Wide9 -- 16:9
    | Wide10 -- 16:10
    | UltraWide -- 21:9
    | SuperWide -- 32:9
    deriving stock (Eq, Show, Read, Enum, Bounded, Generic)
    deriving anyclass (Serialise)

textAspectRatio :: AspectRatio -> Text
textAspectRatio = \case
    Wide9 -> "16:9"
    Wide10 -> "16:10"
    UltraWide -> "21:9"
    SuperWide -> "32:9"

parseAspectRatio :: Text -> Maybe AspectRatio
parseAspectRatio = \case
    "16:9" -> Just Wide9
    "16:10" -> Just Wide10
    "21:9" -> Just UltraWide
    "32:9" -> Just SuperWide
    _ -> Nothing

-- ScreenResolution

data ScreenResolution
    = HD -- 1366×768
    | FHD -- 1080p 1920×1080
    | WFHD -- 2560x1080
    | QHD -- 2K, 1440p, 2560×1440
    | UHD -- 4K, 2160p, 3840×2160
    deriving stock (Eq, Show, Read, Enum, Bounded, Generic)
    deriving anyclass (Serialise)

data ScreenResolutionDetail = ScreenResolutionDetail
    { srdSymbol :: ScreenResolution
    , srdWidth :: Word16
    , srdHeight :: Word16
    }
    deriving (Eq, Show, Read)

textScreenResolutionDetail :: ScreenResolutionDetail -> Text
textScreenResolutionDetail (ScreenResolutionDetail name w h) =
    into @Text $ show name <> " " <> show w <> "×" <> show h

screenResolutionDetail :: ScreenResolution -> ScreenResolutionDetail
screenResolutionDetail = \case
    HD -> ScreenResolutionDetail HD 1366 768
    FHD -> ScreenResolutionDetail FHD 1920 1080
    WFHD -> ScreenResolutionDetail WFHD 2560 1080
    QHD -> ScreenResolutionDetail QHD 2560 1440
    UHD -> ScreenResolutionDetail UHD 3840 2160

textScreenResolution :: ScreenResolution -> Text
textScreenResolution = \case
    HD -> "HD"
    FHD -> "FHD"
    WFHD -> "WFHD"
    QHD -> "QHD"
    UHD -> "UHD"

parseScreenResolution :: Text -> Maybe ScreenResolution
parseScreenResolution = \case
    "HD" -> Just HD
    "FHD" -> Just FHD
    "WFHD" -> Just WFHD
    "QHD" -> Just QHD
    "UHD" -> Just UHD
    _ -> Nothing

-- PanelType

data PanelType
    = IPS
    | OLED
    | MiniLED
    | TN
    | VA
    deriving stock (Eq, Show, Read, Enum, Bounded, Generic)
    deriving anyclass (Serialise)

textPanelType :: PanelType -> Text
textPanelType = \case
    IPS -> "IPS"
    OLED -> "OLED"
    MiniLED -> "Mini-LED"
    TN -> "TN"
    VA -> "VA"

parsePanelType :: Text -> Maybe PanelType
parsePanelType = \case
    "IPS" -> Just IPS
    "Mini-LED" -> Just MiniLED
    "OLED" -> Just OLED
    "TN" -> Just TN
    "VA" -> Just VA
    _ -> Nothing

-- ScreenSurface

-- data ScreenSurface
--     = Matte
--     | Glossy
--     | AntiGlare
--     deriving stock (Eq, Show, Read, Enum, Bounded, Generic)
-- deriving anyclass (Serialise)

-- textScreenSurface :: ScreenSurface -> Text
-- textScreenSurface = \case
--     Matte -> "Matte"
--     Glossy -> "Glossy"
--     AntiGlare -> "AntiGlare"

-- parseScreenSurface :: Text -> Maybe ScreenSurface
-- parseScreenSurface = \case
--     "Matte" -> Just Matte
--     "Glossy" -> Just Glossy
--     "AntiGlare" -> Just AntiGlare
--     _ -> Nothing

-- RefreshRate

data RefreshRate
    = Refresh60
    | Refresh75
    | Refresh120to144
    | Refresh165toMore
    deriving stock (Eq, Show, Read, Enum, Bounded, Generic)
    deriving anyclass (Serialise)

textRefreshRate :: RefreshRate -> Text
textRefreshRate = \case
    Refresh60 -> "60 Hz"
    Refresh75 -> "75 Hz"
    Refresh120to144 -> "120 - 144 Hz"
    Refresh165toMore -> "> 165 Hz"

parseRefreshRate :: Text -> Maybe RefreshRate
parseRefreshRate = \case
    "60 Hz" -> Just Refresh60
    "75 Hz" -> Just Refresh75
    "120 - 144 Hz" -> Just Refresh120to144
    "> 165 Hz" -> Just Refresh165toMore
    _ -> Nothing

-- Price

data Price
    = PriceLess200K
    | Price200Kto400K
    | Price400Kto600K
    | Price600Kto1M
    | Price1MtoMore
    deriving stock (Eq, Show, Read, Enum, Bounded, Generic)
    deriving anyclass (Serialise)

textPrice :: Price -> Text
textPrice = \case
    PriceLess200K -> "less $200.000"
    Price200Kto400K -> "$200.000 - 400.000"
    Price400Kto600K -> "$400.000 - 600.000"
    Price600Kto1M -> "$600.000 - 1.000.000"
    Price1MtoMore -> "more $1.000.000"

parsePrice :: Text -> Maybe Price
parsePrice = \case
    "less $200.000" -> Just PriceLess200K
    "$200.000 - 400.000" -> Just Price200Kto400K
    "$400.000 - 600.000" -> Just Price400Kto600K
    "$600.000 - 1.000.000" -> Just Price600Kto1M
    "more $1.000.000" -> Just Price1MtoMore
    _ -> Nothing

-- Result types

data MonitorResult = MonitorResult
    { mrTitle :: Text
    , mrSpec :: Text
    , mrResume :: [Text]
    , mrShopList :: [(Text, Text, Text, Text)]
    }
    deriving (Eq, Show, Read)
