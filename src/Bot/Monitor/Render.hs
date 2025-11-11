module Bot.Monitor.Render where

import qualified Data.List as List
import Data.Maybe (catMaybes, isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Vector (Vector)
import qualified Data.Vector as V
import Data.Word
import Telegram.Bot.API
import Telegram.Bot.Simple
import Witch (into)

import Bot.Monitor.Filters
import Bot.Types
import Util

renderMenu :: Model -> InlineKeyboardMarkup
renderMenu model = case mFilters model of
    FMonitor ms -> renderMonitorMenu ms
    FSmartphone -> InlineKeyboardMarkup []
    NoFilters -> InlineKeyboardMarkup []

-- Monitor section

renderMonitorMenu :: MonitorSection -> InlineKeyboardMarkup
renderMonitorMenu ms@(MonitorSection params tab) =
    InlineKeyboardMarkup
        $ tabRows
            <> renderMonitorParams ms
            <> [
                   [ actionButton "⬆️ PRODUCTS" ProductAction
                   , actionButton "🔄 RESET" MonitorResetClickAction
                   ]
               , [actionButton "🫡 APPLY" ResultApplyAction]
               ]
    where
        tabRows = splitBySizes [3, 2, 2] $ renderMonitorTab params tab

splitBySizes :: [Int] -> [a] -> [[a]]
splitBySizes [] _ = []
splitBySizes (n : ns) xs =
    let (group, rest) = splitAt n xs
     in group : splitBySizes ns rest

-- Tabs

renderMonitorTab :: MonitorFilters -> MonitorTab -> [InlineKeyboardButton]
renderMonitorTab filters currentTab =
    let tabs = enumFromTo minBound maxBound
        checkTabUsed acc mParam = if isJust mParam then acc || isJust mParam else acc
        isTabUsed t = case t of
            MonitorTabBrand -> V.foldl' checkTabUsed False $ mpScreenBrand filters
            MonitorTabPanel -> V.foldl' checkTabUsed False $ mpPanelType filters
            MonitorTabRatio -> V.foldl' checkTabUsed False $ mpAspectRatio filters
            MonitorTabRefresh -> V.foldl' checkTabUsed False $ mpRefreshRate filters
            MonitorTabResolution -> V.foldl' checkTabUsed False $ mpScreenResolution filters
            MonitorTabSize -> V.foldl' checkTabUsed False $ mpScreenSize filters
            MonitorTabPrice -> V.foldl' checkTabUsed False $ mpPrice filters
     in flip map tabs $ \tab ->
            let tabT = textMonitorTab tab
                emoji = case (tab == currentTab, isTabUsed tab) of
                    (True, _) -> "🔵"
                    (False, False) -> ""
                    (False, True) -> "✔️"
             in actionButton
                    (emoji <~> tabT)
                    (MonitorFilterClickAction $ "Tab" <> "@" <> tabT)


productMenu :: InlineKeyboardMarkup
productMenu =
    InlineKeyboardMarkup
        [
            [ actionButton "🖥 Monitors" SectionMonitorClickAction
            , actionButton "💾 HDD/SSD" SectionStorageClickAction
            ]
        ]

returnProductMenu :: InlineKeyboardMarkup
returnProductMenu =
    InlineKeyboardMarkup
        [
            [ actionButton "⬅️ Back" ProductAction
            ]
        ]

-- Filters

renderMonitorParams :: MonitorSection -> [[InlineKeyboardButton]]
renderMonitorParams (MonitorSection filters tab) = case tab of
    MonitorTabBrand -> renderMonitorParam (mpScreenBrand filters) textScreenBrand Brand
    MonitorTabPanel -> renderMonitorParam (mpPanelType filters) textPanelType Panel
    MonitorTabRatio -> renderMonitorParam (mpAspectRatio filters) textAspectRatio Ratio
    MonitorTabRefresh -> renderMonitorParam (mpRefreshRate filters) textRefreshRate Refresh
    MonitorTabResolution ->
        renderMonitorParam
            (mpScreenResolution filters)
            (textScreenResolutionDetail . screenResolutionDetail)
            Resolution
    MonitorTabSize -> renderMonitorParam (mpScreenSize filters) textScreenSize Size
    MonitorTabPrice -> renderMonitorParam (mpPrice filters) textPrice Price

renderMonitorParam ::
    forall a.
    (Enum a, Bounded a) =>
    Vector (Maybe a)
    -> (a -> Text)
    -> (a -> MonitorParameter)
    -> [[InlineKeyboardButton]]
renderMonitorParam vec textParam constructor =
    let allParams = enumFromTo minBound maxBound
        states = V.toList vec
        zipped = zipWith renderOne allParams states
        renderOne param = \case
            Nothing -> ("⬜️", param)
            Just _ -> ("🟦", param)
     in flip map zipped $ \(emoji, param) ->
            [ actionButton
                (emoji <~> textParam param)
                (MonitorFilterClickAction $ textMonitorParameter $ constructor param)
            ]

-- Filter message

renderModelMessage :: Model -> Text
renderModelMessage model = case mFilters model of
    FMonitor ms -> renderMonitorMessage ms
    FSmartphone -> storageMsg
    NoFilters -> productMessage

productMessage :: Text
productMessage =
    T.unlines
        [ "Greetings! I am Texpartes Bot ⚙️, your assistant for finding computer products from Argentinian retailers."
        , ""
        , "I help you discover the best prices by filtering products based on various parameters. Save time and avoid manually searching through multiple stores."
        , "News and feedback are available in @texpartes"
        , ""
        , "Select a product, and let me find the lowest price for you!"
        ]

storageMsg :: Text
storageMsg = T.unlines ["🚧 The section is under construction..."]

getParamList :: MonitorSection -> [Text]
getParamList (MonitorSection filters _) =
    catMaybes [brands, panels, ratios, refresh, resolutions, sizes, price]
    where
        brands = textParamList MonitorTabBrand textScreenBrand mpScreenBrand filters
        sizes = textParamList MonitorTabSize textScreenSize mpScreenSize filters
        ratios = textParamList MonitorTabRatio textAspectRatio mpAspectRatio filters
        resolutions =
            textParamList
                MonitorTabResolution
                textScreenResolution
                mpScreenResolution
                filters
        panels = textParamList MonitorTabPanel textPanelType mpPanelType filters
        refresh = textParamList MonitorTabRefresh textRefreshRate mpRefreshRate filters
        price = textParamList MonitorTabPrice textPrice mpPrice filters

renderMonitorMessage :: MonitorSection -> Text
renderMonitorMessage ms =
    let chosenFilters = getParamList ms
     in T.unlines
            $ ["🖥 Monitors\n"]
                <> if null chosenFilters
                    then ["💤 No filters chosen"]
                    else ["📝 Chosen filters:"] <> map ("📌" <~>) chosenFilters

textParamList ::
    MonitorTab
    -> (a -> Text)
    -> ( MonitorFilters
         -> Vector (Maybe a)
       )
    -> MonitorFilters
    -> Maybe Text
textParamList tabName textParams extractFilter fs =
    let paramsT = T.intercalate ", " $ mapMaybe (fmap textParams) $ V.toList $ extractFilter fs
     in if T.null paramsT
            then Nothing
            else Just $ textMonitorTab tabName <> ":" <~> paramsT

-- Result menu

renderResultMenu ::
    Maybe (ResultDirection, Word8, Word8) -> InlineKeyboardMarkup
renderResultMenu Nothing =
    InlineKeyboardMarkup
        $ topResultMenu
            <> [[actionButton "- 1 -" (DoNothingAction "renderResultMenu: one page")]]
renderResultMenu (Just (direction, current, pages)) = case direction of
    Both ->
        InlineKeyboardMarkup
            $ topResultMenu
                <> [
                       [ actionButton back ResultBackAction
                       , actionButton currentTotal $ DoNothingAction "renderResultMenu: currentTotal"
                       , actionButton next ResultNextAction
                       ]
                   ]
    Back ->
        InlineKeyboardMarkup
            $ topResultMenu
                <> [
                       [ actionButton back ResultBackAction
                       , actionButton currentTotal $ DoNothingAction "renderResultMenu: currentTotal"
                       ]
                   ]
    Next ->
        InlineKeyboardMarkup
            $ topResultMenu
                <> [
                       [ actionButton currentTotal $ DoNothingAction "renderResultMenu: currentTotal"
                       , actionButton next ResultNextAction
                       ]
                   ]
    where
        back :: Text
        back =
            "⬅️ BACK"
                <~> "("
                <> (into @Text $ show $ current - 1)
                <> ")"
        next :: Text
        next =
            "("
                <> (into @Text $ show $ current + 1)
                <> ") "
                <> "NEXT ➡️"
        currentTotal :: Text
        currentTotal =
            "-"
                <~> into @Text (show current)
                <> "/"
                <> into @Text (show pages)
                <~> "-"

topResultMenu :: [[InlineKeyboardButton]]
topResultMenu =
    [
        [ actionButton "⏫ PRODUCTS" $ ProductAction
        , actionButton "⬆️ FILTERS" $ SectionMonitorClickAction
        ]
    ]

-- Result message

renderResultMessages :: Filters -> Either Text [MonitorResult] -> Text
renderResultMessages fs = \case
    Left t -> paramsT <> "\n\n" <> t
    Right rs ->
        paramsT
            <> "\n"
            <> T.replicate 30 "_"
            <> "\n\n"
            <> T.intercalate
                ("\n\n" <> T.replicate 25 "-" <> "\n\n")
                (map renderResultMessage rs)
    where
        paramsT :: Text
        paramsT = case fs of
            FMonitor ms ->
                let paramList = getParamList ms
                 in if null paramList
                        then "Filters are not chosen"
                        else "📝 Search filters:\n" <> "🟦" <~> T.intercalate " • " paramList
            _ -> "" -- should never happen

renderResultMessage :: MonitorResult -> Text
renderResultMessage (MonitorResult title specUrl resume shops) =
    "🖥"
        <~> title
        <~> official
        <> "\n🔹"
        <~> resumeF
        <> "\n\n"
        <> "💰 Prices:\n"
        <> prices
    where
        official = "[" <> mkHtmlLink "Specs" specUrl <> "]"
        resumeF = T.intercalate " • " resume
        showWinner (symbol, price, name, url) =
            " •" <~> symbol <> price <~> mkHtmlLink name url <~> "🥇"
        showCommon (symbol, price, name, url) =
            " •" <~> symbol <> price <~> mkHtmlLink name url
        prices = case List.uncons shops of
            Nothing -> "The prices were not found"
            Just (first, rest) ->
                if null rest
                    then showCommon first
                    else T.intercalate "\n" (showWinner first : map showCommon rest)

mkHtmlLink :: Text -> Text -> Text
mkHtmlLink name url = "<a href=\"" <> url <> "\">" <> name <> "</a>"
