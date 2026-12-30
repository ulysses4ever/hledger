{-|
Most of the definition of the web app is here.
In the usual Yesod style, this defines the web app's core types and configuration,
and then Application.hs completes the job.
-}

{-# OPTIONS_GHC -fno-warn-orphans  #-}
{-# LANGUAGE FlexibleInstances     #-}
{-# LANGUAGE LambdaCase            #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns        #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE QuasiQuotes           #-}
{-# LANGUAGE TemplateHaskell       #-}
{-# LANGUAGE TupleSections         #-}
{-# LANGUAGE TypeFamilies          #-}
{-# LANGUAGE ViewPatterns          #-}

module Hledger.Web.App where

import Control.Applicative ((<|>))
import Control.Monad (filterM, forM_, guard, join, mfilter, when, unless)
-- import Control.Monad.Except (runExceptT)  -- now re-exported by Hledger
import Data.Bifunctor (first)
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Builder (toLazyByteString)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.Char (GeneralCategory(CurrencySymbol), generalCategory, isDigit)
import Data.Either (partitionEithers)
import Data.Foldable (for_)
import Data.Map qualified as M
import Data.Traversable (for)
import Data.IORef (IORef, readIORef, writeIORef)
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Calendar (Day)
import Network.HTTP.Conduit (Manager)
import Network.HTTP.Types (decodePath, encodePath, queryTextToQuery, queryToQueryText, status403)
import Network.Wai (requestHeaders)
import Network.Wai.Parse (lbsBackEnd)
import System.Directory (XdgDirectory (..), createDirectoryIfMissing,
                         doesFileExist, getXdgDirectory)
import System.Entropy (getEntropy)
import System.FilePath (takeFileName, (</>))
import Text.Blaze (Markup)
import Text.Hamlet (hamletFile)
import Text.Read (readMaybe)
import Yesod
import Yesod.Default.Config
import Yesod.Form.I18n.Chinese (chineseFormMessage)
import Yesod.Form.I18n.German (germanFormMessage)
import Yesod.Form.I18n.Russian (russianFormMessage)
import Yesod.Form.I18n.Spanish (spanishFormMessage)

import Hledger.Utils.I18n (Translations(..), i18n, langTagCandidates, resolveLang, tr, trc)
import Hledger
import Hledger.Cli (CliOpts(..), journalReloadIfChanged)
import Hledger.Cli.Commands.Balancesheet (balancesheetSpec)
import Hledger.Cli.Commands.Balancesheetequity (balancesheetequitySpec)
import Hledger.Cli.Commands.Cashflow (cashflowSpec)
import Hledger.Cli.Commands.Incomestatement (incomestatementSpec)
import Hledger.Cli.CompoundBalanceCommand (CompoundBalanceCommandSpec(..))
import Hledger.Web.Settings (Extra(..), widgetFile)
import Hledger.Web.Settings.StaticFiles
import Hledger.Web.WebOptions
import Data.Time (addDays)
import Hledger.Web.Widget.Common (balanceReportAsHtml, removeInacct)
import Data.List (isPrefixOf)

-- | The site argument for your application. This can be a good place to
-- keep settings and values requiring initialization before your application
-- starts running, such as database connections. Every handler will have
-- access to the data present here.
data App = App
    { settings :: AppConfig DefaultEnv Extra
    , getStatic :: WaiSubsite -- ^ The static file serving site (see StaticFiles.hs).
    , httpManager :: Manager
      --
    , appOpts    :: WebOpts
    , appJournal :: IORef Journal
        -- ^ the current journal, filtered by the initial command line query
        --   but ignoring any depth limit.
    , appTranslations :: M.Map Text Translations
        -- ^ the translation catalogs available to viewers, by language tag
        --   (built-in and from the user's config directory), loaded at startup.
    , appReceiptBusy :: IORef Int
        -- ^ how many receipt photos are being read now.
    }


-- This is where we define all of the routes in our application. For a full
-- explanation of the syntax, please see:
-- http://www.yesodweb.com/book/handler
--
-- This function does three things:
--
-- * Creates the route datatype AppRoute. Every valid URL in your
--   application can be represented as a value of this type.
-- * Creates the associated type:
--       type instance Route App = AppRoute
-- * Creates the value resourcesApp which contains information on the
--   resources declared below. This is used in Handler.hs by the call to
--   mkYesodDispatch
--
-- What this function does *not* do is create a YesodSite instance for App.
-- AppCreating that instance requires all of the handler functions
-- for our application to be in scope. However, the handler functions
-- usually require access to the AppRoute datatype. Therefore, we
-- split these actions into two functions and place the other in a
-- separate file (Application.hs).
-- mkYesodData defines things like:
--
-- * type Handler = HandlerFor App   -- HandlerT App IO, https://www.yesodweb.com/book/routing-and-handlers#routing-and-handlers_handler_monad
-- * type Widget = WidgetFor App ()  -- WidgetT App IO (), https://www.yesodweb.com/book/widgets
--
mkYesodData "App" $(parseRoutesFile "config/routes")

type AppRoute = Route App
type Form a = Html -> MForm Handler (FormResult a, Widget)

-- Please see the documentation for the Yesod typeclass. There are a number
-- of settings which can be configured by overriding methods here.
instance Yesod App where

  -- Configure the app root, AKA base url, which is prepended to relative hyperlinks.
  -- 1. when a --base-url was specified, use that
  -- 2. otherwise, guess it from request headers, which helps us respond from the same hostname/IP address when accessible via multiple IPs
  -- 3. otherwise, leave it empty (relative links stay relative).
  -- Past issues: #2099, #2100, #2127, #hledger-2024-07-18
  approot
    | hasbaseurl = ApprootMaster (T.pack . base_url_ . appOpts)
    | otherwise  = guessApprootOr (ApprootMaster (appRoot . settings))
    where
      hasbaseurl = any ("--base-url" `isPrefixOf`) progArgs
        -- needs unsafePerformIO; does not detect abbreviations like --base

  makeSessionBackend _ = do
    hledgerdata <- getXdgDirectory XdgCache "hledger"
    createDirectoryIfMissing True hledgerdata
    let sessionexpirysecs = 120
    Just <$> defaultClientSessionBackend sessionexpirysecs (hledgerdata </> "hledger-web_client_session_key.aes")

  -- Uploaded files stay in memory, whatever their size (Yesod would write
  -- the larger ones to temporary files): a receipt's photo should not be
  -- left on disk. They are no larger than maximumContentLength, 2 MB.
  fileUpload _ _ = FileUploadMemory lbsBackEnd

  -- defaultLayout :: WidgetFor site () -> HandlerFor site Html
  defaultLayout widget = do

    -- Don't run if server-side UI is disabled.
    -- This single check probably covers all the HTML-returning handlers,
    -- but for now they do the check as well.
    checkServerSideUiEnabled

    master <- getYesod
    here <- fromMaybe RootR <$> getCurrentRoute
    -- the add page is told which page to come back to
    addLink <- addPageLink
    mheading <- cacheGet
    VD{opts, j, qparam, q, qopts, perms, trs} <- getViewData
    msg <- getMessage
    -- a message saying something was done goes by itself (hledger.js);
    -- the mark is read with it, and goes with it
    msgDone <- (== Just "1") <$> lookupSession "msgdone"
    deleteSession "msgdone"
    -- Unless --lang fixes the language: an explicit ?_LANG= choice is
    -- remembered in a cookie, which Yesod's languages reads on later
    -- requests; only a tag naming an available catalog is accepted. And
    -- since the page varies by language, say so for any cache in front of
    -- a shared server.
    unless (langFixed master) $ do
      mlangparam <- lookupGetParam "_LANG"
      for_ (mlangparam >>= \l -> resolveLang (M.keys $ appTranslations master) [l]) $ \l ->
        addHeader "Set-Cookie" $ "_LANG=" <> l <> "; Path=/; Max-Age=31536000; SameSite=Lax"
      addHeader "Vary" "Cookie, Accept-Language"
    let lang = trLang trs
    showSidebar <- shouldShowSidebar
    mcss <- liftIO $ filterM doesFileExist $ maybeToList $ css_ opts
    -- The policy is sent from here rather than from a middleware, so that
    -- the header and the page's script tags always carry the same nonce;
    -- error pages come through here too, in a handler state of their own.
    nonce <- liftIO newCspNonce
    addHeader "Content-Security-Policy" $ cspHeader nonce
    -- In browse mode the page pings the server while it is open (hledger.js);
    -- the body attribute this sets is how the page knows to.
    let browsemode = server_mode_ opts == ServeBrowse

    let rspec = reportspec_ (cliopts_ opts)
        -- Balances are as of today, as on the Accounts page: entries dated
        -- later (recurring ones written ahead) are left out, unless the
        -- search has a date term; only when there are any such entries.
        today = _rsDay rspec
        asOfToday = filterQuery queryIsDateOrDate2 q == Any && any ((> today) . tdate) (jtxns j)
        cutoff = DateSpan Nothing (Just (Exact (addDays 1 today)))
        ropts' = (_rsReportOpts rspec)
          {accountlistmode_ = ALTree  -- force tree mode for sidebar
          ,empty_           = True    -- show zero items by default
          ,interval_        = NoInterval  -- one balance per account, over the search's own span
          ,period_          = if asOfToday then PeriodTo (addDays 1 today) else period_ (_rsReportOpts rspec)
          }
        rspec' = rspec{_rsQuery = if asOfToday then And [q, Date cutoff] else q, _rsReportOpts=ropts'}

    -- The parameters the search form and its clear button keep, so that
    -- a search does not reset the page: a report page's period and
    -- accumulation mode, and the register's mode. The mode is kept only
    -- when it is not the default, as the pages' own links carry it.
    let keepable :: Text -> Text -> Bool
        keepable "accum" v = Just v == keptAccum here
        keepable _       v = not (T.null v)
    keptParams <- fmap catMaybes . for (keptParamNames here) $ \name ->
      fmap (name,) . mfilter (keepable name) <$> lookupGetParam name

    hideEmptyAccts <- hideEmptyAccounts

    -- The top menu's report links keep the search, minus any account term,
    -- which the reports ignore, and a report page's period, as the report
    -- pages' own Report row does.
    let sidebarReports = reportLinkItems $ filter rmInSidebar reportMenu
        sidebarParams =
          [p | p@("period", _) <- keptParams] ++
          [("q", qt) | let qt = T.unwords $ removeInacct qparam, not (T.null qt)]
        journalLink = (JournalR, [p | p@("q", _) <- sidebarParams])
        -- The header names the page: what the page set (the journal's
        -- title, say), else the menu's name for it, else the journal's file,
        -- which goes under the name in small type otherwise.
        fileName = T.pack (takeFileName (journalFilePath j))
        menuName = case here of
          RecurringR -> Just (tr trs "Recurring")
          RecurringNewR -> Just (tr trs "Recurring")
          RecurringRuleR _ -> Just (tr trs "Recurring")
          AddR -> Just (tr trs "Add a transaction")
          ManageR -> Just (tr trs "Manage journal files")
          _ -> listToMaybe [tr trs label | (route, label, _) <- reportLinkItems reportMenu, route == here]
        heading = case mheading of
          Just (PageHeading h) -> h
          Nothing -> fromMaybe fileName menuName
        showFile = heading /= fileName
        -- the add button opens the dialog on the pages that have it, else the add page
        hasModal = here `elem` [JournalR, RegisterR]
        accounts =
          balanceReportAsHtml RegisterR hideEmptyAccts trs j qparam qopts $
          revenuePositive $
          styleAmounts (journalCommodityStylesWith HardRounding j) $
          balanceReport rspec' j
        -- Revenue accounts are shown positive, as the income statement
        -- shows them (hledger keeps them negative). Liabilities keep their
        -- sign: what is owed reads as a minus.
        revenuePositive (items, total) =
          ([(a, d, i, if isRevenue a then maNegate bal else bal) | (a, d, i, bal) <- items], total)
        isRevenue a = (journalAccountType j a <|> accountNameInferType a) == Just Revenue

        topShowmd = if showSidebar then "col-md-4" else "col-any-0" :: Text
        topShowsm = if showSidebar then "col-sm-4" else "" :: Text
        sideShowmd = if showSidebar then "col-md-4" else "col-any-0" :: Text
        sideShowsm = if showSidebar then "col-sm-4" else "" :: Text
        mainShowmd = if showSidebar then "col-md-8" else "col-md-12" :: Text
        mainShowsm = if showSidebar then "col-sm-8" else "col-sm-12" :: Text

        -- The phone's tab bar marks the tab of the page shown; an
        -- account's register is under Accounts.
        onJournal = here `elem` [RootR, JournalR]
        onAccounts = here `elem` [BalancesheetR, BalancesheetequityR, BalanceR, RegisterR]
        onAdd = here == AddR
        onReports = here `elem` [BreakdownR, IncomestatementR, CashflowR]
        searching = not $ T.null $ T.unwords $ removeInacct qparam

    -- We break up the default layout into two components:
    -- default-layout is the contents of the body tag, and
    -- default-layout-wrapper is the entire page. Since the final
    -- value passed to hamletToRepHtml cannot be a widget, this allows
    -- you to use normal widget features in default-layout.
    render <- getUrlRenderParams
    pc <- widgetToPageContent $ do
      addStylesheet $ StaticR css_bootstrap_min_css
      -- load these things early, in HEAD:
      -- jquery is here only because flot (the register chart) needs it.
      toWidgetHead [hamlet|
        <script type="text/javascript" src="@{StaticR js_jquery_min_js}">
      |]
      addScript $ StaticR js_jquery_flot_min_js
      addScript $ StaticR js_jquery_flot_selection_min_js
      addScript $ StaticR js_jquery_flot_time_min_js
      addScript $ StaticR js_jquery_flot_tooltip_min_js
      -- (its own stylesheet and script with the build's stamp, see staticVersion)
      addStylesheetRemote $ render (StaticR hledger_css) [("v", staticVersion)]
      -- An instance's own stylesheet, if one was given with --css and is
      -- there, after hledger-web's own so that its rules win.
      forM_ mcss $ \_ -> addStylesheet CustomCssR
      addScriptRemote $ render (StaticR hledger_js) [("v", staticVersion)]
      $(widgetFile "default-layout")

    withUrlRenderer $(hamletFile "templates/default-layout-wrapper.hamlet")

----------------------------------------------------------------------
-- translations

-- | The translations for a viewer. When hledger-web was started with a
-- --lang naming a language, that one, whatever the viewer asks for.
-- Otherwise the first available one in the viewer's preferences (as listed
-- by Yesod's 'languages': the _LANG query parameter, cookie and session
-- variable, then the Accept-Language header), trying each preference with
-- its subtags dropped before moving on to the next; falling back to English,
-- or with --lang=auto, the language of hledger-web's environment.
translationsFor :: App -> [Lang] -> Translations
translationsFor app@App{appTranslations} langs
  | langFixed app = servertrs
  | otherwise = fromMaybe servertrs $ (`M.lookup` appTranslations) =<< resolveLang (M.keys appTranslations) langs
  where servertrs = translations_ $ _rsReportOpts $ reportspec_ $ cliopts_ $ appOpts app

-- | Was hledger-web started with a --lang naming a language, which then
-- applies to every page? (--lang=auto leaves the choice to each viewer.)
langFixed :: App -> Bool
langFixed = maybe False (/= "auto") . maybestringopt "lang" . rawopts_ . cliopts_ . appOpts

-- | The translations for the current request's language.
requestTranslations :: Handler Translations
requestTranslations = translationsFor <$> getYesod <*> languages

-- | A translatable text, for @_{HMsg "..."}@ in templates and 'setMessageI'.
newtype HMsg = HMsg Text

instance RenderMessage App HMsg where
  renderMessage app langs (HMsg s) = tr (translationsFor app langs) s

-- | Like 'HMsg', with a context disambiguating a short text used in
-- more than one sense, eg @_{HMsgc "column heading" "Total"}@.
data HMsgc = HMsgc Text Text

instance RenderMessage App HMsgc where
  renderMessage app langs (HMsgc ctx s) = trc (translationsFor app langs) ctx s

-- | yesod-form's validation messages, in the request's language when
-- yesod-form ships that language.
instance RenderMessage App FormMessage where
  renderMessage app langs = fromMaybe defaultFormMessage $ listToMaybe
    [ m | c <- langTagCandidates (trLang $ translationsFor app langs), Just m <- [lookup c formMessages] ]
    where
      formMessages =
        [ ("de",      germanFormMessage)
        , ("es",      spanishFormMessage)
        , ("ru",      russianFormMessage)
        , ("zh-Hans", chineseFormMessage)
        ]


----------------------------------------------------------------------
-- content security policy

-- | The Content-Security-Policy sent with every HTML page. Everything loads
-- from our own origin, and the only inline scripts allowed are the ones
-- carrying this response's nonce: the two in default-layout.hamlet and its
-- wrapper. The templates have no inline styles or event handlers, and flot
-- sets its styles through the CSSOM, which the policy does not govern.
-- frame-ancestors stops the pages being framed by another origin
-- (clickjacking of the add and edit forms); the other responses get
-- X-Frame-Options instead, see Application.hs.
--
-- 'self' assumes the static files come from our own origin. If --file-url
-- (extraStaticRoot, #2139) is ever re-enabled, that origin has to be added
-- to default-src as well, or every page will lose its styles and scripts.
cspHeader :: Text -> Text
cspHeader nonce = T.intercalate "; "
  [ "default-src 'self'"
  , "script-src 'self' 'nonce-" <> nonce <> "'"
  , "object-src 'none'"
  , "base-uri 'self'"
  , "form-action 'self'"
  , "frame-ancestors 'self'"
  ]

-- | A nonce for the policy above: 16 random bytes, base64 encoded.
newCspNonce :: IO Text
newCspNonce = TE.decodeUtf8 . B64.encode <$> getEntropy 16

----------------------------------------------------------------------
-- template and handler utilities

-- view data, used by the add form and handlers
-- XXX Parameter p - show/hide postings

-- | A bundle of data useful for hledger-web request handlers and templates.
data ViewData = VD
  { opts  :: WebOpts    -- ^ the command-line options at startup
  , today :: Day        -- ^ today's date (for queries containing relative dates)
  , j     :: Journal    -- ^ the up-to-date parsed unfiltered journal    -- XXX rename
  , qparam :: Text       -- ^ the current "q" request parameter
  , q     :: Query      -- ^ a query parsed from the q parameter
  , qopts :: [QueryOpt] -- ^ query options parsed from the q parameter
  , perms :: [Permission]  -- ^ permissions enabled for this request (by --allow and/or X-Sandstorm-Permissions)
  , trs   :: Translations  -- ^ translations for this request's language
  } deriving (Show)

instance Show Text.Blaze.Markup where show _ = "<blaze markup>"

-- | Gather data used by handlers and templates in the current request.
getViewData :: Handler ViewData
getViewData = do
  App{
    appOpts=opts0@WebOpts{ cliopts_=copts@CliOpts{ reportspec_=rspec@ReportSpec{_rsReportOpts, _rsQuery} } },
    appJournal
  } <- getYesod
  -- Today: the date --today gave, or else this request's, so that a server
  -- left running moves on with the calendar (to a new month, say).
  today <- case maybestringopt "today" (rawopts_ copts) of
    Just _  -> return $ _rsDay rspec
    Nothing -> liftIO getCurrentDay
  -- the request's language, applied to the options too so that any
  -- report text rendered by hledger-lib matches the page
  trs <- requestTranslations
  let opts = opts0{cliopts_ = copts{reportspec_ = rspec{_rsReportOpts = _rsReportOpts{translations_ = trs}}}}

  -- try to read the latest journal content, keeping the old content
  -- if there's an error
  (j, mjerr) <- getCurrentJournal
                appJournal
                copts{reportspec_=rspec{_rsReportOpts=_rsReportOpts{no_elide_=True}}}
                today

  -- Get the query specified by the q request parameter, or no query if this fails.
  -- A bare word in it finds the word in any field (find:), as a search box
  -- is expected to, and a number an amount; hledger's own terms (desc:,
  -- inacct:, date:...) are as written.
  qparam <- fromMaybe "" <$> lookupGetParam "q"
  (q1, qopts, mqerr) <- do
    case searchQuery today qparam of
      Right (q0, qopts) -> return (q0, qopts, Nothing)
      Left err         -> return (Any, [], Just err)
  -- To this, add any depth limit from the initial startup query, preserving that.
  let
    initialdepthq = filterQuery queryIsDepth _rsQuery
    q = simplifyQuery $ And [q1, initialdepthq]

  -- if either of the above gave an error, display it
  maybe (pure ()) (setMessage . toHtml) $ mjerr <|> mqerr

  -- find out which permissions are enabled
  perms <- case allow_ opts of
    -- if started with --allow=sandstorm, take permissions from X-Sandstorm-Permissions header
    SandstormAccess -> do
      let h = "X-Sandstorm-Permissions"
      hs <- fmap (BC.split ',' . snd) . filter ((== h) . fst) . requestHeaders <$> waiRequest
      fmap join . for (join hs) $ \x -> case parsePermission x of
        Left  e -> [] <$ addMessage "" ("Unknown permission: " <> toHtml e)
        Right p -> pure [p]
    -- otherwise take them from the access level specified by --allow's access level
    cliaccess -> pure $ accessLevelToPermissions cliaccess

  return VD{opts, today, j, qparam, q, qopts, perms, trs}

checkServerSideUiEnabled :: Handler ()
checkServerSideUiEnabled = do
  VD{opts=WebOpts{server_mode_}} <- getViewData
  when (server_mode_ == ServeJson) $
    -- this one gives 500 internal server error when called from defaultLayout:
    --  permissionDenied "server-side UI is disabled due to --serve-api"
    sendResponseStatus status403 ("server-side UI is disabled due to --serve-api" :: Text)

-- | A report page as the menus show it.
data ReportMenuItem = ReportMenuItem {
    rmRoute     :: Route App,
    rmLabel     :: Text,
    rmTitle     :: Text,
    rmAccum     :: BalanceAccumulation,
      -- ^ the page's default accumulation mode: its command's own for a
      --   statement, balance changes for the balance report
    rmInSidebar :: Bool
      -- ^ has a row in the sidebar (the others are one click away, in the
      --   report pages' own Report row)
}

-- | The report pages, in menu order.
reportMenu :: [ReportMenuItem]
reportMenu =
  -- TRANSLATORS: the report links above each report page and in the top menu: each link's text, and its tooltip.
  -- (The top menu, and a phone's tab bar, call the balance sheet Accounts.
  -- The statements are not in the menu: they are at their addresses, and
  -- in the Report list on a phone.)
  [ ReportMenuItem BalancesheetR       (i18n "Accounts")                  (i18n "Show assets, liabilities, and net worth")          (cbcaccum balancesheetSpec)       True
  , ReportMenuItem BreakdownR          (i18n "Reports")                   (i18n "Show where the money went, by kind and category")  PerPeriod                         True
  , ReportMenuItem BalancesheetequityR (i18n "Balance sheet with equity") (i18n "Show assets, liabilities, and equity")             (cbcaccum balancesheetequitySpec) False
  , ReportMenuItem IncomestatementR    (i18n "Income statement")          (i18n "Show revenues and expenses")                       (cbcaccum incomestatementSpec)    False
  , ReportMenuItem CashflowR           (i18n "Cashflow statement")        (i18n "Show changes in liquid assets")                    (cbcaccum cashflowSpec)           False
  , ReportMenuItem BalanceR            (i18n "Balance report")            (i18n "Show the balance report: any accounts, by period") PerPeriod                         False
  ]

-- | The search box's text as a query: a bare word finds the word in any
-- visible field (payee, note, account, amount), as a search box is
-- expected to, rather than in account names alone as hledger's bare
-- terms do; a bare number finds an amount (see 'numberQuery'); a term
-- with one of hledger's prefixes, or not: before one, is left as written.
searchQuery :: Day -> Text -> Either String (Query, [QueryOpt])
searchQuery today s = first (\q -> simplifyQuery $ And $ q : numberqs) <$> parseQuery today (T.unwords others)
  where
    (others, numberqs) = partitionEithers
      [ maybe (Left $ quoteIfSpaced $ term t) Right $ number t | t <- map T.pack $ words' $ T.unpack s ]
    number t = case T.stripPrefix "not:" t of
      Just t' -> Not <$> number t'
      Nothing -> numberQuery t
    -- (the words come unquoted; a term with a space is quoted again whole)
    term t
      | "not:" `T.isPrefixOf` t = "not:" <> term (T.drop 4 t)
      | "::" `T.isPrefixOf` t = t
      | prefixed t = t
      | otherwise = "find:" <> t
    prefixed t = case T.breakOn ":" t of
      (p, rest) -> not (T.null rest) && p `elem` prefixes
    prefixes = ["acct", "amt", "code", "cur", "date", "date2", "depth", "desc", "expr", "find", "inacct", "inacctonly", "note", "payee", "real", "status", "tag", "type", "any", "all"]

-- | The query for a number in the search box, if this is one: digits,
-- perhaps with thousands commas, decimals, and a currency sign before or
-- after. It finds the entries with a posting of that amount, whatever its
-- sign and commodity: exactly that with decimals, and without them any
-- cents too, or the digits in the description, the code or an account name.
--
-- Everything about postings is within any:, so that a report which looks at
-- postings one by one takes the same entries, whole, as the journal does;
-- and so that both bounds hold for the same posting.
numberQuery :: Text -> Maybe Query
numberQuery t = do
  let (whole, rest) = T.span (\c -> isDigit c || c == ',') digits
      decimals = T.drop 1 rest
      isDigits d = not (T.null d) && T.all isDigit d
  guard $ case T.splitOn "," whole of
    d : ds -> isDigits d && all (\g -> isDigits g && T.length g == 3) ds
    []     -> False
  -- (a Decimal has no more places than that)
  guard $ T.null rest || T.head rest == '.' && isDigits decimals && T.length decimals <= 255
  n <- readMaybe $ T.unpack $ T.filter (/= ',') digits
  let text = toRegexCI' digits   -- (digits and commas: nothing special in a regexp)
  Just $ if T.null rest
    then Or [AnyPosting [Amt AbsGtEq n, Amt AbsLt (n + 1)], Hledger.Desc text, Code text, AnyPosting [Acct text]]
    else AnyPosting [Amt AbsEq n]
  where
    isCurrencySign c = generalCategory c == CurrencySymbol
    digits = case T.uncons t of
      Just (c, t') | isCurrencySign c -> t'
      _ -> case T.unsnoc t of
        Just (t', c) | isCurrencySign c -> t'
        _ -> t

-- | The page being shown, path and query, for the add form to carry and
-- 'redirectBack' to return to once an entry is added. On the add page
-- itself it is the page that one was opened from; empty when there is
-- none to return to.
currentPage :: Handler Text
currentPage = do
  mroute <- getCurrentRoute
  case mroute of
    Just AddR -> backParam
    Just route | returnable route -> do
      params <- reqGetParams <$> getRequest
      let (pieces, _) = renderRoute route
      pure $ TE.decodeUtf8 $ BL.toStrict $ toLazyByteString $
        encodePath pieces $ queryTextToQuery [(k, Just v) | (k, v) <- params]
    _ -> pure ""

-- | The add page's address, naming the page being shown to come back to.
addPageLink :: Handler (Route App, [(Text, Text)])
addPageLink = do
  page <- currentPage
  pure (AddR, [("back", page) | not (T.null page)])

-- | The page the add form was opened from, as it or the address says.
backParam :: Handler Text
backParam = do
  mpost <- lookupPostParam "back"
  mget <- lookupGetParam "back"
  pure $ fromMaybe "" $ mpost <|> mget

-- | Go back to the page the add form was opened from, else to the
-- journal. The page is read as one of this app's own routes, and rendered
-- from that, so an address made up to lead to another site cannot.
redirectBack :: Handler a
redirectBack = do
  page <- backParam
  let (pieces, query) = decodePath $ TE.encodeUtf8 page
      params = [(k, fromMaybe "" v) | (k, v) <- queryToQueryText query]
  case parseRoute (pieces, []) of
    Just route | returnable route -> redirect (route, params)
    _ -> redirect JournalR

-- | The pages the add form can be opened from, and returned to.
returnable :: Route App -> Bool
returnable = \case
  JournalR -> True
  RegisterR -> True
  BalanceR -> True
  BalancesheetR -> True
  BalancesheetequityR -> True
  IncomestatementR -> True
  CashflowR -> True
  BreakdownR -> True
  RecurringR -> True
  RecurringNewR -> True
  RecurringRuleR _ -> True
  TransactionR _ -> True
  ManageR -> True
  _ -> False

-- | A message saying something was done (added, saved, deleted): the
-- page shows it for a few seconds, then lets it go, as it does not an
-- error, which stays until the page is left.
setDoneMessageI :: HMsg -> Handler ()
setDoneMessageI m = setMessageI m >> markMessageDone

-- | Mark the message set as one saying something was done.
markMessageDone :: Handler ()
markMessageDone = setSession "msgdone" "1"

-- | A page's heading, for the header: set by a handler before the layout
-- (request-scoped, through Yesod's cache); the layout falls back to the
-- menu's name for the page, then the journal's file.
newtype PageHeading = PageHeading Text

-- | The report pages' routes, labels, and titles, for a row of links.
reportLinkItems :: [ReportMenuItem] -> [(Route App, Text, Text)]
reportLinkItems items = [(rmRoute i, rmLabel i, rmTitle i) | i <- items]

-- | The report pages: those that take a period and an accumulation mode.
reportRoutes :: [Route App]
reportRoutes = map rmRoute reportMenu

-- | The accum parameter value a page's links keep: the mode that is
-- not the page's default. (The register totals the period by default.)
keptAccum :: Route App -> Maybe Text
keptAccum route =
  case [rmAccum i | i <- reportMenu, rmRoute i == route] of
    [Historical]           -> Just "change"
    [_]                    -> Just "historical"
    _ | route == RegisterR -> Just "historical"
    _                      -> Nothing

-- | The query parameters a page's own links keep.
keptParamNames :: Route App -> [Text]
keptParamNames route
  | route == BreakdownR       = ["period", "accum", "account"]
  | route `elem` reportRoutes = ["period", "accum"]
  | route == RegisterR        = ["accum"]
  | otherwise                 = []

-- | Are zero-balance accounts hidden ? They are with -E at startup, or
-- with the hideemptyaccts cookie the e key sets.
hideEmptyAccounts :: Handler Bool
hideEmptyAccounts = do
  App{appOpts} <- getYesod
  if empty_ $ _rsReportOpts $ reportspec_ $ cliopts_ appOpts
    then return True
    else (== Just "1") . lookup "hideemptyaccts" . reqCookies <$> getRequest

-- | Find out if the sidebar should be visible. Show it, unless there is a
-- showsidebar cookie set to "0", or a ?sidebar=0 query parameter.
shouldShowSidebar :: Handler Bool
shouldShowSidebar = do
  msidebarparam <- lookupGetParam "sidebar"
  msidebarcookie <- lookup "showsidebar" . reqCookies <$> getRequest
  return $
    let disablevalues = ["","0"]
    in maybe True (`notElem` disablevalues) $ msidebarparam <|> msidebarcookie

-- | Update our copy of the journal if the file changed. If there is an
-- error while reloading, keep the old one and return the error, and set a
-- ui message.
getCurrentJournal :: IORef Journal -> CliOpts -> Day -> Handler (Journal, Maybe String)
getCurrentJournal jref opts d = do
  -- re-apply any initial filter specified at startup
  let depthlessinitialq = filterQuery (not . queryIsDepth) $ _rsQuery $ reportspec_ opts
  -- XXX put this inside atomicModifyIORef' for thread safety
  j <- liftIO (readIORef jref)
  ej <- liftIO . runExceptT $ journalReloadIfChanged opts d j
  case ej of
    Left e -> do
      setMessage "error while reading journal"
      return (j, Just e)
    Right (j', True) -> do
      liftIO . writeIORef jref $ filterJournalTransactions depthlessinitialq j'
      return (j',Nothing)
    Right (_, False) -> return (j, Nothing)

-- | In a request handler, check for the given permission
-- and fail with a message if it's not present.
require :: Permission -> Handler ()
require p = do
  VD{perms} <- getViewData
  unless (p `elem` perms) $ permissionDenied $
    "Missing the '" <> T.pack (showPermission p) <> "' permission"
