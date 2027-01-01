{-|
Test suite for hledger-web.

Dev notes:

http://hspec.github.io/writing-specs.html

https://hackage.haskell.org/package/yesod-test-1.6.10/docs/Yesod-Test.html

"The best way to see an example project using yesod-test is to create a scaffolded Yesod project:
stack new projectname yesodweb/sqlite
(See https://github.com/commercialhaskell/stack-templates/wiki#yesod for the full list of Yesod templates)"


These tests don't exactly match the production code path, eg these bits are missing:

  withJournal copts (web wopts)  -- extra withJournal logic (journalTransform..)
  ...
  -- query logic, more options logic
  let depthlessinitialq = filterQuery (not . queryIsDepth) . _rsQuery . reportspec_ $ cliopts_ wopts
      j' = filterJournalTransactions depthlessinitialq j
      h = host_ wopts
      p = port_ wopts
      u = base_url_ wopts
      staticRoot = T.pack <$> file_url_ wopts
      appconfig = AppConfig{appEnv = Development
                           ,appHost = fromString h
                           ,appPort = p
                           ,appRoot = T.pack u
                           ,appExtra = Extra "" staticRoot
                           }

The production code path, when called in this test context, which I guess is using
yesod's dev mode, needs to read ./config/settings.yml and fails without it (loadConfig).

-}

{-# LANGUAGE OverloadedStrings #-}

module Hledger.Web.Test (
  hledgerWebTest
) where

import Control.Exception (bracket, bracket_)
import Data.Aeson (decode, decodeFileStrict, encode)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Lazy qualified as BL
import Data.String (fromString)
import Data.Function ((&))
import Data.IORef (readIORef, writeIORef)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Network.HTTP.Types (HeaderName)
import Network.Wai.Test (SResponse(..))
import System.Directory (createDirectoryIfMissing, getPermissions, getTemporaryDirectory, removeDirectoryRecursive, setOwnerExecutable, setPermissions)
import System.Entropy (getEntropy)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import Test.Hspec (describe, expectationFailure, hspec, it, shouldBe)
import Text.Printf (printf)
import Web.Cookie (defaultSetCookie, setCookieName, setCookieValue)
import Yesod.Default.Config
import Yesod.Test

import Hledger.Web.Application ( makeAppWith )
import Hledger.Web.Paging (pageNumbers)
import Hledger.Web.Receipt (runReceiptReader)
import Hledger.Web.WebOptions  -- ( WebOpts(..), defwebopts, prognameandversion )
import Hledger.Web.Import hiding (get, j)
import Hledger.Web.Widget.Common (accountQuery, touchingAccountQuery, transactionFragment)
import Hledger.Cli hiding (prognameandversion)


-- | Given a tests description, zero or more raw option name/value pairs,
-- a journal and some hspec tests, parse the options and configure the
-- web app more or less as we normally would (see details above), then run the tests.
--
-- Raw option names are like the long flag without the --, eg "file" or "base-url".
--
-- The journal and raw options should correspond enough to not cause problems.
-- Be cautious - without a [("file", "somepath")], perhaps journalReload could load
-- the user's default journal.
--
-- The journal and registers show all dates here (--all-time), as most of
-- these tests' journals are dated in the past; 'runTestsByMonth' tests the
-- default, a month.
runTests :: String -> [(String,String)] -> Journal -> YesodSpec App -> IO ()
runTests testsdesc rawopts = runTestsByMonth testsdesc (("all-time",""):rawopts)

-- | Like 'runTests', with the journal and registers opening on a month, as
-- they do by default.
runTestsByMonth :: String -> [(String,String)] -> Journal -> YesodSpec App -> IO ()
runTestsByMonth testsdesc rawopts j tests = do
  wopts <- rawOptsToWebOpts $ mkRawOpts rawopts
  let yconf = AppConfig{  -- :: AppConfig DefaultEnv Extra
          appEnv = Testing
        -- https://hackage.haskell.org/package/conduit-extra/docs/Data-Conduit-Network.html#t:HostPreference
        -- ,appHost = "*4"  -- "any IPv4 or IPv6 hostname, IPv4 preferred"
        -- ,appPort = 3000  -- force a port for tests ?
        -- Test with the host and port from opts. XXX more fragile, can clash with a running instance ?
        ,appHost = host_ wopts & fromString
        ,appPort = port_ wopts
        ,appRoot = base_url_ wopts & T.pack  -- XXX not sure this or extraStaticRoot get used
        ,appExtra = Extra
                    { extraCopyright  = ""
                    , extraStaticRoot = T.pack <$> file_url_ wopts
                    }
        }
  app <- makeAppWith j yconf wopts
  hspec $ yesodSpec app $ ydescribe testsdesc tests    -- https://hackage.haskell.org/package/yesod-test/docs/Yesod-Test.html

-- | Assert that a journal file on disk does not contain the given text,
-- ie that a request which should have been refused did not write to it.
journalFileLacks :: FilePath -> T.Text -> YesodExample App ()
journalFileLacks f t = do
  txt <- liftIO $ TIO.readFile f
  assertEq (f ++ " should not contain " ++ T.unpack t) (T.isInfixOf t txt) False

-- | The name of the edit form's textarea in the current page. The edit form
-- does not name that field, so yesod generates one (eg "f1"); find it rather
-- than hardcode it, or a post can silently do nothing.
editFieldName :: YesodExample App T.Text
editFieldName = attrOfFirst "textarea" "name"

-- | The value of an attribute of the first element matching a selector in
-- the current page, failing the test if there is none.
attrOfFirst :: T.Text -> T.Text -> YesodExample App T.Text
attrOfFirst selector attr = do
  els <- htmlQuery selector
  case els of
    [] -> failing $ "no element matches " ++ T.unpack selector
    (e:_) -> do
      let needle = attr <> "=\""
          html = TL.toStrict (TLE.decodeUtf8 e)
          (_, fromneedle) = T.breakOn needle html
      if T.null fromneedle
        then failing $ "the first " ++ T.unpack selector ++ " has no " ++ T.unpack attr
        else return $ T.takeWhile (/= '"') $ T.drop (T.length needle) fromneedle

-- | The current response's Content-Security-Policy header, failing the test
-- if there is none.
cspHeaderValue :: YesodExample App T.Text
cspHeaderValue = headerValue "Content-Security-Policy"

-- | The values of all of the current response's headers with this name.
headerValues :: HeaderName -> YesodExample App [T.Text]
headerValues name = withResponse $ \res ->
  return [TE.decodeUtf8 v | (n, v) <- simpleHeaders res, n == name]

-- | The current response's headers with this name, joined; failing the
-- test if there are none.
headerValue :: HeaderName -> YesodExample App T.Text
headerValue name = do
  vs <- headerValues name
  if null vs
    then failing ("the response has no " ++ show name ++ " header")
    else return $ T.intercalate ", " vs

-- | The nonce in the current response's Content-Security-Policy, failing the
-- test if the header or the nonce is missing.
cspNonce :: YesodExample App T.Text
cspNonce = do
  csp <- cspHeaderValue
  let (_, fromnonce) = T.breakOn "'nonce-" csp
  if T.null fromnonce
    then failing "the Content-Security-Policy has no nonce"
    else return $ T.takeWhile (/= '\'') $ T.drop (T.length "'nonce-") fromnonce

-- | Run an action with XDG_CONFIG_HOME pointing at a fresh directory, removed
-- afterwards, so that catalogs written by a test never come from, or end up
-- in, the developer's real config directory, and concurrent runs do not share one.
withTempConfigDir :: (FilePath -> IO a) -> IO a
withTempConfigDir act = do
  tmp <- getTemporaryDirectory
  bytes <- BS.unpack <$> getEntropy 6
  let dir = tmp </> ("hledger-web-test-" ++ concatMap (printf "%02x") bytes)
  bracket_ (createDirectoryIfMissing True dir >> setEnv "XDG_CONFIG_HOME" dir)
           (unsetEnv "XDG_CONFIG_HOME" >> removeDirectoryRecursive dir)
           (act dir)

-- | Write an executable shell script.
writeScript :: FilePath -> [T.Text] -> IO ()
writeScript f ls = do
  TIO.writeFile f $ T.unlines $ "#!/bin/sh" : ls
  getPermissions f >>= setPermissions f . setOwnerExecutable True

-- | Post a file as a receipt's photo, with the token of the journal page's form.
postPhoto :: FilePath -> T.Text -> YesodExample App ()
postPhoto = postPhotoWith []

-- | The same, with these form fields too.
postPhotoWith :: [(T.Text, T.Text)] -> FilePath -> T.Text -> YesodExample App ()
postPhotoWith params f mediatype = do
  get JournalR
  request $ do
    setMethod "POST"
    setUrl ReceiptR
    addToken
    for_ params $ uncurry addPostParam
    addFile "photo" f mediatype

-- | The current response's body, as JSON.
jsonBody :: YesodExample App Value
jsonBody = withResponse $ \SResponse{simpleBody} ->
  maybe (failing "the response is not JSON") return $ decode simpleBody

-- | Fail the current test with a message. (yesod-test's own version of this
-- is not exported.)
failing :: String -> YesodExample App a
failing msg = liftIO (expectationFailure msg) >> error "unreachable: expectationFailure returned"

-- | Run hledger-web's built-in tests using the hspec test runner.
hledgerWebTest :: IO ()
hledgerWebTest = do
  putStrLn $ "Running tests for " ++ prognameandversion -- ++ " (--test --help for options)"
  let d = fromGregorian 2000 1 1

  -- The pager's window of page numbers: up to ten, sliding with the current page.
  hspec $ describe "pageNumbers" $ do
    it "shows every page when there are ten or fewer" $ do
      pageNumbers 1 3 `shouldBe` [1, 2, 3]
      pageNumbers 3 3 `shouldBe` [1, 2, 3]
      pageNumbers 1 1 `shouldBe` [1]
    it "shows the first ten pages until the current one is past the middle" $ do
      pageNumbers 1 30 `shouldBe` [1 .. 10]
      pageNumbers 5 30 `shouldBe` [1 .. 10]
      pageNumbers 6 30 `shouldBe` [2 .. 11]
    it "keeps the current page in the middle, and the last ten at the end" $ do
      pageNumbers 12 17 `shouldBe` [8 .. 17]
      pageNumbers 17 17 `shouldBe` [8 .. 17]
      pageNumbers 15 30 `shouldBe` [11 .. 20]

  runTests "hledger-web" [] nulljournal $ do

    yit "serves a reasonable-looking journal page" $ do
      get JournalR
      statusIs 200
      bodyContains "Add a transaction"

    -- Their urls stay the same across versions, so caches must check them.
    yit "serves static files for revalidation, and answers an unchanged one's revalidation with a 304" $ do
      get (StaticR hledger_css)
      statusIs 200
      assertHeader "Cache-Control" "no-cache"
      etag <- withResponse $ \SResponse{simpleHeaders} ->
        maybe (failing "no ETag header") (return . TE.decodeUtf8) (lookup "ETag" simpleHeaders)
      -- a valid entity tag, quoted
      assertEq "the ETag is quoted" True ("\"" `T.isPrefixOf` etag && "\"" `T.isSuffixOf` etag && T.length etag > 2)
      -- and matched as sent, or as a proxy that made it weak would send it
      forM_ [etag, "W/" <> etag] $ \tag -> do
        request $ do
          setUrl (StaticR hledger_css)
          addRequestHeader ("If-None-Match", TE.encodeUtf8 tag)
        statusIs 304

    yit "links no stylesheet of its own without --css" $ do
      get JournalR
      statusIs 200
      bodyNotContains "custom.css"
      get CustomCssR
      statusIs 404

    yit "serves a reasonable-looking register page" $ do
      get RegisterR
      statusIs 200
      bodyContains "accounts"

    yit "serves the favicon and robots.txt" $ do
      get FaviconR
      statusIs 200
      assertHeader "Content-Type" "image/x-icon"
      get RobotsR
      statusIs 200
      bodyContains "Disallow: /"

    yit "hyperlinks use a base url made from the default host and port" $ do
      get JournalR
      statusIs 200
      let defaultbaseurl = defbaseurl defhost defport
      bodyContains ("href=\"" ++ defaultbaseurl)
      bodyContains ("src=\"" ++ defaultbaseurl)

    -- The Content-Security-Policy (#2703). Every HTML page sends one, and the
    -- page's own inline scripts carry its nonce, so they are the only inline
    -- scripts a browser will run.
    yit "sends a Content-Security-Policy whose nonce marks the page's inline scripts" $ do
      get JournalR
      statusIs 200
      csp <- cspHeaderValue
      assertEq "the policy should allow scripts from our origin only"
        (T.isInfixOf "script-src 'self' 'nonce-" csp) True
      nonce <- cspNonce
      assertEq "the nonce should be 16 bytes, base64 encoded" (T.length nonce) 24
      bodyContains ("<script nonce=\"" ++ T.unpack nonce ++ "\">")
      bodyNotContains "<script>"

    yit "uses a fresh nonce for each response" $ do
      get JournalR
      nonce1 <- cspNonce
      get JournalR
      nonce2 <- cspNonce
      assertEq "two responses should not share a nonce" (nonce1 == nonce2) False

    -- Error pages are rendered by yesod's errorHandler, in a handler state of
    -- its own; they must carry the policy too, with their own nonce.
    yit "sends the Content-Security-Policy with error pages too" $ do
      get ("/nosuchpage" :: T.Text)
      statusIs 404
      _ <- cspNonce
      return ()

    -- No --serve or --serve-api means the default --serve-browse mode, where
    -- each page pings the server while it is open so that it does not exit.
    -- The page is told to by a marker on the body. (The pinging and the
    -- server's answer are outside this harness; the browser suite's
    -- browse-mode spec checks those.)
    yit "marks the page for the browse-mode ping" $ do
      get JournalR
      statusIs 200
      bodyContains "<body data-browse-mode"

  runTests "hledger-web with --serve" [("serve","")] nulljournal $ do

    yit "does not mark the page for the browse-mode ping" $ do
      get JournalR
      statusIs 200
      bodyNotContains "data-browse-mode"

    -- WIP
    -- yit "shows the add form" $ do
    --   get JournalR
    --   -- printBody
    --   -- let addbutton = "button:contains('add')"
    --   -- bodyContains addbutton
    --   -- htmlAnyContain "button:visible" "add"
    --   printMatches "div#addmodal:visible"
    --   htmlCount "div#addmodal:visible" 0

    --   -- clickOn "a#addformlink"
    --   -- printBody
    --   -- bodyContains addbutton

    -- yit "can add transactions" $ do

  usecolor <- useColorOnStdout
  let
    rawopts = [("forecast","")]
    iopts = rawOptsToInputOpts d usecolor $ mkRawOpts rawopts
    f = "fake"  -- need a non-null filename so forecast transactions get index 0
  pj <- readJournal'' (T.pack $ unlines  -- PARTIAL: readJournal'' should not fail
    ["~ monthly"
    ,"    assets    10"
    ,"    income"
    ])
  j <- fmap (either error' id) . runExceptT $ journalFinalise iopts f "" pj  -- PARTIAL: journalFinalise should not fail
  runTests "hledger-web with --forecast" rawopts j $ do

    yit "shows forecasted transactions" $ do
      get JournalR
      statusIs 200
      bodyContains "id=\"transaction-2-1\""
      bodyContains "id=\"transaction-2-2\""

  -- Submitting an unbalanced transaction produces an error message that
  -- echoes the entry (account names, amounts). Those values must be rendered
  -- as text, not raw html. Note this echo happens on the FormFailure path,
  -- which yesod does not gate with the CSRF token, so no token is sent here -
  -- the vector is reachable cross-origin.
  aj <- fmap (either error' id) . runExceptT . journalFinalise iopts "add.journal" "" =<<
          readJournal'' (T.pack $ unlines  -- PARTIAL: readJournal'' should not fail
            ["2025-01-01 opening"
            ,"    assets:bank:checking   100"
            ,"    equity:opening"])
  runTests "hledger-web add form" [("allow","add")] aj $ do

    yit "escapes submitted values in an add-form error message" $ do
      get JournalR
      statusIs 200
      -- Payloads in the two fields that reach the excerpt: the account name,
      -- and the (unvalidated) description. Distinct payloads so that escaping
      -- one field but not the other is caught. The entry parses but does not
      -- balance, so its excerpt - which includes both fields - is echoed.
      -- (Date and amount are validated and cannot carry raw html into it.)
      request $ do
        setMethod "POST"
        setUrl AddR
        addPostParam "_formid" "identify-add"
        addPostParam "date" "2025-02-02"
        addPostParam "description" "d<img src=x onerror=alert(1)>"
        addPostParam "account" "a<img src=x onerror=alert(2)>"
        addPostParam "amount" "5"
        addPostParam "account" "equity:opening"
        addPostParam "amount" "-3"
      bodyContains "d&lt;img src=x onerror=alert(1)&gt;"   -- description, escaped
      bodyContains "a&lt;img src=x onerror=alert(2)&gt;"   -- account, escaped
      bodyNotContains "<img src=x onerror"                 -- neither as raw html

    yit "shows add-form validation messages in the viewer's language" $ do
      request $ do
        setMethod "POST"
        setUrl AddR
        addRequestHeader ("Accept-Language", "de")
        addPostParam "_formid" "identify-add"
        addPostParam "date" "not a date"
        addPostParam "description" "d"
        -- two accounts without amounts: only the last posting may omit its amount
        addPostParam "account" "a"
        addPostParam "amount" ""
        addPostParam "account" "b"
        addPostParam "amount" ""
      bodyContains "Ungültiges Datumsformat"
      bodyContains "Betrag fehlt"

  runTests "hledger-web language selection" [] nulljournal $ do

    yit "serves English by default" $ do
      get JournalR
      statusIs 200
      bodyContains "lang=\"en\""
      bodyContains "Add a transaction"

    yit "follows Accept-Language, trying each preference with its subtags dropped" $ do
      request $ do
        setMethod "GET"
        setUrl JournalR
        addRequestHeader ("Accept-Language", "de-CH,en;q=0.9")
      statusIs 200
      bodyContains "lang=\"de\""
      bodyContains "Buchung hinzufügen"
      bodyNotContains "Add a transaction"
      vary <- headerValue "Vary"
      assertEq "the page says it varies by language" (T.isInfixOf "Accept-Language" vary) True

    yit "remembers an explicit _LANG choice in a cookie, when it names an available catalog" $ do
      request $ do
        setMethod "GET"
        setUrl (JournalR, [("_LANG", "de")])
      statusIs 200
      bodyContains "Buchung hinzufügen"
      cookie <- headerValue "Set-Cookie"
      assertEq "the language cookie is set" (T.isInfixOf "_LANG=de;" cookie) True
      assertEq "the language cookie is SameSite" (T.isInfixOf "SameSite=Lax" cookie) True

    yit "ignores a _LANG value that is not an available catalog, without setting a cookie" $ do
      request $ do
        setMethod "GET"
        setUrl (JournalR, [("_LANG", "../../etc/passwd")])
      statusIs 200
      bodyContains "Add a transaction"
      cookies <- headerValues "Set-Cookie"
      assertEq "no language cookie" (any (T.isInfixOf "_LANG=") cookies) False

    yit "reads the language from the _LANG cookie on later requests" $ do
      -- yesod-test keeps the cookies a response sets and sends them back
      request $ do
        setMethod "GET"
        setUrl (JournalR, [("_LANG", "de")])
      statusIs 200
      get RegisterR
      statusIs 200
      bodyContains "lang=\"de\""
      bodyContains "alle Konten"
      bodyContains "Von/Nach Konto"

    yit "shows the balance page in the viewer's language" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addRequestHeader ("Accept-Language", "de")
      statusIs 200
      bodyContains "<title>Salden - hledger-web</title>"
      bodyContains "<h2>Saldenbericht</h2>"
      bodyContains "Zeitraum:"
      bodyContains "title=\"Eine Spalte pro Monat anzeigen\">Monatlich</a>"

  runTests "hledger-web with --lang" [("lang","de")] nulljournal $ do

    yit "uses the --lang language whatever the viewer asks for, setting no language cookie" $ do
      request $ do
        setMethod "GET"
        setUrl (JournalR, [("_LANG", "en")])
        addRequestHeader ("Accept-Language", "en")
      statusIs 200
      bodyContains "lang=\"de\""
      bodyContains "Buchung hinzufügen"
      cookies <- headerValues "Set-Cookie"
      assertEq "no language cookie" (any (T.isInfixOf "_LANG=") cookies) False

  -- With --lang=auto the environment's language is only the fallback,
  -- here English (LC_ALL=C), so that it can't be mistaken for the viewer's.
  bracket (lookupEnv "LC_ALL" <* setEnv "LC_ALL" "C") (maybe (unsetEnv "LC_ALL") (setEnv "LC_ALL")) $ \_ ->
    runTests "hledger-web with --lang=auto" [("lang","auto")] nulljournal $ do

      yit "leaves the language to the viewer" $ do
        request $ do
          setMethod "GET"
          setUrl JournalR
          addRequestHeader ("Accept-Language", "de")
        statusIs 200
        bodyContains "lang=\"de\""
        bodyContains "Buchung hinzufügen"

  -- A translation is viewer-controlled text: it must be rendered as text
  -- wherever it lands, including inside attributes.
  withTempConfigDir $ \xdg -> do
    createDirectoryIfMissing True (xdg </> "hledger" </> "locale")
    TIO.writeFile (xdg </> "hledger" </> "locale" </> "xx.po") $ T.unlines
      [ "msgid \"\""
      , "msgstr \"Content-Type: text/plain; charset=UTF-8\\n\""
      , ""
      , "msgid \"Add a transaction\""
      , "msgstr \"<img src=x onerror=alert(1)>\""
      , ""
      , "msgid \"Show search and general help\""
      , "msgstr \"x\\\" onmouseover=\\\"alert(2)\""
      ]
    runTests "hledger-web with a user translation catalog" [] nulljournal $ do

      yit "renders translations as text, in content and in attributes" $ do
        request $ do
          setMethod "GET"
          setUrl JournalR
          addRequestHeader ("Accept-Language", "xx")
        statusIs 200
        bodyContains "lang=\"xx\""
        bodyContains "&lt;img src=x onerror=alert(1)&gt;"
        bodyNotContains "<img src=x onerror"
        bodyContains "x&quot; onmouseover=&quot;alert(2)"
        bodyNotContains "onmouseover=\"alert(2)"

  -- An instance's own stylesheet, given with --css: linked on every page,
  -- after hledger-web's own, and served for revalidation, read again on each
  -- request so that edits to it show without a restart.
  withTempConfigDir $ \dir -> do
    let css = dir </> "custom.css"
    TIO.writeFile css "h2 { color: rebeccapurple; }\n"
    runTests "hledger-web with --css" [("css", css)] nulljournal $ do

      yit "links the stylesheet after its own, and serves it, read again when it changes" $ do
        get JournalR
        statusIs 200
        body <- withResponse $ \SResponse{simpleBody} -> return $ TL.toStrict $ TLE.decodeUtf8 simpleBody
        let pos t = T.length . fst $ T.breakOn t body
        assertEq "the stylesheet is linked after hledger.css" True
          (pos "/static/hledger.css" < pos "/custom.css\"" && pos "/custom.css\"" < T.length body)
        get CustomCssR
        statusIs 200
        assertHeader "Cache-Control" "no-cache"
        bodyContains "rebeccapurple"
        etag <- withResponse $ \SResponse{simpleHeaders} ->
          maybe (failing "no ETag header") return (lookup "ETag" simpleHeaders)
        request $ do
          setUrl CustomCssR
          addRequestHeader ("If-None-Match", etag)
        statusIs 304
        liftIO $ TIO.writeFile css "h2 { color: teal; }\n"
        request $ do
          setUrl CustomCssR
          addRequestHeader ("If-None-Match", etag)
        statusIs 200
        bodyContains "teal"

  -- The balance page: the balance report, or with a period expression,
  -- the multi-period one, rendered without inline styles (the CSP).
  let biopts = rawOptsToInputOpts d usecolor $ mkRawOpts []
  bj <- fmap (either error' id) . runExceptT . journalFinalise biopts "balance.journal" "" =<<
          readJournal'' (T.pack $ unlines  -- PARTIAL: readJournal'' should not fail
            ["2025-01-05 pay"
            ,"    assets:bank:checking   100"
            ,"    income:salary"
            ,"2025-02-05 lunch"
            ,"    expenses:food           10"
            ,"    assets:bank:checking"])
  -- A category posted to itself and with a subcategory: reimbursements,
  -- and reimbursements › insurance.
  sj <- fmap (either error' id) . runExceptT . journalFinalise biopts "sub.journal" "" =<<
          readJournal'' (T.pack $ unlines  -- PARTIAL: readJournal'' should not fail
            ["account assets:bank"
            ,"account assets:bank:checking"
            ,"2025-01-05 refund"
            ,"    assets:bank:checking            5"
            ,"    income:reimbursements"
            ,"2025-01-06 claim"
            ,"    assets:bank:checking            7"
            ,"    income:reimbursements:insurance"])
  runTests "hledger-web a category with its own entries and a subcategory" [("allow", "add")] sj $ do

    yit "offers the category itself beside its subcategory in the add form" $ do
      get JournalR
      statusIs 200
      bodyContains "<option value=\"income:reimbursements\" data-category=\"income:reimbursements\">reimbursements</option>"
      bodyContains "<option value=\"income:reimbursements:insurance\" data-category=\"income:reimbursements\">insurance</option>"
      -- a group declared but not posted to is not offered, its account is
      bodyContains "<option value=\"assets:bank:checking\""
      bodyNotContains "<option value=\"assets:bank\""

    yit "drills into it in the reports, the category's own entries leading to them alone" $ do
      request $ do
        setMethod "GET"
        setUrl BreakdownR
        addGetParam "kind" "income"
        addGetParam "acct" "income:reimbursements"
        addGetParam "period" "all"
      statusIs 200
      bodyContains "register?q=inacctonly%3Aincome%3Areimbursements&amp;period=all"
      bodyContains "register?q=inacct%3Aincome%3Areimbursements%3Ainsurance&amp;period=all"

  -- Salary into two banks, one named like the start of the other; a
  -- receipt split over two categories, paid by card; a transfer; and an
  -- account with a quote mark in its name.
  fj <- fmap (either error' id) . runExceptT . journalFinalise biopts "accounts.journal" "" =<<
          readJournal'' (T.pack $ unlines  -- PARTIAL: readJournal'' should not fail
            ["2025-01-02 job"
            ,"    assets:a:bank            300"
            ,"    income:salary"
            ,"2025-01-03 job"
            ,"    assets:a:bank-old         40"
            ,"    income:salary"
            ,"2025-01-04 shop"
            ,"    expenses:food             30"
            ,"    expenses:home             20"
            ,"    liabilities:card"
            ,"2025-01-05 cafe"
            ,"    expenses:food              9"
            ,"    assets:bob's"
            ,"2025-01-06 move"
            ,"    assets:a:bank-old          6"
            ,"    assets:a:bank"
            ,"2025-02-01 later"
            ,"    expenses:food              8"
            ,"    assets:later"])
  runTests "hledger-web reports narrowed to an account" [("allow", "view")] fj $ do
    let breakdown params = request $ do
          setMethod "GET"
          setUrl BreakdownR
          for_ (("period", "2025-01") : params) $ uncurry addGetParam
        amount n = "<span class=\"breakdown-amount\">" ++ n ++ "</span>"

    yit "counts only the entries touching the account, and no other account's named like it" $ do
      breakdown [("kind", "income")]
      statusIs 200
      bodyContains (amount "340")
      breakdown [("kind", "income"), ("account", "assets:a:bank")]
      statusIs 200
      bodyContains (amount "300")
      -- a group: all of its accounts
      breakdown [("kind", "income"), ("account", "assets:a")]
      bodyContains (amount "340")
      -- a receipt paid by card keeps its two categories
      breakdown [("kind", "expenses"), ("account", "liabilities:card")]
      bodyContains (amount "30")
      bodyContains (amount "20")
      bodyNotContains (amount "39")

    yit "offers the accounts with something to show, the groups several are in, and the one picked" $ do
      breakdown [("kind", "income")]
      htmlAllContain "select.account-filter optgroup" "assets"
      htmlCount "select.account-filter option" 4   -- all, assets › a, a › bank, a › bank-old
      bodyContains ">assets \8250 a</option>"
      bodyContains ">a \8250 bank-old</option>"
      bodyNotContains "card</option>"
      breakdown [("kind", "expenses")]
      htmlCount "select.account-filter option" 3   -- all, bob's, card
      bodyContains ">liabilities \8250 card</option>"
      bodyNotContains "later</option>"
      breakdown [("kind", "expenses"), ("account", "assets:a:bank")]
      htmlCount "select.account-filter option" 4
      bodyContains "Nothing in this period."
      htmlAnyContain "select.account-filter option[selected]" "a \8250 bank"

    yit "keeps the account in the page's links, the chart's and the search form" $ do
      breakdown [("account", "assets:a:bank")]
      statusIs 200
      bodyContains "/breakdown?kind=income&amp;period=2025-01&amp;account=assets%3Aa%3Abank\""
      bodyContains "/breakdown?period=2024-12&amp;account=assets%3Aa%3Abank\""
      bodyContains "/breakdown?period=2024-12&amp;account=assets%3Aa%3Abank&quot;"
      bodyContains "<input type=\"hidden\" name=\"account\" value=\"assets:a:bank\">"

    yit "leads to a register of the same entries, adding up to the same figure" $ do
      breakdown [("kind", "expenses"), ("account", "liabilities:card")]
      bodyContains "any%3A%22acct%3A%27%5Eliabilities%3Acard%28%3A%7C%24%29%27%22&amp;period=2025-01\""
      let register acct through = request $ do
            setMethod "GET"
            setUrl RegisterR
            addGetParam "q" (accountQuery acct <> " " <> touchingAccountQuery through)
            addGetParam "period" "2025-01"
      register "expenses:food" "liabilities:card"
      statusIs 200
      htmlAnyContain "td.amount" "30"
      bodyNotContains "cafe"
      register "income:salary" "assets:a:bank"
      htmlAnyContain "td.amount" "-300"
      bodyNotContains "-40"
      -- a quote mark in the name does not end the term
      register "expenses:food" "assets:bob's"
      statusIs 200
      bodyContains "cafe"
      bodyNotContains "shop"

  -- Archived accounts: old and the cards are at zero, gone is not.
  rj <- fmap (either error' id) . runExceptT . journalFinalise biopts "archived.journal" "" =<<
          readJournal'' (T.pack $ unlines  -- PARTIAL: readJournal'' should not fail
            ["account assets:bank          ; type:A"
            ,"account assets:bank:old      ; archived:2020-01-01"
            ,"account assets:bank:gone     ; archived:"
            ,"account assets:bank:now"
            ,"account liabilities:cards    ; archived:"
            ,"2019-01-05 opened"
            ,"    assets:bank:old             10"
            ,"    income:salary"
            ,"2019-02-05 closed"
            ,"    expenses:fees               10"
            ,"    assets:bank:old"
            ,"2019-03-05 left there"
            ,"    assets:bank:gone             7"
            ,"    income:salary"
            ,"2019-04-05 bought"
            ,"    expenses:food                3"
            ,"    liabilities:cards:shop"
            ,"2019-05-05 paid"
            ,"    liabilities:cards:shop       3"
            ,"    assets:bank:now"
            ,"2025-01-05 pay"
            ,"    assets:bank:now             50"
            ,"    income:salary"])
  runTests "hledger-web archived accounts" [("allow", "add")] rj $ do

    yit "leaves them out of the sidebar, except one still holding something, or the one shown" $ do
      get JournalR
      statusIs 200
      bodyContains "data-acct=\"assets:bank:now\""
      bodyContains "data-acct=\"assets:bank:gone\""
      bodyNotContains "data-acct=\"assets:bank:old\""
      -- the group goes with the only account in it
      bodyNotContains "data-acct=\"liabilities"
      -- its entries stay
      bodyContains ">closed<"
      get (RegisterR, [("q", "inacct:liabilities:cards:shop")])
      statusIs 200
      bodyContains "data-acct=\"liabilities:cards:shop\""
      bodyContains ">bought<"

    yit "leaves them out of the reports, which say how many and show them when asked" $ do
      get BalancesheetR
      statusIs 200
      bodyContains "inacct:assets:bank:now"
      bodyContains "inacct:assets:bank:gone"
      bodyNotContains "inacct:assets:bank:old"
      bodyNotContains "inacct:liabilities:cards:shop"
      htmlAnyContain ".archived-note" "Archived accounts not shown: 2."
      get (BalancesheetR, [("archived", "1")])
      statusIs 200
      bodyContains "inacct:assets:bank:old"
      bodyContains "inacct:liabilities:cards:shop"
      htmlCount ".archived-note" 0
      -- the balance report, plain and by year; in 2019 old is at zero again
      forM_ [[], [("period", "yearly")]] $ \params -> do
        get (BalanceR, params)
        statusIs 200
        bodyContains "inacct:assets:bank:now"
        htmlAnyContain ".archived-note" "Archived accounts not shown"

    yit "leaves them out of the add form's lists, but not on such an account's own page" $ do
      get JournalR
      statusIs 200
      bodyContains "<option value=\"assets:bank:now\""
      bodyNotContains "<option value=\"assets:bank:old\""
      bodyNotContains "<option value=\"assets:bank:gone\""
      bodyNotContains "<option value=\"liabilities:cards:shop\""
      get (RegisterR, [("q", "inacct:assets:bank:gone")])
      statusIs 200
      bodyContains "<option value=\"assets:bank:gone\" selected>"

  runTests "hledger-web balance page" [] bj $ do

    -- With two transactions in one year there is nothing to page or to
    -- move between, and the pages say nothing about it.
    yit "finds a bare search word in any field, a payee's name included" $ do
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "q" "lunch"
      statusIs 200
      bodyContains ">lunch<"
      bodyNotContains ">pay<"
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "q" "not:lunch"
      statusIs 200
      bodyContains ">pay<"
      bodyNotContains ">lunch<"
      -- hledger's own terms are as written: an account term matches accounts alone
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "q" "acct:lunch"
      statusIs 200
      bodyNotContains ">lunch<"

    yit "shows no paging and no years row for a small journal" $ do
      get JournalR
      statusIs 200
      bodyContains ">lunch<"
      bodyNotContains "Showing "
      bodyNotContains "Years:"
      get RegisterR
      statusIs 200
      bodyContains ">lunch<"
      bodyNotContains "Showing "
      bodyNotContains "Years:"

    yit "shows revenue accounts positive in the sidebar" $ do
      get JournalR
      statusIs 200
      -- (checking 90, food 10: only the salary's amount is 100)
      htmlAnyContain ".sidebar-offcanvas td.amount" "100"
      htmlNoneContain ".sidebar-offcanvas td.amount" "-100"

    yit "serves the balance report, linking accounts to their register" $ do
      get BalanceR
      statusIs 200
      bodyContains "<h2>Balance report</h2>"
      bodyContains "href=\"register?q=inacct:assets:bank:checking\""
      bodyContains "<tfoot>"
      bodyContains "class=\"amount negative\""

    yit "styles the report through the stylesheet, not inline styles" $ do
      get BalanceR
      statusIs 200
      bodyNotContains "<style"
      bodyNotContains "style=\""

    yit "serves the multi-period report for a period expression" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addGetParam "period" "monthly"
      statusIs 200
      bodyContains "Balance changes in 2025-01-01..2025-02-28"
      bodyContains ">2025-01<"
      bodyContains ">2025-02<"
      -- the search form keeps the period, and marks the current report
      bodyContains "<input type=\"hidden\" name=\"period\" value=\"monthly\">"
      bodyContains "class=\"current\""

    yit "restricts the report to the period expression's date span" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addGetParam "period" "2025-01"
      statusIs 200
      -- the report's own account links are relative (the sidebar's are not),
      -- and carry the period, so the register they open is restricted too
      bodyContains "href=\"register?q=inacct:assets:bank:checking+date:2025-01\""
      bodyNotContains "href=\"register?q=inacct:expenses:food"

    yit "honors a depth limit in the search" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addGetParam "q" "depth:1"
      statusIs 200
      bodyContains "href=\"register?q=inacct:assets+depth:1\""
      bodyNotContains "href=\"register?q=inacct:assets:bank:checking"

    yit "reports a period expression it cannot parse" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addGetParam "period" "bogus"
      statusIs 200
      bodyContains "Could not parse the period expression"
      bodyNotContains "<tfoot>"

    yit "takes an interval from a date: search term, as the cli does" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addGetParam "q" "date:monthly"
      statusIs 200
      bodyContains ">2025-01<"
      bodyContains ">2025-02<"

    yit "prefers a search term's interval to the period parameter" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addGetParam "period" "yearly"
        addGetParam "q" "date:monthly"
      statusIs 200
      bodyContains ">2025-01<"
      bodyNotContains ">2025<"
    yit "marks the report being shown for the interval" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addGetParam "period" "monthly"
        addGetParam "q" "date:yearly"
      statusIs 200
      -- the search term wins, so the yearly link is the current one
      bodyContains ("class=\"current\" href=\"" ++ defbaseurl defhost defport ++ "/balance?period=yearly")

    yit "keeps the period's date span in the report links" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addGetParam "period" "monthly in 2025"
      statusIs 200
      bodyContains "balance?period=yearly%202025"

    yit "uses --title for the heading, unaltered" $ do
      get BalanceR
      statusIs 200
      bodyContains "<h2>Balance report</h2>"

    yit "escapes account names and search terms in the page" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addGetParam "q" "<img src=x onerror=alert(1)>"
      statusIs 200
      bodyNotContains "<img src=x onerror"

    yit "titles the multi-period report in the viewer's language too" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addGetParam "period" "monthly"
        addRequestHeader ("Accept-Language", "de")
      statusIs 200
      bodyContains "<h2>Saldoänderungen in 2025-01-01..2025-02-28</h2>"

    yit "keeps the period parameter off the other pages' search forms" $ do
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "period" "monthly"
      statusIs 200
      bodyNotContains "name=\"period\""

    yit "shows balance changes for a period, and says so" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addGetParam "period" "2025-02"
      statusIs 200
      bodyContains "<h2>Balance changes in 2025-02</h2>"
      -- the report's own links are relative (the sidebar's are not)
      bodyNotContains "href=\"register?q=inacct:income:salary"
      bodyContains ("class=\"current\" href=\"" ++ defbaseurl defhost defport ++ "/balance?period=2025-02\" title=\"Show how much")

    yit "shows ending balances with accum=historical, asking their registers for the same" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addGetParam "period" "2025-02"
        addGetParam "accum" "historical"
      statusIs 200
      bodyContains "<h2>Ending balances (historical) in 2025-02</h2>"
      -- no February postings, but a balance, whose register must start from before February
      bodyContains "href=\"register?q=inacct:income:salary+date:2025-02&amp;accum=historical\""
      -- the search form and the interval links keep the mode; the mode links mark it
      bodyContains "<input type=\"hidden\" name=\"accum\" value=\"historical\">"
      bodyContains "/balance?period=monthly%202025-02&amp;accum=historical\""
      bodyContains ("class=\"current\" href=\"" ++ defbaseurl defhost defport ++ "/balance?period=2025-02&amp;accum=historical\"")

    yit "heads ending balance columns with their end dates, linking to this report for the period" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addGetParam "period" "monthly"
        addGetParam "accum" "historical"
      statusIs 200
      bodyContains ">2025-01-31<"
      bodyContains ">2025-02-28<"
      bodyContains ("href=\"" ++ defbaseurl defhost defport ++ "/balance?q=date%3A2025-01&amp;accum=historical\" title=\"Show this report for this period\"")

    yit "links a balance change column's heading to this report for the period" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addGetParam "period" "monthly"
        addGetParam "q" "date:2025"
      statusIs 200
      bodyContains ">2025-01<"
      -- the column's period replaces the search's date term
      bodyContains ("href=\"" ++ defbaseurl defhost defport ++ "/balance?q=date%3A2025-01\" title=\"Show this report for this period\"")

    yit "reports an accumulation mode it does not know" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addGetParam "accum" "bogus"
      statusIs 200
      bodyContains "Unknown balance accumulation mode"
      bodyNotContains "<tfoot>"

    yit "keeps the accumulation mode off the journal page's search form" $ do
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "accum" "historical"
      statusIs 200
      bodyNotContains "name=\"accum\""

  -- The journal, register, and sidebar link to one another: a date to that
  -- day's journal entries, an account to its register, an amount to the
  -- register that derives it, an entry to itself on either page.
  let base = defbaseurl defhost defport
      -- an entry's id (transaction-FILE-INDEX), as the pages compute it
      frag desc = maybe (error' $ "no transaction " ++ desc) (transactionFragment bj) $
        find ((== T.pack desc) . tdescription) (jtxns bj)
      -- an entry's index, which an account link carries so that the
      -- register opens on the page holding it
      tix desc = maybe (error' $ "no transaction " ++ desc) (show . tindex) $
        find ((== T.pack desc) . tdescription) (jtxns bj)
  runTests "hledger-web journal, register, and sidebar links" [] bj $ do

    yit "links a journal entry's date to that day's entries, and its accounts to their registers at the entry" $ do
      get JournalR
      statusIs 200
      bodyContains ("href=\"" ++ base ++ "/journal?q=date%3A2025-01-05#" ++ frag "pay" ++ "\" title=\"Show the journal entries on this date\">")
      bodyContains ("href=\"" ++ base ++ "/register?q=inacct%3Aassets%3Abank%3Achecking&amp;txn=" ++ tix "lunch" ++ "#" ++ frag "lunch" ++ "\" title=\"assets:bank:checking\">")

    yit "narrows the journal to a day" $ do
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "q" "date:2025-02-05"
      statusIs 200
      bodyContains ("id=\"" ++ frag "lunch" ++ "\"")
      bodyNotContains ("id=\"" ++ frag "pay" ++ "\"")

    yit "gives register rows the journal's entry ids, and links dates to the entry on its day" $ do
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:bank:checking"
      statusIs 200
      bodyContains ("<tr id=\"" ++ frag "lunch" ++ "\"")
      bodyContains ("href=\"" ++ base ++ "/journal?q=date%3A2025-02-05#" ++ frag "lunch" ++ "\" title=\"Show this entry and the other journal entries on its date\">")
      bodyContains ("href=\"" ++ base ++ "/register?q=inacct%3Aexpenses%3Afood&amp;txn=" ++ tix "lunch" ++ "#" ++ frag "lunch" ++ "\" title=\"expenses:food\">")
      -- the chart's points name the entries the same way, and its base link is the register's
      bodyContains ("&quot;" ++ frag "lunch" ++ "&quot;")
      bodyContains ("data-baselink=\"" ++ base ++ "/register?q=inacct%3Aassets%3Abank%3Achecking\"")

    yit "replaces the search's date terms in a date link, and keeps its other terms" $ do
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:bank:checking date:2025-02 not:desc:\"x y\""
      statusIs 200
      bodyContains ("href=\"" ++ base ++ "/journal?q=date%3A2025-02-05%20%22not%3Adesc%3Ax%20y%22#" ++ frag "lunch" ++ "\"")
      -- (the sidebar's Journal link keeps the search as typed; the date links are the ones with a fragment)
      bodyNotContains "/journal?q=date%3A2025-02%20%22not%3Adesc%3Ax%20y%22#"

    yit "links the sidebar's amounts where their account names go" $ do
      get JournalR
      statusIs 200
      bodyContains ("<a href=\"" ++ base ++ "/register?q=inacct%3Aassets%3Abank%3Achecking\" title=\"Show the transactions that make up this balance\">")
      -- an empty search adds no trailing term to the account links
      bodyNotContains "inacct%3Aassets%20\""
      -- an unfiltered journal's total is zero, and does not link
      bodyNotContains "Show the transactions that make up this total"

    yit "keeps the search, minus its account term, on the sidebar's Journal link" $ do
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:bank:checking date:2025"
      statusIs 200
      bodyContains ("<a href=\"" ++ base ++ "/journal?q=date%3A2025\" title=\"Show general journal entries, most recent first\">")
      get JournalR
      statusIs 200
      bodyContains ("<a class=\"current\" href=\"" ++ base ++ "/journal\" title=\"Show general journal entries, most recent first\">")

    yit "links the sidebar's total to the register of the search" $ do
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "q" "expenses"
      statusIs 200
      bodyContains ("<a href=\"" ++ base ++ "/register?q=expenses\" title=\"Show the transactions that make up this total\">")

  -- The register: a period's transactions, with a running total from zero,
  -- or with accum=historical, the account's balance from before the period.
  runTests "hledger-web register page" [] bj $ do

    -- The register's table has a tbody; the sidebar, which shows the same
    -- accounts, has none, so these assertions look only at the register.
    yit "totals the period from zero by default" $ do
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:bank:checking date:2025-02"
      statusIs 200
      bodyContains ">Period Total</a>"
      htmlAnyContain "#main-content tbody td.amount" "-10"
      -- (the balance at the top, and on a phone each row's, include what
      -- came before the period; the table's column does not)
      htmlNoneContain "#main-content tbody td.balance" "90"
      bodyNotContains "Balance brought forward"
      bodyNotContains "name=\"accum\""
      -- the balance column's heading switches to historical mode
      bodyContains ("href=\"" ++ defbaseurl defhost defport ++ "/register?q=inacct%3Aassets%3Abank%3Achecking%20date%3A2025-02&amp;accum=historical\" title=\"Show the running balance including everything before this period\">Period Total</a>")

    yit "starts from the balance brought forward with accum=historical" $ do
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:bank:checking date:2025-02"
        addGetParam "accum" "historical"
      statusIs 200
      bodyContains ">Historical Total</a>"
      htmlAnyContain "#main-content tbody td.amount" "90"
      -- the oldest row is the balance brought forward, linking to the transactions before the period
      htmlAnyContain "#main-content tbody tr.broughtforward td.amount" "100"
      bodyContains ("href=\"" ++ defbaseurl defhost defport ++ "/register?q=inacct%3Aassets%3Abank%3Achecking%20date%3A..2025-02-01\" title=\"Show the transactions before this period\">")
      -- the search form, the other-account links, and the chart's base link keep the mode
      bodyContains "<input type=\"hidden\" name=\"accum\" value=\"historical\">"
      bodyContains "&amp;accum=historical#"
      bodyContains ("data-baselink=\"" ++ defbaseurl defhost defport ++ "/register?q=inacct%3Aassets%3Abank%3Achecking&amp;accum=historical\"")
      -- the heading switches back, dropping the mode
      bodyContains ("href=\"" ++ defbaseurl defhost defport ++ "/register?q=inacct%3Aassets%3Abank%3Achecking%20date%3A2025-02\" title=\"Show the running balance from the start of this period\">Historical Total</a>")

    yit "cuts the balance brought forward off by the kind of date the query has" $ do
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:bank:checking date2:2025-02"
        addGetParam "accum" "historical"
      statusIs 200
      bodyContains "date2%3A..2025-02-01\" title=\"Show the transactions before this period\">"

    yit "names the other accounts of a type: search's transactions" $ do
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "type:X date:2025-02"
      statusIs 200
      bodyContains "title=\"expenses:food\">"

  -- The financial statements: the balancesheet, balancesheetequity,
  -- incomestatement, and cashflow commands' reports, with declared and
  -- inferred account types, and each figure linked to its register.
  tj <- fmap (either error' id) . runExceptT . journalFinalise biopts "statements.journal" "" =<<
          readJournal'' (T.pack $ unlines  -- PARTIAL: readJournal'' should not fail
            ["account liabilities:card  ; type:L"
            ,"account equity:opening    ; type:E"
            ,"2025-01-01 opening"
            ,"    assets:bank:checking   1000"
            ,"    equity:opening"
            ,"2025-01-05 pay"
            ,"    assets:bank:checking   100"
            ,"    income:salary"
            ,"2025-02-05 lunch"
            ,"    expenses:food           10"
            ,"    liabilities:card"
            ,"2025-02-06 snack"
            ,"    expenses:snacks<i>x      1"
            ,"    liabilities:card"])
  runTests "hledger-web financial statements" [] tj $ do

    yit "serves the balance sheet, with ending balances, in sections, when asked for all of them" $ do
      request $ do
        setMethod "GET"
        setUrl BalancesheetR
        addGetParam "section" "all"
      statusIs 200
      bodyContains "<h2>Balance Sheet 2025-02-06</h2>"
      bodyContains "<tr class=\"section\"><th colspan=\"2\" scope=\"rowgroup\">Assets</th></tr>"
      bodyContains "<tr class=\"section\"><th colspan=\"2\" scope=\"rowgroup\">Liabilities</th></tr>"
      bodyContains "<tr class=\"subtotal\">"
      bodyContains "<tfoot>"
      bodyContains "Net:"
      -- figures link to registers in historical mode, restricted to the
      -- section's account types; a liability is shown as the books have
      -- it, negative, the sign its register shows (rawSigns)
      bodyContains "href=\"register?q=inacct:assets:bank:checking&amp;accum=historical\""
      bodyContains "href=\"register?q=inacct:liabilities:card+date:2025-01-01..2025-02-07&amp;accum=historical\" title=\"Show the transactions behind this balance\">"
      bodyContains ">-11<"
      bodyNotContains "opposite sign"
      -- a section total links to the section's account types, the net total to all of them
      bodyContains "href=\"register?q=type:L+date:2025-01-01..2025-02-07&amp;accum=historical\""
      bodyContains "href=\"register?q=type:AL+date:2025-01-01..2025-02-07&amp;accum=historical\""
      -- without inline styles
      bodyNotContains "style=\""

    yit "shows the balance sheet's liabilities alone when asked, untitled, with their total as the table's" $ do
      request $ do
        setMethod "GET"
        setUrl BalancesheetR
        addGetParam "section" "liabilities"
      statusIs 200
      -- an account's link carries no type term (its page would say "filtered")
      bodyContains "href=\"register?q=inacct:liabilities:card+date:2025-01-01..2025-02-07&amp;accum=historical\""
      bodyNotContains "inacct:assets:bank:checking"
      bodyNotContains "<tr class=\"section\">"
      bodyNotContains "<tr class=\"subtotal\">"
      bodyContains "<tfoot>"
      bodyContains "href=\"register?q=type:L+date:2025-01-01..2025-02-07&amp;accum=historical\""
      bodyNotContains "Net:"

    yit "breaks the period down by kind, then category, then account, then the register" $ do
      get BreakdownR
      statusIs 200
      bodyContains "<span class=\"breakdown-amount\">100</span>"   -- income
      bodyContains "<span class=\"breakdown-amount\">11</span>"    -- expenses
      bodyContains "<span class=\"breakdown-amount\">1000</span>"  -- the opening transfer
      bodyContains "/breakdown?kind=expenses&amp;period=all\""
      -- all dates: nothing to follow over time
      bodyNotContains "id=\"reports-chart\""

    yit "charts what is shown over the periods before, with a choice of the whole or a part" $ do
      request $ do
        setMethod "GET"
        setUrl BreakdownR
        addGetParam "period" "2025-02"
      statusIs 200
      bodyContains "id=\"reports-chart\""
      bodyContains "&quot;labels&quot;:[&quot;Mar&quot;,&quot;Apr&quot;"
      bodyContains "&quot;label&quot;:&quot;Income&quot;"
      bodyContains "&quot;label&quot;:&quot;Expense&quot;"
      bodyContains "&quot;choices&quot;:[{&quot;label&quot;:&quot;All&quot;,&quot;lines&quot;:[0,1,2]}"
      bodyContains "/breakdown?period=2025-01&quot;"
      request $ do
        setMethod "GET"
        setUrl BreakdownR
        addGetParam "period" "2025-02"
        addGetParam "kind" "expenses"
      statusIs 200
      -- the whole first, then its parts
      bodyContains "&quot;choices&quot;:[{&quot;label&quot;:&quot;Expense&quot;,&quot;lines&quot;:[0]},{&quot;label&quot;:&quot;food&quot;,&quot;lines&quot;:[1]}"
      bodyNotContains "&quot;label&quot;:&quot;Income&quot;"
      bodyContains "<circle class=\"donut-slice slice-0\""
      request $ do
        setMethod "GET"
        setUrl BreakdownR
        addGetParam "kind" "expenses"
      statusIs 200
      -- the categories: food, and the one with a payload, escaped; both
      -- with nothing under them, so leading to their registers
      bodyContains "href=\"http://127.0.0.1:5000/register?q=inacct%3Aexpenses%3Afood&amp;period=all\""
      bodyContains "snacks&lt;i&gt;x"
      bodyNotContains "snacks<i>x"
      bodyContains "<span class=\"breakdown-pct\">90.9%</span>"
      request $ do
        setMethod "GET"
        setUrl BreakdownR
        addGetParam "kind" "income"
        addGetParam "period" "2025-01"
      statusIs 200
      bodyContains "<span class=\"breakdown-amount\">100</span>"
      htmlAnyContain ".period-name" "January 2025"

    yit "opens the income statement on its expenses" $ do
      get IncomestatementR
      statusIs 200
      bodyContains "inacct:expenses:food"
      bodyNotContains "inacct:income:salary"

    yit "shows the section asked for, and links to each section and to all, keeping the period, the mode and the search" $ do
      request $ do
        setMethod "GET"
        setUrl BalancesheetR
        addGetParam "section" "liabilities"
        addGetParam "period" "monthly"
        addGetParam "accum" "change"
        addGetParam "q" "card"
      statusIs 200
      bodyContains "inacct:liabilities:card"
      bodyNotContains "inacct:assets:bank:checking"
      bodyContains "Section:"
      -- what the page opens on (all of the sections) needs no parameter
      bodyContains ("href=\"" ++ defbaseurl defhost defport ++ "/balancesheet?section=assets&amp;period=monthly&amp;accum=change&amp;q=card\" title=\"Show only this section\">Assets</a>")
      bodyContains ("class=\"current\" href=\"" ++ defbaseurl defhost defport ++ "/balancesheet?section=liabilities&amp;period=monthly&amp;accum=change&amp;q=card\" title=\"Show only this section\">Liabilities</a>")
      bodyContains ("href=\"" ++ defbaseurl defhost defport ++ "/balancesheet?period=monthly&amp;accum=change&amp;q=card\" title=\"Show every section, and the net total\">All</a>")

    yit "opens the balance sheet on all of its sections, and so for a section it does not have" $ do
      get BalancesheetR
      statusIs 200
      bodyContains "inacct:liabilities:card"
      bodyContains "inacct:assets:bank:checking"
      bodyContains "<tr class=\"section\">"
      request $ do
        setMethod "GET"
        setUrl BalancesheetR
        addGetParam "section" "revenues"
      statusIs 200
      bodyContains "inacct:liabilities:card"
      bodyContains "inacct:assets:bank:checking"

    yit "serves the multi-period balance sheet, headed by end dates linking to this report" $ do
      request $ do
        setMethod "GET"
        setUrl BalancesheetR
        addGetParam "period" "monthly"
      statusIs 200
      bodyContains "<h2>Monthly Balance Sheet 2025-01-31..2025-02-28</h2>"
      bodyContains ">2025-01-31<"
      bodyContains ">2025-02-28<"
      bodyContains ("href=\"" ++ defbaseurl defhost defport ++ "/balancesheet?q=date%3A2025-01\" title=\"Show this report for this period\"")
      bodyContains "<input type=\"hidden\" name=\"period\" value=\"monthly\">"

    yit "shows balance changes instead when asked, and says so" $ do
      request $ do
        setMethod "GET"
        setUrl BalancesheetR
        addGetParam "accum" "change"
      statusIs 200
      bodyContains "<h2>Balance Sheet 2025-01-01..2025-02-06 (Balance Changes)</h2>"
      bodyNotContains "accum=historical"
      -- the search form and the interval links keep the override
      bodyContains "<input type=\"hidden\" name=\"accum\" value=\"change\">"

    yit "does not keep the balance sheet's own mode as a parameter" $ do
      request $ do
        setMethod "GET"
        setUrl BalancesheetR
        addGetParam "accum" "historical"
      statusIs 200
      bodyContains "<h2>Balance Sheet 2025-02-06</h2>"
      bodyNotContains "name=\"accum\""

    yit "reports an accumulation mode it does not know" $ do
      request $ do
        setMethod "GET"
        setUrl BalancesheetR
        addGetParam "accum" "bogus"
      statusIs 200
      bodyContains "<h2>Balance Sheet</h2>"
      bodyContains "Unknown balance accumulation mode"
      bodyNotContains "<tfoot>"

    yit "serves the income statement, with changes, revenues shown positive" $ do
      request $ do
        setMethod "GET"
        setUrl IncomestatementR
        addGetParam "section" "all"
      statusIs 200
      bodyContains "<h2>Income Statement 2025-01-01..2025-02-06</h2>"
      bodyContains ">Revenues</th>"
      bodyContains ">Expenses</th>"
      bodyContains "href=\"register?q=inacct:income:salary+date:2025-01-01..2025-02-07\" title=\"Show the transactions that make up this amount, which the register shows with the opposite sign\">"
      bodyContains "href=\"register?q=type:RX+date:2025-01-01..2025-02-07\" title=\"Show the transactions that make up this total, which the register shows with the opposite sign\">"
      bodyNotContains "accum="

    yit "shows the income statement's ending balances when asked, and says so" $ do
      request $ do
        setMethod "GET"
        setUrl IncomestatementR
        addGetParam "accum" "historical"
        addGetParam "section" "revenues"
      statusIs 200
      bodyContains "<h2>Income Statement 2025-02-06 (Historical Ending Balances)</h2>"
      bodyContains "<input type=\"hidden\" name=\"accum\" value=\"historical\">"
      bodyContains "href=\"register?q=inacct:income:salary&amp;accum=historical\""

    yit "serves the cashflow statement, its one section untitled, with its total as the table's, and no net total" $ do
      get CashflowR
      statusIs 200
      bodyContains "<h2>Cashflow Statement 2025-01-01..2025-02-06</h2>"
      bodyNotContains ">Cash flows</th>"
      bodyNotContains "Section:"
      bodyContains "<tfoot>"
      bodyNotContains "Net:"

    yit "serves the balance sheet with equity" $ do
      request $ do
        setMethod "GET"
        setUrl BalancesheetequityR
        addGetParam "section" "all"
      statusIs 200
      bodyContains "<h2>Balance Sheet With Equity 2025-02-06</h2>"
      bodyContains ">Equity</th>"
      bodyContains "href=\"register?q=type:ALE+date:2025-01-01..2025-02-07&amp;accum=historical\""

    yit "links the reports to one another, marking the one shown, and to the balance report" $ do
      request $ do
        setMethod "GET"
        setUrl IncomestatementR
        addGetParam "period" "quarterly"
        addGetParam "q" "inacct:assets:bank:checking expenses"
      statusIs 200
      -- the links keep the period and the search minus its account term
      bodyContains ("class=\"current\" href=\"" ++ defbaseurl defhost defport ++ "/incomestatement?period=quarterly&amp;q=expenses\" title=\"Show revenues and expenses\"")
      bodyContains ("href=\"" ++ defbaseurl defhost defport ++ "/balancesheet?period=quarterly&amp;q=expenses\" title=\"Show assets, liabilities, and net worth\"")
      bodyContains ("href=\"" ++ defbaseurl defhost defport ++ "/balance?period=quarterly&amp;q=expenses\" title=\"Show the balance report: any accounts, by period\"")

    yit "links the balance report to the statements too" $ do
      get BalanceR
      statusIs 200
      bodyContains ("class=\"current\" href=\"" ++ defbaseurl defhost defport ++ "/balance\" title=\"Show the balance report: any accounts, by period\"")
      bodyContains ("href=\"" ++ defbaseurl defhost defport ++ "/incomestatement\" title=\"Show revenues and expenses\"")

    yit "lists the balance sheet, income statement, and cashflow statement in the top menu, marking the one shown" $ do
      get BalancesheetR
      statusIs 200
      bodyContains ("<a class=\"current\" href=\"" ++ defbaseurl defhost defport ++ "/balancesheet\" title=\"Show assets, liabilities, and net worth\">Accounts</a>")
      htmlAnyContain ".topmenu a" "Reports"
      -- the statements are at their addresses, not in the menu
      htmlNoneContain ".topmenu a" "Income statement"
      htmlNoneContain ".topmenu a" "Cashflow statement"
      -- the header names the page
      htmlAnyContain "#topbar h1" "Accounts"
      -- the other two reports are in the Report row, not the menu
      htmlNoneContain ".topmenu a" "with equity"
      htmlNoneContain ".topmenu a" "Balance report"

    yit "gives the top menu's report links the search minus its account term, and the period" $ do
      request $ do
        setMethod "GET"
        setUrl IncomestatementR
        addGetParam "period" "quarterly"
        addGetParam "accum" "historical"
        addGetParam "q" "inacct:assets:bank:checking expenses"
      statusIs 200
      -- the period is kept, the mode is not: it belongs to this report
      bodyContains ("<a href=\"" ++ defbaseurl defhost defport ++ "/balancesheet?period=quarterly&amp;q=expenses\" title=\"Show assets, liabilities, and net worth\">")
      bodyNotContains "/balancesheet?period=quarterly&amp;accum"

    yit "links the top menu's reports from the journal and register too" $ do
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:bank:checking date:2025"
      statusIs 200
      bodyContains ("<a href=\"" ++ defbaseurl defhost defport ++ "/balancesheet?q=date%3A2025\" title=\"Show assets, liabilities, and net worth\">")
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "q" "date:2025"
      statusIs 200
      bodyContains ("<a href=\"" ++ defbaseurl defhost defport ++ "/balancesheet?q=date%3A2025\" title=\"Show assets, liabilities, and net worth\">")

    yit "shows a statement's account names part by part, leaving out the top level its section names" $ do
      request $ do
        setMethod "GET"
        setUrl BalancesheetR
        addGetParam "section" "all"
      statusIs 200
      bodyContains "<span class=\"account-name\"><span class=\"top\">assets<span class=\"sep\"><span>:</span></span></span><span class=\"parents\">bank</span><span class=\"sep\"><span>:</span></span><span class=\"leaf\">checking</span></span></a>"
      bodyContains "<span class=\"account-name\"><span class=\"top\">liabilities<span class=\"sep\"><span>:</span></span></span><span class=\"leaf\">card</span></span></a>"

    yit "shows the balance report's account names part by part, in full" $ do
      get BalanceR
      statusIs 200
      bodyContains "href=\"register?q=inacct:assets:bank:checking\" title=\"Show transactions affecting this account and subaccounts\"><span class=\"account-name\"><span class=\"parents\">assets<span class=\"sep\"><span>:</span></span>bank</span><span class=\"sep\"><span>:</span></span><span class=\"leaf\">checking</span></span></a>"

    yit "shows the sidebar's account names part by part, in full" $ do
      get JournalR
      statusIs 200
      -- the sidebar's tree names assets:bank:checking in one row, its parents having nothing else in them
      bodyContains "<span class=\"account-name\"><span class=\"parents\">assets<span class=\"sep\"><span>:</span></span>bank</span><span class=\"sep\"><span>:</span></span><span class=\"leaf\">checking</span></span></a>"
      bodyContains "<span class=\"account-name\"><span class=\"leaf\">food</span></span></a>"

    yit "offers a report's rows of links as drop-down lists too, the page's own choices selected" $ do
      get BalancesheetR
      statusIs 200
      bodyContains "<span class=\"report-choice-name\">Report</span>"
      bodyContains "<select class=\"form-control\" data-navigate autocomplete=\"off\">"
      bodyContains ("<option value=\"" ++ defbaseurl defhost defport ++ "/balancesheet\" selected title=\"Show assets, liabilities, and net worth\">Accounts</option>")
      bodyContains ("<option value=\"" ++ defbaseurl defhost defport ++ "/incomestatement\" title=\"Show revenues and expenses\">Income statement</option>")
      bodyNotContains "<option value=\"\" selected disabled>"

    yit "selects no choice in a list when the page shows none of them, rather than a wrong one" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR  -- (the balance report keeps the list of intervals)
        addGetParam "period" "every 2 months"
      statusIs 200
      bodyContains "<option value=\"\" selected disabled></option>"

    yit "escapes account names and search terms in the statements" $ do
      get IncomestatementR
      statusIs 200
      bodyContains "<span class=\"leaf\">snacks&lt;i&gt;x</span></span></a>"
      bodyNotContains "snacks<i>x"
      request $ do
        setMethod "GET"
        setUrl IncomestatementR
        addGetParam "q" "<img src=x onerror=alert(1)>"
      statusIs 200
      bodyNotContains "<img src=x onerror"

  -- A journal whose accounts have no recognizable types has empty statements.
  uj <- fmap (either error' id) . runExceptT . journalFinalise biopts "untyped.journal" "" =<<
          readJournal'' (T.pack $ unlines  -- PARTIAL: readJournal'' should not fail
            ["2025-01-01 x"
            ,"    aaa   1"
            ,"    bbb"])
  runTests "hledger-web financial statements without account types" [] uj $ do

    yit "explains an empty statement, pointing to how account types are found" $ do
      get BalancesheetR
      statusIs 200
      bodyContains "No accounts of the types this report shows were found"
      bodyContains "hledger.html#account-types"
      bodyNotContains "balancereport"

    yit "says when a search matches nothing instead" $ do
      request $ do
        setMethod "GET"
        setUrl BalancesheetR
        addGetParam "q" "zzz"
      statusIs 200
      bodyContains "Nothing matches this search in this period."
      bodyNotContains "account-types"

  -- Typed accounts whose balances net to zero: hidden with -E, but there.
  zj <- fmap (either error' id) . runExceptT . journalFinalise biopts "zeroed.journal" "" =<<
          readJournal'' (T.pack $ unlines  -- PARTIAL: readJournal'' should not fail
            ["account assets:bank      ; type:A"
            ,"account liabilities:loan ; type:L"
            ,"2025-01-01 borrow"
            ,"    assets:bank        100"
            ,"    liabilities:loan"
            ,"2025-02-01 repay"
            ,"    assets:bank       -100"
            ,"    liabilities:loan"])
  runTests "hledger-web financial statements with -E" [("empty","")] zj $ do

    yit "says when the accounts are all hidden zero balances" $ do
      get BalancesheetR
      statusIs 200
      bodyContains "All the accounts this report shows have zero balances, which are hidden."
      bodyNotContains "account-types"

  -- A commodity directive sets the display precision; the page must apply it,
  -- as the sidebar beside it and the command line report do.
  sj <- fmap (either error' id) . runExceptT . journalFinalise biopts "styled.journal" "" =<<
          readJournal'' (T.pack $ unlines  -- PARTIAL: readJournal'' should not fail
            ["commodity $1000.00"
            ,"2025-01-05 rounding"
            ,"    (assets:bank:checking)   $1.005"])
  runTests "hledger-web balance page amount styles" [] sj $ do

    yit "renders amounts in the journal's commodity style" $ do
      get BalanceR
      statusIs 200
      bodyContains "$1.00"
      bodyNotContains "$1.005"

  -- Two accounts that net to zero, two that do not. -E means the opposite
  -- here than on the command line: hide the zero ones.
  ej <- fmap (either error' id) . runExceptT . journalFinalise biopts "empty.journal" "" =<<
          readJournal'' (T.pack $ unlines  -- PARTIAL: readJournal'' should not fail
            ["2025-01-01 out"
            ,"    assets:zeroed    100"
            ,"    income:zeroed   -100"
            ,"2025-01-02 back"
            ,"    assets:zeroed   -100"
            ,"    income:zeroed    100"
            ,"2025-01-03 kept"
            ,"    assets:kept       50"
            ,"    income:kept      -50"])
  runTests "hledger-web balance page zero items" [] ej $ do

    yit "shows zero items by default, as the sidebar does" $ do
      get BalanceR
      statusIs 200
      bodyContains "href=\"register?q=inacct:assets:zeroed\""
      -- a zero sidebar amount has an empty register, and no link
      bodyNotContains "inacct%3Aassets%3Azeroed\" title=\"Show the transactions that make up this balance\""
      bodyContains "inacct%3Aassets%3Akept\" title=\"Show the transactions that make up this balance\""

    yit "hides them when the sidebar does (the e key's cookie)" $ do
      testSetCookie defaultSetCookie{setCookieName = "hideemptyaccts", setCookieValue = "1"}
      get BalanceR
      statusIs 200
      bodyContains "href=\"register?q=inacct:assets:kept\""
      bodyNotContains "href=\"register?q=inacct:assets:zeroed\""

  runTests "hledger-web with -E" [("empty","")] ej $ do

    yit "hides zero items, the opposite of the command line" $ do
      get BalanceR
      statusIs 200
      bodyContains "href=\"register?q=inacct:assets:kept\""
      bodyNotContains "href=\"register?q=inacct:assets:zeroed\""

  runTests "hledger-web with --monthly" [("monthly","")] bj $ do

    yit "keeps the interval the server was started with" $ do
      get BalanceR
      statusIs 200
      bodyContains ">2025-01<"
      bodyContains ">2025-02<"

    yit "and still takes a period parameter over it" $ do
      request $ do
        setMethod "GET"
        setUrl BalanceR
        addGetParam "period" "yearly"
      statusIs 200
      bodyContains ">2025<"
      bodyNotContains ">2025-01<"

  -- #2127
  -- XXX I'm pretty sure this test lies, ie does not match production behaviour.
  -- (test with curl -s http://localhost:5000/journal | rg '(href)="[\w/].*?"' -o )
  -- App root setup is a maze of twisty passages, all alike.
  -- runTests "hledger-web with --base-url"
  --   [("base-url","https://base")] nulljournal $ do
  --   yit "hyperlinks respect --base-url" $ do
  --     get JournalR
  --     statusIs 200
  --     bodyContains "href=\"https://base"
  --     bodyContains "src=\"https://base"

  -- #2139
  -- XXX Not passing.
  -- Static root setup is a maze of twisty passages, all different.
  -- runTests "hledger-web with --base-url, --file-url"
  --   [("base-url","https://base"), ("file-url","https://files")] nulljournal $ do
  --   yit "static file hyperlinks respect --file-url, others respect --base-url" $ do
  --     get JournalR
  --     statusIs 200
  --     bodyContains "href=\"https://base"
  --     bodyContains "src=\"https://files"

  -- Tests for the write side: yesod's CSRF protection, and the restriction of
  -- file access to the journal's own files. These use a journal in a temp file,
  -- so that if one of these protections ever fails, the test writes there
  -- rather than to the journal the developer happens to have configured.
  tmpdir <- getTemporaryDirectory
  let
    jfile = tmpdir </> "hledger-web-test.journal"
    jtext = T.pack $ unlines
      ["2025-01-01 gift"
      ,"    assets:bank:checking      10"
      ,"    income:gifts"
      ]
    -- A path is only editable if it is one of the journal's own files, so
    -- these must all be refused however they are spelled.
    otherfiles =
      ["/etc/passwd"
      ,"../../../../etc/passwd"
      ,"....//....//etc/passwd"
      ,jfile ++ "/../../etc/passwd"
      ]
  TIO.writeFile jfile jtext
  let wiopts = rawOptsToInputOpts d usecolor $ mkRawOpts [("file", jfile)]
  wpj <- readJournal'' jtext
  wj <- fmap (either error' id) . runExceptT $ journalFinalise wiopts jfile jtext wpj
  runTests "hledger-web write requests" [("file", jfile), ("allow", "edit")] wj $ do

    yit "puts a CSRF token in the add form" $ do
      get JournalR
      statusIs 200
      bodyContains "name=\"_token\""

    -- These three post the same valid, balanced transaction, and differ only
    -- in the CSRF token, so that the two failures can only be about the token.
    -- The form is wrapped in identifyForm, so _formid must be sent too, or the
    -- post is ignored as FormMissing and these would pass either way.
    -- Both postings send an explicit amount: the form pairs the account and
    -- amount params by position, and yesod-test before 1.7.0 sends repeated
    -- params in reverse order, which would leave an account without its amount.
    let postTransaction desc = do
          setMethod "POST"
          setUrl AddR
          addPostParam "_formid" "identify-add"
          addPostParam "date" "2025-02-02"
          addPostParam "description" desc
          addPostParam "account" "assets:bank:checking"
          addPostParam "amount" "1"
          addPostParam "account" "income:gifts"
          addPostParam "amount" "1"  -- typed positive: money received (stored negated)

    yit "does not add a transaction when the CSRF token is missing" $ do
      request $ postTransaction "CsrfNoToken"
      bodyNotContains "Transaction added"
      journalFileLacks jfile "CsrfNoToken"

    yit "does not add a transaction when the CSRF token is wrong" $ do
      request $ do
        postTransaction "CsrfBadToken"
        addPostParam "_token" "not-the-token"
      bodyNotContains "Transaction added"
      journalFileLacks jfile "CsrfBadToken"

    -- The control for the two tests above: the same request, with a real
    -- token, is accepted. Without this they could pass for the wrong reason.
    -- After an add, back to the page the form was opened from, with its
    -- query; to the journal when that is not one of the app's own pages.
    let addFrom desc back = do
          get JournalR
          statusIs 200
          request $ do
            postTransaction desc
            addPostParam "back" back
            addToken
          statusIs 303
          followRedirect

    yit "goes back to the page the add form was opened from, its search and period kept" $ do
      get (RegisterR, [("q", "inacct:assets:bank:checking"), ("period", "2025-02")])
      statusIs 200
      bodyContains "name=\"back\" value=\"/register?q=inacct%3Aassets%3Abank%3Achecking&amp;period=2025-02\""
      url <- addFrom "BackToRegister" "/register?q=inacct%3Aassets%3Abank%3Achecking&period=2025-02"
      assertEq "should be back on the register" url
        (Right "http://127.0.0.1:5000/register?q=inacct%3Aassets%3Abank%3Achecking&period=2025-02")
      bodyContains "Transaction added"

    yit "links the add page naming the page to come back to" $ do
      get BalancesheetR
      statusIs 200
      bodyContains "/add?back=%2Fbalancesheet\""
      get (AddR, [("back", "/balancesheet")])
      statusIs 200
      bodyContains "name=\"back\" value=\"/balancesheet\""

    yit "still offers an archived account when editing an entry that is on it" $ do
      liftIO $ TIO.appendFile jfile "\naccount assets:closed   ; archived:\n\n2019-01-01 OnArchived\n    assets:closed    1\n    income:gifts    -1\n"
      get JournalR
      statusIs 200
      bodyNotContains "<option value=\"assets:closed\""
      n <- fromIntegral . length . filter (T.isPrefixOf "20") . T.lines <$> liftIO (TIO.readFile jfile)
      get (TransactionR n)
      statusIs 200
      bodyContains "value=\"OnArchived\""
      bodyContains "<option value=\"assets:closed\""

    yit "goes to the journal, not to another site, for a page that is not the app's" $
      forM_ ["https://example.com/", "//example.com/journal", "/\\example.com", "/add", "/nosuchpage", ""] $ \back -> do
        url <- addFrom "BackElsewhere" back
        assertEq ("for " ++ show back) url (Right "http://127.0.0.1:5000/journal")

    yit "adds a transaction when the CSRF token is present" $ do
      get JournalR
      statusIs 200
      request $ do
        postTransaction "CsrfGoodToken"
        addToken  -- from the page just fetched
      statusIs 303  -- a successful add redirects to the journal
      _ <- followRedirect
      bodyContains "Transaction added"
      txt <- liftIO $ TIO.readFile jfile
      assertEq "journal should contain the added transaction"
        (T.isInfixOf "CsrfGoodToken" txt) True

    -- A newline in a field which is written verbatim (description, code,
    -- account name) would split the entry across lines in the journal file,
    -- injecting whatever follows as a directive - eg an include, which would
    -- make hledger read another file. Newlines must be collapsed on the way
    -- in, by both the add form and the JSON API.

    yit "does not let the add form write a newline into the journal" $ do
      get JournalR
      statusIs 200
      request $ do
        postTransaction "AddFormNewline\ninclude /etc/passwd"
        addToken  -- from the page just fetched
      journalFileLacks jfile "\ninclude /etc/passwd"
      txt <- liftIO $ TIO.readFile jfile
      assertEq "the description should be written on one line"
        (T.isInfixOf "AddFormNewline include /etc/passwd" txt) True

    -- The JSON API does not go through the form, so it needs the same
    -- treatment - and it has no CSRF token to stop a direct client.
    yit "does not let the JSON API write a newline into the journal" $ do
      let t = nulltransaction
            { tdate = fromGregorian 2025 4 4
            , tdescription = "JsonNewline\ninclude /etc/passwd"
            , tpostings =
              [ nullposting{paccount = "assets:bank:checking", pamount = mixedAmount (num 1)}
              , nullposting{paccount = "income:gifts",         pamount = mixedAmount (num (-1))}
              ]
            }
      request $ do
        setMethod "PUT"
        setUrl AddR
        addRequestHeader ("Content-Type", "application/json")
        setRequestBody $ encode t
      journalFileLacks jfile "\ninclude /etc/passwd"
      txt <- liftIO $ TIO.readFile jfile
      assertEq "the description should be written on one line"
        (T.isInfixOf "JsonNewline include /etc/passwd" txt) True

    -- Likewise for the edit form: the same save, with and without the token.
    let editJournal fld desc = do
          setMethod "POST"
          setUrl (EditR jfile)
          addPostParam "_formid" "identify-edit"
          addPostParam fld $
            "2025-03-03 " <> desc <> "\n    assets:bank:checking  1\n    income:gifts\n"

    yit "does not save the journal when the CSRF token is missing" $ do
      get (EditR jfile)
      statusIs 200
      fld <- editFieldName
      request $ editJournal fld "CsrfEdit"
      bodyNotContains "Saved journal"
      journalFileLacks jfile "CsrfEdit"

    yit "saves the journal when the CSRF token is present" $ do
      get (EditR jfile)
      statusIs 200
      fld <- editFieldName
      request $ do
        editJournal fld "CsrfEditOk"
        addToken  -- from the page just fetched
      txt <- liftIO $ TIO.readFile jfile
      assertEq "journal should contain the saved text"
        (T.isInfixOf "CsrfEditOk" txt) True

    yit "serves its own journal file for editing" $ do
      get (EditR jfile)
      statusIs 200

    -- The transaction page (TransactionR): the add form filled from an
    -- entry, which saves over it in the file, and a delete button. Each test
    -- adds the entry it works on, so the order the tests run in does not
    -- matter: the entry added last is the last in the file, so its index is
    -- the number of entries there, and its text runs to the next blank line.
    let entries = fromIntegral . length . filter (T.isPrefixOf "20") . T.lines :: T.Text -> Integer
        addEntry desc = do
          get JournalR
          statusIs 200
          request $ do
            postTransaction desc
            addToken
          statusIs 303
          txt <- liftIO $ TIO.readFile jfile
          let original = T.unlines $ takeWhile (not . T.null) $ dropWhile (not . T.isInfixOf desc) $ T.lines txt
          pure (entries txt, original)
        -- the form's fields for a saved entry, as the page would post them
        saveEntry n original desc = do
          setMethod "POST"
          setUrl (TransactionR n)
          addPostParam "_formid" "identify-add"
          addPostParam "original" original
          addPostParam "date" "2025-02-05"
          addPostParam "description" desc
          addPostParam "status" "1"  -- unmarked
          addPostParam "account" "assets:bank:checking"
          addPostParam "amount" "2"
          addPostParam "account" "income:gifts"
          addPostParam "amount" "2"  -- typed positive: money received (stored negated)

    yit "links each journal entry to its page" $ do
      (n, _) <- addEntry "TxnPageLink"
      get JournalR
      statusIs 200
      bodyContains ("/transaction/" ++ show n ++ "\"")

    yit "shows an entry's page: a card with its facts, Edit and Delete, and the add form filled from it" $ do
      (n, _) <- addEntry "TxnPageShow"
      get (TransactionR n)
      statusIs 200
      htmlAnyContain ".entry-view-facts dd" "TxnPageShow"
      htmlAnyContain ".entry-view-facts dd" "checking"
      -- the date opens the journal on its day, the payee its entries
      htmlAnyContain ".entry-view-date a" "2025-02-02"
      htmlAnyContain ".entry-view-facts dd a" "TxnPageShow"
      bodyContains "journal?q=payee%3ATxnPageShow"
      htmlAnyContain ".entry-actions a.entry-edit-button" "Edit"
      bodyContains "class=\"form entry-edit-form\""
      bodyContains "value=\"TxnPageShow\""
      bodyContains "value=\"2025-02-02\""
      bodyContains "name=\"original\""
      bodyContains "name=\"action\" value=\"delete\""

    yit "has no page for an entry that is not there" $ do
      get (TransactionR 999999)
      statusIs 404

    yit "saves a changed entry in place of the old one" $ do
      (n, original) <- addEntry "TxnSaveBefore"
      get (TransactionR n)
      statusIs 200
      request $ do
        saveEntry n original "TxnSaveAfter"
        addToken_ "#addform"  -- the page has a second form, to delete
      statusIs 303
      txt <- liftIO $ TIO.readFile jfile
      assertEq "the file should have the changed entry" (T.isInfixOf "2025-02-05 TxnSaveAfter" txt) True
      assertEq "the file should no longer have the old entry" (T.isInfixOf "TxnSaveBefore" txt) False
      assertEq "the other entries should still be there" (entries txt) n

    yit "refuses to save over an entry that changed after the page was made" $ do
      (n, _) <- addEntry "TxnStale"
      get (TransactionR n)
      statusIs 200
      request $ do
        saveEntry n "2025-02-02 TxnStale (as it was)\n" "TxnStaleChanged"
        addToken_ "#addform"
      statusIs 303
      journalFileLacks jfile "TxnStaleChanged"
      txt <- liftIO $ TIO.readFile jfile
      assertEq "the entry should be as it was" (T.isInfixOf "TxnStale" txt) True

    yit "does not save an entry when the CSRF token is missing" $ do
      (n, original) <- addEntry "TxnSaveNoToken"
      request $ saveEntry n original "TxnSaveNoTokenChanged"
      journalFileLacks jfile "TxnSaveNoTokenChanged"

    yit "deletes an entry" $ do
      (n, original) <- addEntry "TxnDeleteMe"
      get (TransactionR n)
      statusIs 200
      request $ do
        setMethod "POST"
        setUrl (TransactionR n)
        addToken_ "#deleteform"
        addPostParam "action" "delete"
        addPostParam "original" original
      statusIs 303
      journalFileLacks jfile "TxnDeleteMe"
      txt <- liftIO $ TIO.readFile jfile
      assertEq "the other entries should still be there" (entries txt) (n - 1)
      assertEq "the file should end with the last entry, not a blank line" (T.isSuffixOf "\n\n" txt) False

    -- An amount typed on an income account is money received, which the
    -- books have as a negative posting; and a bare amount takes the currency
    -- picked beside it. (Both rows send an amount: yesod-test may send
    -- repeated params in reverse order, see above.)
    let addTyped desc rows = do
          get JournalR
          statusIs 200
          request $ do
            setMethod "POST"
            setUrl AddR
            addToken
            addPostParam "_formid" "identify-add"
            addPostParam "date" "2025-02-02"
            addPostParam "description" desc
            forM_ rows $ \(acct, amt, cmdty) -> do
              addPostParam "account" acct
              addPostParam "amount" amt
              addPostParam "commodity" cmdty
          statusIs 303
          txt <- liftIO $ TIO.readFile jfile
          pure $ takeWhile (not . T.null) $ dropWhile (not . T.isInfixOf desc) $ T.lines txt

    yit "stores an amount typed on an income account as money received" $ do
      ls <- addTyped "IncomeTyped" [("income:gifts", "25", ""), ("assets:bank:checking", "25", "")]
      assertEq "the income posting should be negative" (any (\l -> T.isInfixOf "income:gifts" l && T.isInfixOf "-25" l) ls) True
      assertEq "the asset posting should be positive" (any (\l -> T.isInfixOf "assets:bank:checking" l && T.isInfixOf " 25" l && not (T.isInfixOf "-25" l)) ls) True

    yit "adds the currency picked beside a bare amount" $ do
      ls <- addTyped "CurrencyPicked" [("assets:bank:checking", "5", "EUR"), ("income:gifts", "5", "EUR")]
      assertEq "the amount should be in euros" (any (T.isInfixOf "5 EUR") ls) True

    yit "names a transfer without a description as one in the journal, with an icon slot before every title" $ do
      get JournalR
      statusIs 200
      request $ do
        setMethod "POST"
        setUrl AddR
        addToken
        addPostParam "_formid" "identify-add"
        addPostParam "date" "2025-02-04"
        addPostParam "description" ""
        forM_ ["assets:bank:checking", "income:gifts"] $ \acct -> do
          addPostParam "account" acct
          addPostParam "amount" "1"
          addPostParam "commodity" ""
      statusIs 303
      get JournalR
      statusIs 200
      bodyContains "<span class=\"entry-icon\" aria-hidden=\"true\"></span>"
      -- (money from an income account is earning, not a transfer: no name for it)
      htmlNoneContain ".transactionsreport td.description .entry-kind" "Transfer"

    yit "offers only the accounts with nothing under them: a group is not a place to post to" $ do
      get JournalR
      statusIs 200
      bodyContains "<option value=\"assets:bank:checking\""
      -- (the top level, "assets", is a category heading in the first list, not an account)
      bodyNotContains "<option value=\"assets:bank\""

    yit "starts a new entry on the register's account: paid from an asset, or being an expense" $ do
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:bank:checking"
      statusIs 200
      bodyContains "data-current-row=\"2\""
      bodyContains "<option value=\"assets:bank:checking\" selected>"
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:income:gifts"
      statusIs 200
      bodyContains "data-current-row=\"1\""
      bodyContains "<option value=\"income:gifts\" data-category=\"income:gifts\" selected>"
      -- the journal starts on the books' usual account, as before
      get JournalR
      statusIs 200
      bodyContains "data-current-row=\"\""

    yit "marks a message saying something was done, which the page lets go; not an error" $ do
      _ <- addTyped "MessageDone" [("assets:bank:checking", "1", ""), ("income:gifts", "1", "")]
      get JournalR
      statusIs 200
      htmlAnyContain "#message.message-done" "Transaction added."
      -- the mark goes with the message
      get JournalR
      statusIs 200
      htmlCount "#message" 0

    yit "offers the books' notes, and each payee's own, to the add form" $ do
      get JournalR
      statusIs 200
      request $ do
        setMethod "POST"
        setUrl AddR
        addToken
        addPostParam "_formid" "identify-add"
        addPostParam "date" "2025-02-03"
        addPostParam "description" "Grocer"
        addPostParam "note" "lunch money"
        forM_ ["income:gifts", "assets:bank:checking"] $ \acct -> do
          addPostParam "account" acct
          addPostParam "amount" "5"
          addPostParam "commodity" ""
      statusIs 303
      get JournalR
      statusIs 200
      bodyContains "<datalist id=\"notenames\">"
      bodyContains "<option value=\"lunch money\">"
      bodyContains "<option value=\"Grocer\" data-notes=\"lunch money\">"

    yit "lists the currencies as the books write them, dollars first" $ do
      -- (the test books' amounts are bare: two currencies have to be brought in)
      _ <- addTyped "CurrencyDollars" [("assets:bank:checking", "5", "$"), ("income:gifts", "5", "$")]
      _ <- addTyped "CurrencyEuros" [("assets:bank:checking", "5", "EUR"), ("income:gifts", "5", "EUR")]
      get JournalR
      statusIs 200
      bodyContains "<option value=\"$\" selected>$</option>"
      bodyContains "<option value=\"EUR\">EUR</option>"
      bodyNotContains ">USD</option>"

    yit "does not delete an entry when the CSRF token is missing" $ do
      (n, original) <- addEntry "TxnKeepMe"
      request $ do
        setMethod "POST"
        setUrl (TransactionR n)
        addPostParam "action" "delete"
        addPostParam "original" original
      statusIs 403
      txt <- liftIO $ TIO.readFile jfile
      assertEq "the entry should still be there" (T.isInfixOf "TxnKeepMe" txt) True

    forM_ otherfiles $ \otherfile -> do
      yit ("refuses to edit " ++ otherfile) $ do
        get (EditR otherfile)
        statusIs 404
      yit ("refuses to download " ++ otherfile) $ do
        get (DownloadR otherfile)
        statusIs 404

  -- The recurring rules: listed, added, changed in place, deleted. The
  -- rule's form is the add form with a schedule above it.
  runTests "hledger-web recurring rules" [("file", jfile), ("allow", "add")] wj $ do

    yit "writes twice a month as two monthly rules, on the first 1st and 15th from the date" $ do
      get RecurringNewR
      statusIs 200
      bodyContains "Twice a month, on the 1st and the 15th"
      request $ do
        setMethod "POST"
        setUrl RecurringNewR
        addToken
        addPostParam "_formid" "identify-add"
        addPostParam "date" "2025-02-20"
        addPostParam "description" "TwiceRule"
        addPostParam "schedule" "7"   -- the seventh, after the six rhythms: twice a month
        addPostParam "account" "expenses:rent"
        addPostParam "amount" "5"
        addPostParam "account" "assets:bank:checking"
        addPostParam "amount" "-5"
      statusIs 303
      txt <- liftIO $ TIO.readFile jfile
      assertEq "a rule from the 1st" (T.isInfixOf "~ monthly from 2025-03-01  TwiceRule  ; recurring:1" txt) True
      assertEq "and one from the 15th, numbered after it" (T.isInfixOf "~ monthly from 2025-03-15  TwiceRule  ; recurring:2" txt) True
      -- (both deleted again, for the other tests)
      forM_ [1 :: Int, 2] $ \_ -> do
        txt' <- liftIO $ TIO.readFile jfile
        let original = T.unlines $ takeWhile (not . T.null) $ dropWhile (not . T.isInfixOf "TwiceRule") $ T.lines txt'
        get (RecurringRuleR 1)
        statusIs 200
        request $ do
          setMethod "POST"
          setUrl (RecurringRuleR 1)
          addToken_ "#deleteform"
          addPostParam "action" "delete"
          addPostParam "original" original
        statusIs 303
      journalFileLacks jfile "TwiceRule"

    yit "lists, adds, changes and deletes a rule, written as a periodic transaction" $ do
      get RecurringR
      statusIs 200
      bodyContains "Add a rule"
      get RecurringNewR
      statusIs 200
      bodyContains "name=\"schedule\""
      request $ do
        setMethod "POST"
        setUrl RecurringNewR
        addToken
        addPostParam "_formid" "identify-add"
        addPostParam "date" "2025-02-02"
        addPostParam "description" "RuleTyped"
        addPostParam "schedule" "3"   -- the third: every month
        addPostParam "account" "expenses:rent"
        addPostParam "amount" "5"
        addPostParam "account" "assets:bank:checking"
        addPostParam "amount" "-5"
      statusIs 303
      txt <- liftIO $ TIO.readFile jfile
      assertEq "the rule is in the file" (T.isInfixOf "~ monthly from 2025-02-02  RuleTyped  ; recurring:1" txt) True
      get RecurringR
      statusIs 200
      bodyContains "RuleTyped"
      bodyContains "Every month"
      bodyContains "Next: "
      get (RecurringRuleR 1)
      statusIs 200
      bodyContains "value=\"RuleTyped\""
      let original = T.unlines $ takeWhile (not . T.null) $ dropWhile (not . T.isInfixOf "RuleTyped") $ T.lines txt
      request $ do
        setMethod "POST"
        setUrl (RecurringRuleR 1)
        addToken_ "#addform"
        addPostParam "_formid" "identify-add"
        addPostParam "original" original
        addPostParam "date" "2025-02-02"
        addPostParam "description" "RuleTyped"
        addPostParam "schedule" "2"   -- every 2 weeks
        addPostParam "account" "expenses:rent"
        addPostParam "amount" "7"
        addPostParam "account" "assets:bank:checking"
        addPostParam "amount" "-7"
      statusIs 303
      txt2 <- liftIO $ TIO.readFile jfile
      assertEq "the rule changed in place" (T.isInfixOf "~ every 2 weeks from 2025-02-02  RuleTyped  ; recurring:1" txt2) True
      assertEq "with its new amount" (T.isInfixOf "expenses:rent" txt2 && T.isInfixOf "  7\n" txt2) True
      let original2 = T.unlines $ takeWhile (not . T.null) $ dropWhile (not . T.isInfixOf "RuleTyped") $ T.lines txt2
      get (RecurringRuleR 1)
      statusIs 200
      bodyContains "Every 2 weeks"
      request $ do
        setMethod "POST"
        setUrl (RecurringRuleR 1)
        addToken_ "#deleteform"
        addPostParam "action" "delete"
        addPostParam "original" original2
      statusIs 303
      journalFileLacks jfile "RuleTyped"

  -- A showroom shows the forms and the pencils, and saves nothing.
  runTests "hledger-web showroom" [("file", jfile), ("allow", "add"), ("showroom", "")] wj $ do

    yit "shows the add form and the pencils, but saves nothing" $ do
      get JournalR
      statusIs 200
      bodyContains "name=\"_token\""
      bodyContains "/transaction/1\""
      request $ do
        setMethod "POST"
        setUrl AddR
        addToken
        addPostParam "_formid" "identify-add"
        addPostParam "date" "2025-02-02"
        addPostParam "description" "ShowroomTyped"
        addPostParam "account" "assets:bank:checking"
        addPostParam "amount" "1"
        addPostParam "account" "income:gifts"
        addPostParam "amount" "1"
      statusIs 303
      _ <- followRedirect
      bodyContains "This is a showroom: nothing is saved."
      journalFileLacks jfile "ShowroomTyped"

  -- A number in the search box is an amount. Each entry's description says
  -- what it is there for; the accounts are named for the reports' sake.
  numberj <- fmap (either error' id) . runExceptT . journalFinalise biopts "number.journal" "" =<<
          readJournal'' (T.pack $ unlines $  -- PARTIAL: readJournal'' should not fail
            ["commodity $1,000.00", "commodity 1000.00 EUR"] ++
            concat
              [ header : ["    " ++ p | p <- postings] ++ ["    assets:cash"]
              | (header, postings) <-
                  [ ("2025-01-01 Exact",          ["expenses:food     $74.00"])
                  , ("2025-01-02 Cents",          ["expenses:food     $74.99"])
                  , ("2025-01-03 Next",           ["expenses:fuel     $75.00"])
                  , ("2025-01-04 Small",          ["expenses:fuel     $17.23"])
                  , ("2025-01-05 Larger",         ["expenses:fuel     $117.23"])
                  , ("2025-01-06 Thousands",      ["expenses:fuel     $4321.09"])
                  , ("2025-01-07 Split",          ["expenses:gifts    $80.00", "expenses:games    $20.00"])
                  , ("2025-01-08 Euros",          ["expenses:fuel     74.50 EUR"])
                  , ("2025-01-09 Size 17,23",     ["expenses:fuel     $1.00"])
                  , ("2026-01-01 Bus 74 ticket",  ["expenses:fuel     $5.00"])
                  , ("2026-01-02 (1074) Coded",   ["expenses:fuel     $6.00"])
                  , ("2026-01-03 Numbered",       ["expenses:room 74  $7.00"])
                  , ("2026-01-04 Half",           ["expenses:fuel     $12.50"])
                  , ("2026-01-05 Bignum",           ["expenses:fuel     $2026.00"]) ] ])
  runTests "hledger-web search by amount" [] numberj $ do
    let labels = ["Exact", "Cents", "Next", "Small", "Larger", "Thousands", "Split", "Euros", "Size 17,23"
                 ,"Bus 74 ticket", "Coded", "Numbered", "Half", "Bignum"] :: [T.Text]
        lastyear = take 9 labels
        search route q = do
          request $ do
            setMethod "GET"
            setUrl route
            addGetParam "q" q
          statusIs 200
          withResponse $ \SResponse{simpleBody} -> return $ TL.toStrict $ TLE.decodeUtf8 simpleBody
        found route q = do
          body <- search route q
          return [l | l <- labels, (">" <> l <> "<") `T.isInfixOf` body]
        finds q expected = found JournalR q >>= \ls -> assertEq (T.unpack q) ls expected
        near74 = ["Exact", "Cents", "Euros", "Bus 74 ticket", "Coded", "Numbered"]
        but ls = filter (`notElem` ls) labels

    yit "finds a whole number in one posting's amount, cents aside, or in a text" $ do
      for_ ["74", "$74", "74$", "74€", "₽74"] $ \q -> finds q near74
      finds "20" ["Split"]
      finds "$100" ["Split"]
      finds "4321" ["Thousands"]
      finds "4,321" ["Thousands"]
      finds "0" ["Coded"]

    yit "finds a number with decimals as exactly that amount" $ do
      finds "74.00" ["Exact"]
      finds "74.99" ["Cents"]
      finds "17.23" ["Small"]
      finds "12.5" ["Half"]
      finds "12.500" ["Half"]
      for_ ["4321.09", "4,321.09", "$4,321.09", "4321.09€"] $ \q -> finds q ["Thousands"]
      finds "74.01" []

    yit "does not read a number as a date" $ do
      finds "2026" ["Bignum"]
      finds "2025" []
      finds "date:2025" lastyear

    yit "negates a number, and combines it with other terms" $ do
      finds "not:74" $ but near74
      finds "not:$74" $ but near74
      finds "not:12.5" $ but ["Half"]
      finds "bus 74" ["Bus 74 ticket"]
      finds "74 food" ["Exact", "Cents"]
      finds "74 date:2025" ["Exact", "Cents", "Euros"]
      finds "74 not:74.99" $ filter (/= "Cents") near74
      finds "80 20" ["Split"]

    yit "leaves other terms as they were" $ do
      finds "amt:74" ["Exact"]
      finds "desc:74" ["Bus 74 ticket"]
      finds "find:74.99" ["Cents"]
      finds "::74.99" ["Cents"]
      finds "17,23" ["Size 17,23"]
      finds "1e3" []
      finds "-74" ["Exact", "Cents", "Euros"]   -- (in the text of the other posting's amount)
      finds "2026-01" $ drop 9 labels

    yit "reads a number the same way in the register and the reports" $ do
      ls <- found RegisterR "$74"
      assertEq "the register" ls near74
      ls2 <- found RegisterR "inacct:expenses:food 74.99"
      assertEq "an account's register" ls2 ["Cents"]
      for_ [BalanceR, IncomestatementR] $ \route -> do
        _ <- search route "$74"
        -- (the entries whole: both amounts of about 74 dollars, and the smaller ones)
        htmlAnyContain "#main-content td" "148.99"
        htmlAnyContain "#main-content td" "room 74"
        htmlNoneContain "#main-content td" "gifts"
        _ <- search route "74.99"
        htmlAnyContain "#main-content td" "74.99"
        htmlNoneContain "#main-content td" "room 74"
        htmlNoneContain "#main-content td" "fuel"

  -- A receipt's photo, read by the --receipt-reader command. The one here
  -- keeps what it was asked, and answers what the test wrote for it.
  receiptj <- fmap (either error' id) . runExceptT . journalFinalise biopts "receipt.journal" "" =<<
          readJournal'' (T.pack $ unlines  -- PARTIAL: readJournal'' should not fail
            ["account expenses:food:groceries"
            ,"account expenses:old             ; archived:"
            ,"account assets:cash"
            ,"account assets:savings           ; last4: none"
            ,"account liabilities:card         ; last4: 4242"
            ,"account liabilities:other card   ; last4: 1234 12345 0987"
            ,"2026-12-01 Bookshop"
            ,"    expenses:old              10 EUR"
            ,"    assets:cash"
            ,"2026-12-02 Corner Market | milk"
            ,"    expenses:food:groceries   $10"
            ,"    liabilities:card"
            ,"2026-12-09 Corner Market"
            ,"    expenses:food:groceries   $20"
            ,"    liabilities:card"])
  -- payees with a more or less settled category
  settledj <- fmap (either error' id) . runExceptT . journalFinalise biopts "settled.journal" "" =<<
          readJournal'' (T.pack $ unlines $  -- PARTIAL: readJournal'' should not fail
            ["account expenses:food"
            ,"account expenses:gifts"
            ,"account expenses:home"
            ,"account expenses:old             ; archived:"
            ,"account assets:cash"
            ,"account assets:savings"] ++
            concat
              [ ("2026-12-01 " ++ payee) : ["    " ++ a ++ "   $1" | a <- accts] ++ ["    assets:cash"]
              | (payee, accts) <-
                  [ ("Always Food", ["expenses:food"]), ("Always Food", ["expenses:food"]), ("Always Food", ["expenses:food"])
                  , ("Mostly Home", ["expenses:home"]), ("Mostly Home", ["expenses:food"]), ("Mostly Home", ["expenses:home"])
                  , ("One Split", ["expenses:food", "expenses:home"])
                  , ("Only Transfer", ["assets:savings"])
                  -- more postings to food, more entries with home; and one entry with no category offered
                  , ("Two Lines", ["expenses:food", "expenses:food", "expenses:food"])
                  , ("Two Lines", ["expenses:home"]), ("Two Lines", ["expenses:home", "expenses:gifts"])
                  , ("Two Lines", ["expenses:old"]) ] ])
  withTempConfigDir $ \dir -> do
    let reader = dir </> "reader"
        photo = dir </> "receipt.png"
        png = B64.decodeLenient "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg=="
        readerAnswers :: Int -> T.Text -> YesodExample App ()
        readerAnswers code response = liftIO $ do
          TIO.writeFile (reader ++ ".response") response
          writeFile (reader ++ ".exit") (show code)
        -- what is left of a reading with these fields
        checked fields = do
          readerAnswers 0 $ TL.toStrict $ TLE.decodeUtf8 $ encode $ object fields
          postPhoto photo "image/png"
          statusIs 200
          jsonBody
        errorIs status msg = do
          statusIs status
          body <- jsonBody
          assertEq "the error" body $ object ["error" .= (msg :: T.Text)]
    BS.writeFile photo png
    writeScript reader ["cat > \"$0.request\"; cat \"$0.response\"; exit \"$(cat \"$0.exit\" 2>/dev/null || echo 0)\""]

    runTests "hledger-web receipt reader" [("allow", "add"), ("receipt-reader", reader)] receiptj $ do

      yit "answers the reading, keeping only valid fields" $ do
        let whole =
              [ "amount" .= ("37.36" :: T.Text), "date" .= ("2026-12-29" :: T.Text), "payee" .= ("Corner Market" :: T.Text)
              , "category" .= ("expenses:food:groceries" :: T.Text), "account" .= ("liabilities:card" :: T.Text)
              , "note" .= ("milk, eggs" :: T.Text) ]
            keeps what fields kept = checked fields >>= \v -> assertEq what v (object kept)
            text k v = k .= (v :: T.Text)
        keeps "a valid reading" whole (text "currency" "$" : whole)
        keeps "nothing valid"
          [ text "amount" "abc", text "date" "12/29/2026", text "category" "expenses:nope"
          , text "account" "expenses:food:groceries", text "payee" (T.replicate 81 "x"), text "note" "milk\neggs" ] []
        keeps "a payee of 80 characters" [text "payee" (T.replicate 80 "x")] [text "payee" (T.replicate 80 "x")]
        keeps "nothing read" [text k "" | k <- ["amount", "currency", "date", "payee", "category", "account", "note"]] []
        keeps "archived, or not known here" [text "category" "expenses:old", text "total" "5"] []
        keeps "not strings" ["amount" .= (5 :: Int), "payee" .= object [text "name" "Corner Market"]] []
        for_ ["0", "0.00", "-5", "1.234", "1,234.00", "5.", ".5", "$5", " 5", "1234567890123"] $ \a ->
          keeps ("the amount " ++ T.unpack a) [text "amount" a] []
        keeps "an amount of 12 characters" [text "amount" "123456789.12"] [text "amount" "123456789.12", text "currency" "$"]
        for_ ["\t", "\0", "\ESC", "\x2028"] $ \c ->
          keeps ("text with " ++ show c) [text "payee" ("Corner" <> c <> "Market"), text "note" ("milk" <> c)] []
        for_ ["2026-02-30", "2026-2-3", "2026-12-29 "] $ \a ->
          keeps ("the date " ++ T.unpack a) [text "date" a] []
        today <- liftIO getCurrentDay
        let dayFromNow n = text "date" $ T.pack $ show $ addDays n today
        keeps "tomorrow, as it may be where the person is" [dayFromNow 1] [dayFromNow 1]
        keeps "a later date" [dayFromNow 2, text "payee" "Corner Market"] [text "payee" "Corner Market"]
        keeps "a currency of the books" [text "amount" "5", text "currency" "EUR"] [text "amount" "5", text "currency" "EUR"]
        -- an amount in no currency named is in the default one, and the answer says so
        for_ [[], [text "currency" ""], ["currency" .= Null]] $ \c ->
          keeps "an unsure currency" (text "amount" "5" : c) [text "amount" "5", text "currency" "$"]
        keeps "no currency without an amount" [text "currency" "", text "payee" "Corner Market"] [text "payee" "Corner Market"]
        keeps "a currency not in the books" [text "amount" "5", text "currency" "XYZ", text "payee" "Corner Market"] [text "payee" "Corner Market"]

      yit "tells the reader what the books know" $ do
        _ <- checked []
        mrequest <- liftIO $ decodeFileStrict (reader ++ ".request")
        day <- liftIO getCurrentDay
        assertEq "the request" mrequest $ Just $ object
          [ "today" .= show day
          , "media_type" .= ("image/png" :: T.Text)
          , "image" .= TE.decodeUtf8 (B64.encode png)
          , "currencies" .= ["$", "EUR" :: T.Text]
          , "categories" .= ["expenses:food:groceries" :: T.Text]
          , "payees" .=
              [ object ["name" .= ("Corner Market" :: T.Text), "category" .= ("expenses:food:groceries" :: T.Text)
                       , "category_uses" .= (2 :: Int), "uses" .= (2 :: Int), "account" .= ("liabilities:card" :: T.Text)]
              , object ["name" .= ("Bookshop" :: T.Text), "account" .= ("assets:cash" :: T.Text)] ]
          , "accounts" .=
              [ object ["name" .= ("liabilities:card" :: T.Text), "last4" .= ("4242" :: T.Text)]
              , object ["name" .= ("liabilities:other card" :: T.Text), "last4" .= ("1234 0987" :: T.Text)] ]
          ]

      yit "asks the reader to be thorough when the form does" $ do
        readerAnswers 0 "{}"
        for_ [([("thorough", "1")], Just (Bool True)), ([("thorough", "")], Nothing), ([], Nothing)] $ \(params, expected) -> do
          postPhotoWith params photo "image/png"
          statusIs 200
          mrequest <- liftIO $ decodeFileStrict (reader ++ ".request")
          case mrequest of
            Just (Object o) -> assertEq ("thorough, when posted " ++ show params) (KM.lookup "thorough" o) expected
            _ -> failing "the request is not a JSON object"

      yit "says that a reading was a quick one, when the reader does" $ do
        let payee = "payee" .= ("Corner Market" :: T.Text)
        quick <- checked [payee, "quick" .= True]
        assertEq "a quick reading" quick $ object [payee, "quick" .= True]
        for_ [Bool False, String "yes", String "true", Number 1, Null] $ \v -> do
          other <- checked [payee, "quick" .= v]
          assertEq ("quick: " ++ show v) other $ object [payee]

      yit "sends the reader a larger photo whole" $ do
        let large = dir </> "large.png"
            bytes = png <> BS.pack (take 120000 $ cycle [0 .. 255])
        liftIO $ BS.writeFile large bytes
        readerAnswers 0 "{}"
        postPhoto large "image/png"
        statusIs 200
        mrequest <- liftIO $ decodeFileStrict (reader ++ ".request")
        case mrequest of
          Just (Object o) | Just (String image) <- KM.lookup "image" o ->
            assertEq "the photo's bytes" (B64.decode (TE.encodeUtf8 image) == Right bytes) True
          _ -> failing "the request has no image"

      yit "hands the reader a PDF as it is" $ do
        let pdf = dir </> "receipt.pdf"
            bytes = "%PDF-1.4\n% an invented receipt\n\0\255\n%%EOF\n"
        liftIO $ BS.writeFile pdf bytes
        readerAnswers 0 "{}"
        postPhoto pdf "application/pdf"
        statusIs 200
        mrequest <- liftIO $ decodeFileStrict (reader ++ ".request")
        case mrequest of
          Just (Object o) -> do
            assertEq "its type" (KM.lookup "media_type" o) (Just (String "application/pdf"))
            assertEq "its bytes" (KM.lookup "image" o) (Just (String (TE.decodeUtf8 (B64.encode bytes))))
          _ -> failing "the request is not a JSON object"

      yit "knows a file by its first bytes when its declared type is no help" $ do
        let unnamed = dir </> "unnamed"
        readerAnswers 0 "{}"
        for_ [ ("application/octet-stream", "%PDF-1.4\n", "application/pdf")
             , ("", "\xFF\xD8\xFF\xE0 and so on", "image/jpeg")
             , ("text/plain", png, "image/png")
             , ("application/octet-stream", "RIFF\x10\0\0\0WEBPVP8 ", "image/webp")
             , ("image/png", "%PDF-1.4\n", "image/png")   -- (a type that is taken is believed)
             ] $ \(declared, bytes, mediatype) -> do
          liftIO $ BS.writeFile unnamed bytes
          postPhoto unnamed declared
          statusIs 200
          mrequest <- liftIO $ decodeFileStrict (reader ++ ".request")
          case mrequest of
            Just (Object o) -> assertEq ("the type of " ++ show bytes) (KM.lookup "media_type" o) (Just (String mediatype))
            _ -> failing "the request is not a JSON object"

      yit "says so when the reader fails" $ do
        readerAnswers 1 "{}"
        postPhoto photo "image/png"
        errorIs 502 "unreadable"
        for_ ["not json", "", "[]"] $ \response -> do
          readerAnswers 0 response
          postPhoto photo "image/png"
          errorIs 502 "unreadable"
        -- an answer over 64 kB, though it is valid
        _ <- checked ["note" .= T.replicate 60000 "x"]
        readerAnswers 0 $ "{\"note\":\"" <> T.replicate 70000 "x" <> "\"}"
        postPhoto photo "image/png"
        errorIs 502 "unreadable"
        endless <- liftIO $ runReceiptReader "yes" 10 "{}"
        assertEq "an endless answer" endless (Left "its answer is over 64 kB")
        busy <- getTestYesod >>= liftIO . readIORef . appReceiptBusy
        assertEq "the readings in flight afterwards" busy 0

      yit "stops a reader that hangs" $ do
        -- one that says nothing, and one that closes its output and stays;
        -- the shell's child outlives it, holding the pipe of an input larger
        -- than a pipe takes, in small chunks
        let input = BL.fromChunks $ replicate 500 $ BS.replicate 4096 120
        for_ ["sleep 5", "exec >&-; sleep 5"] $ \script -> do
          let hanging = dir </> "hanging"
          (result, seconds) <- liftIO $ do
            writeScript hanging [script]
            start <- getCurrentTime
            result <- runReceiptReader hanging 1 input
            end <- getCurrentTime
            return (result, diffUTCTime end start)
          assertEq "it failed" (isLeft result) True
          assertEq "in under 3 seconds" (seconds < 3) True

      yit "runs a command with arguments, whether or not it reads what it is sent" $ do
        let large = TLE.encodeUtf8 $ TL.replicate 1000000 "x"
        echoed <- liftIO $ runReceiptReader "cat -" 10 "{}"
        assertEq "the input comes back" echoed (Right "{}")
        counted <- liftIO $ runReceiptReader "wc -c" 10 large
        assertEq "a large input arrives whole" counted (Right "1000000\n")
        ignored <- liftIO $ runReceiptReader "echo {}" 10 large
        assertEq "an input left unread" ignored (Right "{}\n")
        missing <- liftIO $ runReceiptReader (dir </> "nonesuch") 10 "{}"
        assertEq "no such command" (isLeft missing) True

      yit "refuses a post without the token, without a photo, or with another kind of file" $ do
        get JournalR
        request $ do
          setMethod "POST"
          setUrl ReceiptR
          addFile "photo" photo "image/png"
        errorIs 403 "invalid token"
        let text = dir </> "receipt.txt"
        liftIO $ BS.writeFile text "%PD, RIFF and \xFF\xD8, but none of the kinds read"
        for_ ["text/plain", "application/octet-stream", ""] $ \declared -> do
          postPhoto text declared
          errorIs 415 "not a JPEG, PNG or WebP image, or a PDF"
        get JournalR
        request $ do
          setMethod "POST"
          setUrl ReceiptR
          addToken
        errorIs 400 "no photo"

      yit "refuses a third reading while two are in flight" $ do
        busy <- appReceiptBusy <$> getTestYesod
        liftIO $ writeIORef busy 2
        postPhoto photo "image/png"
        errorIs 503 "busy"
        inflight <- liftIO $ readIORef busy
        liftIO $ writeIORef busy 0
        assertEq "the refused one is not counted" inflight 2

    runTests "hledger-web receipt reader, payees" [("allow", "add"), ("receipt-reader", reader)] settledj $ do
      yit "tells the reader how settled a payee's category is" $ do
        _ <- checked []
        mrequest <- liftIO $ decodeFileStrict (reader ++ ".request")
        payees <- case mrequest of
          Just (Object o) | Just (Array ps) <- KM.lookup "payees" o -> return $ toList ps
          _ -> failing "the request has no payees"
        let payee name fields = assertEq (T.unpack name)
              [p | p@(Object o) <- payees, KM.lookup "name" o == Just (String name)]
              [object $ ["name" .= name, "account" .= ("assets:cash" :: T.Text)] ++ fields]
            settled category n uses =
              ["category" .= (category :: T.Text), "category_uses" .= (n :: Int), "uses" .= (uses :: Int)]
        payee "Always Food" $ settled "expenses:food" 3 3
        payee "Mostly Home" $ settled "expenses:home" 2 3
        payee "One Split" $ settled "expenses:food" 1 1
        -- its entries are counted, not their postings
        payee "Two Lines" $ settled "expenses:home" 2 3
        -- a transfer, between two payable accounts
        payee "Only Transfer" []

    let isOff = yit "offers no receipt button, and no receipt endpoint" $ do
          get JournalR
          statusIs 200
          bodyNotContains "id=\"receipt-button\""
          postPhoto photo "image/png"
          errorIs 404 "no receipt reader"
    runTests "hledger-web without a receipt reader" [("allow", "add")] receiptj isOff
    runTests "hledger-web with an empty --receipt-reader" [("allow", "add"), ("receipt-reader", "")] receiptj isOff
    runTests "hledger-web with a blank --receipt-reader" [("allow", "add"), ("receipt-reader", "  ")] receiptj isOff
    runTests "hledger-web showroom with a receipt reader" [("allow", "add"), ("receipt-reader", reader), ("showroom", "")] receiptj isOff

    runTests "hledger-web receipt reader, view only" [("allow", "view"), ("receipt-reader", reader)] receiptj $ do
      yit "refuses who may not add" $ do
        request $ do
          setMethod "POST"
          setUrl ReceiptR
          addFile "photo" photo "image/png"
        errorIs 403 "not allowed to add"

  -- Paging (#586): the journal and register pages show the newest pageSize
  -- transactions and link to the older pages, so that a page stays small
  -- however large the journal is; and a row of years links to each year the
  -- search matches. 2300 transactions, one a day from 2023-01-01, each
  -- moving 1 into assets:cash from income, or from expenses:food for every
  -- third one, so a page holds 1000 rows and the cash register's running
  -- balance after the n-th transaction is n.
  let pagingtxns = 2300 :: Int
      pagingentry i = unlines
        [ show (addDays (fromIntegral i - 1) (fromGregorian 2023 1 1)) ++ " txn " ++ show i
        , "    assets:cash    1"
        , if i `mod` 3 == 0 then "    expenses:food" else "    income"
        ]
  pagingj <- fmap (either error' id) . runExceptT . journalFinalise biopts "paging.journal" "" =<<
          readJournal'' (T.pack $ concatMap pagingentry [1..pagingtxns])  -- PARTIAL: readJournal'' should not fail
  runTests "hledger-web paging" [] pagingj $ do

    yit "shows the newest page of the journal, with a link to the older ones" $ do
      get JournalR
      statusIs 200
      bodyContains "Showing 1 to 1,000 of 2,300 transactions"
      bodyContains ">txn 2300<"
      bodyContains ">txn 1301<"
      bodyNotContains ">txn 1300<"
      bodyContains "/journal?page=2\" title=\"Show the older transactions\">Older"
      bodyNotContains "Show the newer transactions"
      -- the newer link's place is held, so the numbers do not shift on page 2
      bodyContains "<span class=\"newer placeholder\" aria-hidden=\"true\">‹ Newer</span>"
      -- the pages by number, the current one marked and not a link
      bodyContains "<span class=\"current\" aria-current=\"page\">1</span>"
      bodyContains "/journal?page=2\" title=\"Show page 2\" aria-label=\"Page 2\">2</a>"
      bodyContains "/journal?page=3\" title=\"Show page 3\" aria-label=\"Page 3\">3</a>"
      bodyNotContains "Show page 1\""

    yit "shows the requested page, linking both ways" $ do
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "page" "2"
      statusIs 200
      bodyContains "Showing 1,001 to 2,000 of 2,300 transactions"
      bodyContains ">txn 1300<"
      bodyContains ">txn 301<"
      bodyNotContains ">txn 1301<"
      bodyNotContains ">txn 300<"
      bodyContains "/journal\" title=\"Show the newer transactions\">‹ Newer"
      bodyContains "/journal?page=3\" title=\"Show the older transactions\">Older"
      bodyContains "/journal\" title=\"Show page 1\" aria-label=\"Page 1\">1</a>"
      bodyContains "<span class=\"current\" aria-current=\"page\">2</span>"
      bodyContains "/journal?page=3\" title=\"Show page 3\" aria-label=\"Page 3\">3</a>"

    yit "brings a page number past the end back to the last page" $ do
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "page" "99"
      statusIs 200
      bodyContains "Showing 2,001 to 2,300 of 2,300 transactions"
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "page" "18446744073709551617"  -- past an Int, too
      statusIs 200
      bodyContains "Showing 2,001 to 2,300 of 2,300 transactions"
      bodyContains ">txn 1<"
      bodyContains "/journal?page=2\" title=\"Show the newer transactions\">‹ Newer"
      bodyNotContains "Show the older transactions"
      bodyContains "<span class=\"older placeholder\" aria-hidden=\"true\">Older ›</span>"

    yit "treats a page number that is not a positive integer as the first page" $ do
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "page" "x"
      statusIs 200
      bodyContains "Showing 1 to 1,000 of 2,300 transactions"
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "page" "0"
      statusIs 200
      bodyContains "Showing 1 to 1,000 of 2,300 transactions"

    yit "pages only when there are more than pageSize transactions" $ do
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "q" "date:..2025-09-27"  -- txn 1000 is on 2025-09-26
      statusIs 200
      bodyNotContains "Showing "
      bodyContains ">txn 1000<"
      bodyContains ">txn 1<"
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "q" "date:..2025-09-28"
      statusIs 200
      bodyContains "Showing 1 to 1,000 of 1,001 transactions"
      bodyNotContains ">txn 1<"

    yit "opens the page holding a linked transaction" $ do
      -- A posting's account link names its transaction, so the register it
      -- opens can show the page holding it and the browser can scroll to it. The transactions' indices depend on
      -- how the journal was read, so take them from the pages.
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "page" "2"
      statusIs 200
      jid <- attrOfFirst "tr.title" "id"  -- transaction-F-N
      let jtxn = T.takeWhileEnd (/= '-') jid
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "txn" jtxn
      statusIs 200
      bodyContains "Showing 1,001 to 2,000 of 2,300 transactions"
      bodyContains ("id=\"" ++ T.unpack jid ++ "\"")
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:cash"
        addGetParam "page" "3"
      statusIs 200
      rid <- attrOfFirst "#main-content tbody tr[data-entry]" "id"  -- transaction-F-N, as in the journal
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:cash"
        addGetParam "txn" (T.takeWhileEnd (/= '-') rid)
      statusIs 200
      bodyContains "Showing 2,001 to 2,300 of 2,300 transactions"
      bodyContains ("<tr id=\"" ++ T.unpack rid ++ "\"")
      -- a transaction the search does not show gives the first page
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:income"
        addGetParam "txn" "0"
      statusIs 200
      bodyContains "Showing 1 to 1,000 of 1,534 transactions"
      -- The account links carry the transaction, on the journal and on the
      -- register. (A register row's date link opens that day's journal
      -- entries, which fit on one page.)
      get JournalR
      statusIs 200
      jid1 <- attrOfFirst "tr.title" "id"
      let jtxn1 = T.unpack $ T.takeWhileEnd (/= '-') jid1
      bodyContains ("/register?q=inacct%3Aassets%3Acash&amp;txn=" ++ jtxn1 ++ "#" ++ T.unpack jid1 ++ "\"")
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:cash"
        addGetParam "page" "2"
      statusIs 200
      rid2 <- attrOfFirst "#main-content tbody tr[data-entry]" "id"
      let rtxn2 = T.unpack $ T.takeWhileEnd (/= '-') rid2
      bodyContains ("&amp;txn=" ++ rtxn2 ++ "#" ++ T.unpack rid2 ++ "\"")

    yit "pages the register, with the running balance carried across pages" $ do
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:cash"
      statusIs 200
      bodyContains "Showing 1 to 1,000 of 2,300 transactions"
      bodyContains "amount\">2300</span>"
      bodyContains "amount\">1301</span>"
      bodyNotContains "amount\">1300</span>"
      bodyContains "/register?q=inacct%3Aassets%3Acash&amp;page=2\" title=\"Show the older transactions\""
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:cash"
        addGetParam "page" "2"
      statusIs 200
      bodyContains "Showing 1,001 to 2,000 of 2,300 transactions"
      bodyContains "amount\">1300</span>"
      bodyContains "amount\">301</span>"
      bodyNotContains "amount\">1301</span>"
      -- the chart's data, JSON in an attribute with the transaction texts,
      -- covers this page's rows only
      bodyContains "txn 1300\\n"
      bodyContains "txn 301\\n"
      bodyNotContains "txn 1301\\n"
      bodyNotContains "txn 300\\n"
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:cash date:2024"
      statusIs 200
      bodyNotContains "Showing "

  -- The balance sheet is as of today: entries dated later, such as the
  -- recurring ones written ahead, are left out unless a period asks for them.
  fj <- fmap (either error' id) . runExceptT . journalFinalise biopts "future.journal" "" =<<
          readJournal'' (T.pack $ unlines  -- PARTIAL: readJournal'' should not fail
            ["2025-01-01 opening"
            ,"    assets:bank:checking   1000"
            ,"    equity:opening"
            ,"2025-02-20 ! power written ahead"
            ,"    expenses:power           30"
            ,"    assets:bank:checking"
            ,"2025-03-01 ! rent written ahead"
            ,"    expenses:rent            50"
            ,"    assets:bank:checking"])
  runTestsByMonth "hledger-web balance sheet as of today" [("today", "2025-02-14")] fj $ do

    -- The journal and an account's page: figures as of today, the entries
    -- dated later marked, and the row that unfolds them.
    yit "shows an account's balance as of today, with the later entries folded away" $ do
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:bank:checking"
      statusIs 200
      htmlAnyContain ".account-balance" "1000"
      bodyContains "class=\"future\""
      bodyContains ">Show 1 entries dated after today</button>"
      get JournalR
      statusIs 200
      bodyContains "class=\"title future\""
      bodyContains ">Show 1 entries dated after today</button>"
      htmlAnyContain ".period-totals .spent" "0"

    yit "leaves out entries dated after today, unless a period asks for them" $ do
      get BalancesheetR
      statusIs 200
      htmlAnyContain "#main-content td.amount" "1000"
      htmlNoneContain "#main-content td.amount" "950"
      -- its links to registers carry no dates, so an account's page opens on the month
      bodyContains "href=\"register?q=inacct:assets:bank:checking&amp;accum=historical\""
      -- the sidebar's balances agree
      htmlAnyContain ".sidebar-offcanvas td.amount" "1000"
      htmlNoneContain ".sidebar-offcanvas td.amount" "950"
      request $ do
        setMethod "GET"
        setUrl BalancesheetR
        addGetParam "period" "2025"
      statusIs 200
      htmlAnyContain "#main-content td.amount" "920"  -- the two later entries counted

  -- The journal and registers open on today's month, with a band naming
  -- it between links to the months before and after, and on the journal,
  -- how much its entries spent and earned. Date terms in the search, or a
  -- period parameter, choose another period; a search shows all dates.
  runTestsByMonth "hledger-web month view" [("today","2025-02-14")] tj $ do

    yit "opens the journal on today's month, with links to the months before and after" $ do
      get JournalR
      statusIs 200
      htmlAnyContain ".period-name" "February 2025"
      bodyContains ">lunch<"
      bodyNotContains ">pay<"
      bodyContains ("<a class=\"period-prev\" href=\"" ++ base ++ "/journal?period=2025-01\"")
      bodyContains ("<a class=\"period-next\" href=\"" ++ base ++ "/journal?period=2025-03\"")

    yit "totals the month's expenses and income, by account type" $ do
      get JournalR
      statusIs 200
      bodyContains "<span class=\"amount spent\">11</span>"
      bodyContains "<span class=\"amount earned\">0</span>"
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "period" "2025-01"
      statusIs 200
      htmlAnyContain ".period-name" "January 2025"
      bodyContains ">pay<"
      bodyNotContains ">lunch<"
      bodyContains "<span class=\"amount spent\">0</span>"
      bodyContains "<span class=\"amount earned\">100</span>"

    yit "shows all dates with period=all, and for a search" $ do
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "period" "all"
      statusIs 200
      htmlAnyContain ".period-name" "All dates"
      htmlCount ".period-prev[href]" 0
      bodyContains ">pay<"
      bodyContains ">lunch<"
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "q" "desc:pay"
      statusIs 200
      htmlAnyContain ".period-name" "All dates"
      bodyContains ">pay<"

    yit "lets a date in the search replace the month, and steps from it without the date term" $ do
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "q" "date:2025-01-05 desc:pay"
      statusIs 200
      htmlAnyContain ".period-name" "2025-01-05 (Sun)"
      bodyContains ">pay<"
      bodyContains ("<a class=\"period-next\" href=\"" ++ base ++ "/journal?q=desc%3Apay&amp;period=2025-01-06\"")

    yit "lists the lengths of period to switch between, holding the period shown" $ do
      get JournalR
      statusIs 200
      -- the week, month (shown, so marked), quarter and year holding today, and all dates
      bodyContains ("<option value=\"" ++ base ++ "/journal?period=2025-02-10..2025-02-17\">Week</option>")
      bodyContains ("<option value=\"" ++ base ++ "/journal?period=2025-02\" selected>Month</option>")
      bodyContains ("<option value=\"" ++ base ++ "/journal?period=2025Q1\">Quarter</option>")
      bodyContains ("<option value=\"" ++ base ++ "/journal?period=2025\">Year</option>")
      bodyContains ("<option value=\"" ++ base ++ "/journal?period=all\">All</option>")
      -- a year not holding today: the month and week at its start
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "period" "2024"
      statusIs 200
      htmlAnyContain ".period-name" "2024"
      bodyContains ("<option value=\"" ++ base ++ "/journal?period=2024\" selected>Year</option>")
      bodyContains ("<option value=\"" ++ base ++ "/journal?period=2024-01\">Month</option>")
      bodyContains ("<option value=\"" ++ base ++ "/journal?period=2024-01-01..2024-01-08\">Week</option>")
      -- a week is named by its days, and steps a week at a time
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "period" "2025-02-10..2025-02-17"
      statusIs 200
      htmlAnyContain ".period-name" "10 Feb \8211 16 Feb 2025"
      bodyContains ("<a class=\"period-next\" href=\"" ++ base ++ "/journal?period=2025-02-17..2025-02-24\"")

    yit "opens an account's register on today's month too, keeping its account in the links" $ do
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:bank:checking"
      statusIs 200
      htmlAnyContain ".period-name" "February 2025"
      bodyNotContains ">pay<"
      bodyContains ("<a class=\"period-prev\" href=\"" ++ base ++ "/register?q=inacct%3Aassets%3Abank%3Achecking&amp;period=2025-01\"")
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:bank:checking"
        addGetParam "period" "2025-01"
      statusIs 200
      bodyContains ">pay<"

    yit "reports a period it cannot read, and shows all dates" $ do
      request $ do
        setMethod "GET"
        setUrl JournalR
        addGetParam "period" "nonsense"
      statusIs 200
      bodyContains "Could not parse the period"
      htmlAnyContain ".period-name" "All dates"

  -- On a phone, the journal shows each entry as a block summing it up:
  -- what it was for and how much, by its accounts' types (see
  -- Hledger.Web.Widget.Entry).
  cardj <- fmap (either error' id) . runExceptT . journalFinalise biopts "cards.journal" "" =<<
          readJournal'' (T.pack $ unlines  -- PARTIAL: readJournal'' should not fail
            ["2025-03-01 Corner Deli | groceries and soap"
            ,"    expenses:food:groceries   30"
            ,"    expenses:home:supplies     5"
            ,"    assets:bank:checking"
            ,"2025-03-02 Corner Deli | returned the soap"
            ,"    expenses:home:supplies    -5"
            ,"    assets:bank:checking"
            ,"2025-03-03 saving"
            ,"    assets:bank:savings      100"
            ,"    assets:bank:checking"
            ,"2025-03-04 Employer | pay"
            ,"    assets:bank:checking    1000"
            ,"    income:salary"])
  runTests "hledger-web journal entry blocks" [] cardj $ do

    yit "sums up a payment by its largest expense, with how many more, and the account it came from" $ do
      get JournalR
      statusIs 200
      htmlAnyContain ".entry-what" "expenses:food:groceries"
      htmlAnyContain ".entry-what .more" "+1"
      htmlAnyContain ".entry-amount.spending" "-35"
      htmlAnyContain ".entry-date" "2025-03-01 (Sat)"
      htmlAnyContain ".entry-memo" "Corner Deli · groceries and soap"

    yit "counts a refund, and income, as earning, naming the account it went to" $ do
      get JournalR
      statusIs 200
      htmlAnyContain ".entry-amount.earning" "5"
      htmlAnyContain ".entry-what" "expenses:home:supplies"
      htmlAnyContain ".entry-amount.earning" "1000"
      htmlAnyContain ".entry-what" "income:salary"
      htmlAnyContain ".entry-memo" "Employer · pay"

    yit "calls money moved between other accounts a transfer, from one to the other" $ do
      get JournalR
      statusIs 200
      htmlAnyContain ".entry-what" "Transfer"
      htmlAnyContain ".entry-amount.moving" "100"
      htmlAnyContain ".entry-accounts" "assets:bank:savings"
      htmlAnyContain ".entry-memo" "saving"

    yit "names each row's main account and kind, for a stylesheet's icons" $ do
      get JournalR
      statusIs 200
      bodyContains "data-account=\"expenses:food:groceries\" data-kind=\"spending\""
      bodyContains "data-account=\"income:salary\" data-kind=\"earning\""
      bodyContains "data-account=\"assets:bank:savings\" data-kind=\"moving\""
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:bank:savings"
      statusIs 200
      bodyContains "data-account=\"assets:bank:checking\" data-kind=\"moving\""

  -- An account's page: its balance at the end of the period, the balance
  -- before it, what was paid in and out, and on a phone, the rows under a
  -- heading per day, each with the balance after it.
  runTestsByMonth "hledger-web account page" [("today","2025-02-14")] bj $ do

    yit "shows the account's balance, and the period's previous balance, paid in and spent" $ do
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:bank:checking"
      statusIs 200
      htmlAnyContain ".account-balance" "90"
      bodyContains "<dt>Previous balance</dt>\n<dd class=\"amount\">100</dd>"
      bodyContains "<dt>Paid in</dt>\n<dd class=\"amount earning\">0</dd>"
      bodyContains "<dt>Spent</dt>\n<dd class=\"amount spending\">-10</dd>"
      htmlCount ".account-summary dt" 3  -- no net line

    yit "groups the rows under a heading per day, with its total, and gives each row its balance" $ do
      request $ do
        setMethod "GET"
        setUrl RegisterR
        addGetParam "q" "inacct:assets:bank:checking"
      statusIs 200
      htmlAnyContain "tr.day-heading .day-date" "2025-02-05 (Wed)"
      htmlAnyContain "tr.day-heading .day-total" "-10"
      htmlAnyContain ".entry-card .entry-what" "expenses:food"
      htmlAnyContain ".entry-card .entry-amount.spending" "-10"
      htmlAnyContain ".entry-card .entry-memo" "lunch"
      htmlAnyContain ".entry-card .entry-balance" "90"

    yit "shows no account balance or summary on the register of all accounts" $ do
      get RegisterR
      statusIs 200
      htmlCount ".account-balance" 0
      htmlCount ".account-summary" 0
