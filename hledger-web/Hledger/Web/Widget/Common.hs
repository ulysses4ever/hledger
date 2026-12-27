{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NamedFieldPuns    #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes       #-}
{-# LANGUAGE TemplateHaskell   #-}

module Hledger.Web.Widget.Common
  ( accountQuery
  , archivedAccounts
  , archivedNote
  , hiddenArchived
  , accountOnlyQuery
  , touchingAccountQuery
  , balanceReportAsHtml
  , linksRow
  , reportChoices
  , reportLinks
  , intervalLinks
  , accumulationLinks
  , helplink
  , accountNameAsHtml
  , wholeAccountNameAsHtml
  , accountNameHtml
  , mixedAmountAsHtml
  , fromFormSuccess
  , writeJournalTextIfValidAndChanged
  , journalFile404
  , transactionFragment
  , removeDates
  , removeInacct
  , replaceInacct
  , journalDayQuery
  ) where

import Control.Monad (unless)
import Control.Monad.Except (ExceptT, mapExceptT)
import Data.Foldable (find, for_)
import Data.List (elemIndex, intersperse)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day)
import System.FilePath (takeFileName)
import Text.Blaze ((!), textValue)
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A
import Text.Hamlet (hamletFile)
import Text.Printf (printf)
import Yesod

import Hledger.Utils.I18n (Translations, tr, trc, trf)
import Hledger
import Hledger.Cli.Anchor qualified as Anchor
import Hledger.Cli.Utils (writeFileWithBackupIfChanged)
import Hledger.Web.Settings (manualurl)
import Hledger.Query qualified as Query


journalFile404 :: FilePath -> Journal -> HandlerFor m (FilePath, Text)
journalFile404 f j =
  case find ((== f) . fst) (jfiles j) of
    Just (_, txt) -> pure (takeFileName f, txt)
    Nothing -> notFound

fromFormSuccess :: Applicative m => m a -> FormResult a -> m a
fromFormSuccess h FormMissing = h
fromFormSuccess h (FormFailure _) = h
fromFormSuccess _ (FormSuccess a) = pure a

-- | A helper for postEditR/postUploadR: check that the given text
-- parses as a Journal, and if so, write it to the given file, if the
-- text has changed. Or, return any error message encountered.
--
-- As a convenience for data received from web forms, which does not
-- have normalised line endings, line endings will be normalised (to \n)
-- before parsing.
--
-- The file will be written (if changed) with the current system's native
-- line endings (see writeFileWithBackupIfChanged).
--
writeJournalTextIfValidAndChanged :: MonadHandler m => FilePath -> Text -> ExceptT String m ()
writeJournalTextIfValidAndChanged f t = mapExceptT liftIO $ do
  -- Ensure unix line endings, since both readJournal (cf
  -- formatdirectivep, #1194) writeFileWithBackupIfChanged require them.
  -- XXX klunky. Any equivalent of "hSetNewlineMode h universalNewlineMode" for form posts ?
  let t' = T.replace "\r" "" t
  j <- readJournal definputopts (Just f) =<< liftIO (textToHandle t')
  _ <- liftIO $ j `seq` writeFileWithBackupIfChanged f t'  -- Only write backup if the journal didn't error
  return ()

-- | Link to a topic in the manual.
helplink :: Text -> Text -> HtmlUrl r
helplink topic label _ = H.a ! A.href u ! A.target "hledgerhelp" $ toHtml label
  where u = textValue $ manualurl <> if T.null topic then "" else T.cons '#' topic

-- | The accounts the books have archived: declared with an archived: tag,
-- or under one that is, and the groups holding no other. They are left out
-- where accounts are listed: always among those to post to, and in the
-- balances while they are zero, so that what a page lists still adds up to
-- its total. Their entries stay in the journal, the registers and searches.
archivedAccounts :: Journal -> S.Set AccountName
archivedAccounts j = S.fromList [a | a <- names, a `S.notMember` current]
  where
    names = journalAccountNamesDeclaredOrImplied j
    groups = S.fromList $ concatMap parentAccountNames names
    used = S.fromList $ journalAccountNamesUsed j
    archived a = any ((== "archived") . fst) $ journalInheritedAccountTags j a
    -- the accounts still in use, and the groups they are in
    current = S.fromList $ concatMap (\a -> a : parentAccountNames a)
      [a | a <- names, a `S.member` used || a `S.notMember` groups, not (archived a)]

-- | Whether a report leaves out this account's row: it is archived, and
-- all the row's amounts are zero.
hiddenArchived :: S.Set AccountName -> AccountName -> [MixedAmount] -> Bool
hiddenArchived archived a amts = a `S.member` archived && all mixedAmountLooksZero amts

-- | Under a report that leaves out archived accounts, how many, with a
-- link to show them.
archivedNote :: Translations -> Int -> (r, [(Text, Text)]) -> HtmlUrl r
archivedNote trs n target render
  | n == 0 = mempty
  | otherwise = H.p ! A.class_ "archived-note" $ do
      toHtml $ trf trs "Archived accounts not shown: {n}." [("n", T.pack (show n))]
      " "
      H.a ! A.href (textValue $ uncurry render target) $ toHtml $ tr trs "Show them"

-- | Render a "BalanceReport" as the sidebar: the accounts as a tree, each
-- linking to its register, with the account shown marked. (The pages'
-- links are the top menu, in the layout.)
balanceReportAsHtml ::
  r -> Bool -> Translations -> Journal -> Text -> [QueryOpt] -> BalanceReport -> HtmlUrl r
balanceReportAsHtml registerR hideEmpty trs j qparam qopts (allitems, total) =
  $(hamletFile "templates/balance-report.hamlet")
  where
    l = ledgerFromJournal Any j
    -- Without the archived accounts, but the one being shown, if it is one.
    archived = archivedAccounts j
    items = [i | i@(a, _, _, amt) <- allitems, not (hiddenArchived archived a [amt]) || inView a]
    inView a = matchesAcctSelector a || any ((a <> ":") `T.isPrefixOf`) selected
    selected = [a | (a, _, _, _) <- allitems, matchesAcctSelector a]
    hasShownSubAccounts acct = any (\(a, _, _, _) -> (acct <> ":") `T.isPrefixOf` a) items
    hasSubAccounts acct = maybe True (not . null . asubs) $ ledgerAccount l acct
    isInterestingAccount acct = maybe False isInteresting $ ledgerAccount l acct
      where isInteresting a = not (all (mixedAmountLooksZero . bdexcludingsubs) . pdperiods $ adata a) || any isInteresting (asubs a)
    matchesAcctSelector acct = Just True == ((`matchesAccount` acct) <$> inAccountQuery qopts)
    -- The register of everything, for the sidebar's search minus any
    -- account term; the search form's clear button is the way out of a search.
    totallink = (registerR, [("q", t) | let t = T.unwords $ removeInacct qparam, not (T.null t)])

-- | A row of links above a report: a label, then each link's label,
-- title, target, and whether it is the one being shown.
-- Each label and title is a whole phrase, not a word slotted into a
-- sentence: an adjective that fits one language's sentence does not fit
-- another's, so a translation cannot be assembled from parts.
-- The same choices come as a drop-down list too, which a phone shows
-- instead of the row (see 'reportChoices').
-- | A row of links above a report, labelled; the first argument says
-- whether it is the Report row, the pages' links, which the top menu
-- has on wider screens, so there the row is not shown (hledger.css).
linksRow :: Bool -> Text -> [(Text, Text, (r, [(Text, Text)]), Bool)] -> HtmlUrl r
linksRow isReportRow rowlabel items = $(hamletFile "templates/balance-links.hamlet")
  where
    -- The list's label goes above it, where a field's label has no colon.
    choicename = T.dropWhileEnd (`elem` (":\65306 " :: String)) rowlabel
    nonecurrent = not $ or [current | (_, _, _, current) <- items]

-- | A report page's rows of links ('reportLinks', 'intervalLinks',
-- 'accumulationLinks'), together. On a phone, with javascript, the rows
-- give way to their drop-down lists, side by side, which take a line or
-- two where the rows took most of the screen (see hledger.css and
-- hledger.js); elsewhere the rows show, and the lists do not.
reportChoices :: [HtmlUrl r] -> HtmlUrl r
reportChoices rows render =
  H.div ! A.class_ "report-choices" $ mapM_ ($ render) rows

-- | Links to the report pages, given as route, label, and title,
-- keeping the given parameters; the page being shown is marked.
reportLinks :: Eq r => Translations -> r -> [(Text, Text)] -> [(r, Text, Text)] -> HtmlUrl r
reportLinks trs here kept menu =
  -- TRANSLATORS: the label before a page's report links.
  linksRow True (tr trs "Report:") [ (tr trs label, tr trs title, (route, kept), route == here) | (route, label, title) <- menu ]

-- | Links to the same report page for each reporting interval, keeping
-- the search, the period's date span, and the given parameters; the
-- interval being shown is marked. They are labelled in everyday words,
-- "Period: Whole, Yearly, ..., Daily", which say more to someone who does
-- not know hledger's than "Interval: None".
intervalLinks :: Translations -> r -> [(Text, Text)] -> Text -> DateSpan -> Interval -> HtmlUrl r
intervalLinks trs route kept qparam spn current =
  -- TRANSLATORS: the label before a report's interval links, which choose a column per year, month etc.
  linksRow False (tr trs "Period:")
    [ (label, title, link mword, ivl == current) | (label, title, mword, ivl) <- intervals ]
  where
    -- TRANSLATORS: the interval links above a report: each link's text, and its tooltip. "Whole" is one column for the whole period.
    intervals :: [(Text, Text, Maybe Text, Interval)]
    intervals =
      [ (trc trs "period" "Whole", tr trs "Show one column for the whole period", Nothing,          NoInterval)
      , (tr trs "Yearly",    tr trs "Show a column per year",               Just "yearly",    Years 1)
      , (tr trs "Quarterly", tr trs "Show a column per quarter",            Just "quarterly", Quarters 1)
      , (tr trs "Monthly",   tr trs "Show a column per month",              Just "monthly",   Months 1)
      , (tr trs "Weekly",    tr trs "Show a column per week",               Just "weekly",    Weeks 1)
      , (tr trs "Daily",     tr trs "Show a column per day",                Just "daily",     Days 1)
      ]
    -- Each link keeps the period's date span, so that changing the
    -- interval does not silently widen the report to the whole journal.
    -- "monthly 2025-01-01..2025-12-31" is a period expression like any other.
    spantext = if spn == nulldatespan then "" else showDateSpanForQuery spn
    periodparam mword = case (mword, spantext) of
      (Nothing,   "") -> []
      (Nothing,   sp) -> [("period", sp)]
      (Just w,    "") -> [("period", w)]
      (Just w,    sp) -> [("period", w <> " " <> sp)]
    link mword =
      (route, periodparam mword ++ [("q", qparam) | not (T.null qparam)] ++ kept)

-- | Links to the same report page showing balance changes or ending
-- balances, keeping the given parameters; the one being shown is marked.
accumulationLinks :: Translations -> r -> [(Text, Text)] -> BalanceAccumulation -> HtmlUrl r
accumulationLinks trs route kept current =
  -- TRANSLATORS: the label before a report's accumulation mode links, and the links' text and tooltips.
  linksRow False (tr trs "Show:")
    [ (tr trs "Balance changes", tr trs "Show how much each balance changed in each period",
        (route, kept), current /= Historical)
    , (tr trs "Ending balances", tr trs "Show each balance at the end of each period, including everything before it",
        (route, kept ++ [("accum", "historical")]), current == Historical)
    ]

accountQuery :: AccountName -> Text
accountQuery = ("inacct:" <>) .  quoteIfSpaced

accountOnlyQuery :: AccountName -> Text
accountOnlyQuery = ("inacctonly:" <>) . quoteIfSpaced

-- | A search term for the entries that touch an account or one under it.
-- Unlike acct:, it keeps all of an entry's postings, so that in another
-- account's register the amounts are still that account's own. The
-- pattern is quoted within the term, and a quote mark in the name, which
-- would end it, is matched as any character.
touchingAccountQuery :: AccountName -> Text
touchingAccountQuery a = "any:\"acct:'" <> T.map unquote (reString (accountNameToAccountRegex a)) <> "'\""
  where unquote c = if c `elem` ['\'', '"'] then '.' else c

-- | An account name as html, for the journal's and the register's rows:
-- its top level, its other parents and its leaf, each in a span of its own
-- (classes "top", "parents" and "leaf"), and each separator in one too
-- ("sep"). From these the stylesheet leaves out the top level of a name
-- that has other parts, sets the parents back from the leaf, and draws the
-- separators as it likes. The text is still the whole name, colons
-- included, so that copying it, or a screen reader, still gets the name.
accountNameAsHtml :: AccountName -> HtmlUrl a
accountNameAsHtml a _ = accountNameHtml True a

-- | An account name as html with every part of it shown, for where nothing
-- around it names its top level, such as the sidebar: like
-- 'accountNameAsHtml', but with no "top" span, the top level being one of
-- the parents.
wholeAccountNameAsHtml :: AccountName -> HtmlUrl a
wholeAccountNameAsHtml a _ = accountNameHtml False a

-- | An account name as html, in the spans described at 'accountNameAsHtml':
-- with its top level in a span of its own if the flag is set, otherwise
-- with every part but the leaf among the parents.
accountNameHtml :: Bool -> AccountName -> Html
accountNameHtml topApart a =
  H.span ! A.class_ "account-name" $
    case accountNameComponents a of
      top : rest@(_ : _) | topApart -> do
        H.span ! A.class_ "top" $ toHtml top >> sep
        parentsAndLeaf rest
      parts@(_ : _ : _) -> parentsAndLeaf parts
      _ -> H.span ! A.class_ "leaf" $ toHtml a
  where
    sep = H.span ! A.class_ "sep" $ H.span ":"
    parentsAndLeaf parts = do
      let (leaf : rparents) = reverse parts
      unless (null rparents) $ do
        H.span ! A.class_ "parents" $ sequence_ $ intersperse sep $ map toHtml $ reverse rparents
        sep
      H.span ! A.class_ "leaf" $ toHtml leaf

mixedAmountAsHtml :: MixedAmount -> HtmlUrl a
mixedAmountAsHtml b _ =
  for_ (lines (showMixedAmountWith noCostFmt{displayZeroCommodity=True} b)) $ \t -> do
    H.span ! A.class_ c $ toHtml t
    H.br
  where
    c = case isNegativeMixedAmount b of
      Just True -> "negative amount"
      _ -> "positive amount"

-- Make a slug to uniquely identify this transaction
-- in hyperlinks (as far as possible).
transactionFragment :: Journal -> Transaction -> String
transactionFragment j Transaction{tindex, tsourcepos} = 
  printf "transaction-%d-%d" tfileindex tindex
  where
    -- the numeric index of this txn's file within all the journal files,
    -- or 0 if this txn has no known file (eg a forecasted txn)
    tfileindex = maybe 0 (+1) $ elemIndex (sourceName $ fst tsourcepos) (journalFilePaths j)

-- | The search's terms without its date terms, each quoted if it needs to be.
removeDates :: Text -> [Text]
removeDates = map quoteIfSpaced . Anchor.removeDates . searchTerms

-- | The search's terms without those naming an account, each quoted if it needs to be.
removeInacct :: Text -> [Text]
removeInacct = map quoteIfSpaced . Anchor.removeInacct . searchTerms

-- | The search's terms; none for an empty search.
searchTerms :: Text -> [Text]
searchTerms = filter (not . T.null) . Query.words'' queryprefixes

-- | The search for the journal page narrowed to a day: the day's date
-- term in place of any date terms, and without any account term, which
-- the journal page does not use.
journalDayQuery :: Text -> Day -> Text
journalDayQuery qparam d =
  T.unwords $ ("date:" <> showDate d) : removeDates (T.unwords $ removeInacct qparam)

replaceInacct :: Text -> Text -> Text
replaceInacct q acct = T.unwords $ acct : removeInacct q
