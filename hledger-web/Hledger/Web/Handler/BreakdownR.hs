-- | The breakdown page: where the money went in a period, as a ring chart
-- and a list, drilled into step by step, as phone money apps show it. The
-- first page splits the period into income, expenses and transfers; each
-- opens on its categories, a category on its subcategories, and an
-- account with nothing under it on its register for the period. The
-- period is chosen as on the journal and the registers (the band). Beside
-- the ring, a chart follows what is shown over the periods before, one
-- line at a time: the whole, or a part of the ring picked from a list
-- (hledger.js draws it). All of it can be narrowed to the entries that
-- touch one account, or a group of them (the salary paid into the joint
-- account, what the credit cards paid for), picked in the band.

{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Hledger.Web.Handler.BreakdownR
  ( getBreakdownR
  ) where

import Data.Aeson.Text (encodeToLazyText)
import Data.Function (on)
import Data.List (sortOn)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as M
import Data.Ord (Down(..))
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Time (formatTime)
import Text.Hamlet (hamletFile)
import Text.Printf (printf)

import Hledger
import Hledger.Utils.I18n (tr, trTimeLocale)
import Hledger.Web.Import
import Hledger.Web.WebOptions (WebOpts(..))
import Hledger.Web.Widget.Common (accountNameAsHtml, accountOnlyQuery, accountQuery, touchingAccountQuery)
import Hledger.Web.Widget.Period (pagePeriod, periodBand, periodParam)

-- | One part of the breakdown: what it is called, how much, and where it leads.
data Slice = Slice
  { sLabel  :: HtmlUrl AppRoute
  , sAmount :: MixedAmount
  , sQty    :: Quantity
  , sLink   :: (AppRoute, [(Text, Text)])
  , sColour :: Maybe Int   -- ^ a colour of its own (the kinds); else by rank
  , sAcct   :: Maybe AccountName   -- ^ the account it stands for (not for a kind)
  }

-- | The kinds of money movement the first page splits a period into.
data Kind = Expenses | Income | Transfer deriving (Eq)

kindKey :: Kind -> Text
kindKey Expenses = "expenses"
kindKey Income = "income"
kindKey Transfer = "transfer"

getBreakdownR :: Handler Html
getBreakdownR = do
  checkServerSideUiEnabled
  VD{j, q, qparam, opts, today, trs} <- getViewData
  require ViewPermission
  mkindparam <- lookupGetParam "kind"
  macct <- mfilter (not . T.null) <$> lookupGetParam "acct"
  mthrough <- mfilter (not . T.null) <$> lookupGetParam "account"
  mperiod <- lookupGetParam "period"
  urlRender <- getUrlRenderParams
  shown <- case pagePeriod today (alltime_ opts) qparam q mperiod of
    Right p -> return p
    Left err -> PeriodAll <$ setMessage (toHtml $ "Could not parse the period: " <> T.pack err)
  let
    mkind = case mkindparam of
      Just "expenses" -> Just Expenses
      Just "income" -> Just Income
      Just "transfer" -> Just Transfer
      _ -> Nothing
    kindLabel Expenses = tr trs "Expense"
    kindLabel Income = tr trs "Income"
    kindLabel Transfer = tr trs "Transfer"
    spn = periodAsDateSpan shown
    atype = journalAccountType j
    isType ty a = maybe False (`isAccountSubtypeOf` ty) (atype a)
    isExpense = isType Expense
    isRevenue = isType Revenue
    -- The period's entries, as of today, matching the search (its dates
    -- chose the period), and those of them touching the account picked.
    dateless = filterQuery (not . queryIsDateOrDate2) q
    allTxnsIn sp = [ t | t <- jtxns j, spanContainsDate sp (tdate t), tdate t <= today, matchesTransaction dateless t ]
    txnsIn = filter (\t -> maybe True (`touches` t) mthrough) . allTxnsIn
    touches a t = any (\p -> onlyReal p && isWithin a (paccount p)) (tpostings t)
    isWithin a b = a == b || (a <> ":") `T.isPrefixOf` b
    txns = txnsIn spn
    styles = journalCommodityStylesWith HardRounding j
    onlyReal = isReal
    -- a posting's amount as one number, for the shares: its cost, in one
    -- commodity when it is one, else the quantities added up
    qty ma = case unifyMixedAmount (mixedAmountCost ma) of
      Just a -> aquantity a
      Nothing -> sum (map aquantity (amounts ma))
    qParams = [("q", qparam) | not (T.null qparam)]
    kept = [("kind", kindKey k) | Just k <- [mkind]] ++ [("acct", a) | Just a <- [macct]]
    -- links on this page keep the period and the account picked, so that
    -- the view stays put, and the registers list what the figure is made of
    throughParam mthr = [("account", a) | Just a <- [mthr]]
    linkIn p ps = (BreakdownR, ps ++ [("period", periodParam p)] ++ throughParam mthrough ++ qParams)
    link = linkIn shown
    registerWith term = (RegisterR, [("q", T.unwords (term : [touchingAccountQuery a | Just a <- [mthrough]])), ("period", periodParam shown)])
    registerLink = registerWith . accountQuery
    -- (the entries on an account itself, not those under it)
    registerOnlyLink = registerWith . accountOnlyQuery
    textLabel t = const (toHtml t)
    oneLine = wbToText . showMixedAmountB oneLineNoCostFmt{displayZeroCommodity = True}
    -- The expense and revenue postings, and the transfers: the entries that
    -- touch neither, counted by what arrives in each account.
    expensePsOf ts = [p | t <- ts, p <- tpostings t, onlyReal p, isExpense (paccount p)]
    revenuePsOf ts = [p | t <- ts, p <- tpostings t, onlyReal p, isRevenue (paccount p)]
    transferPsOf ts = [ p | t <- ts, not (any (\p -> isExpense (paccount p) || isRevenue (paccount p)) (tpostings t))
                          , p <- tpostings t, onlyReal p, qty (pamount p) > 0 ]
    expensePs = expensePsOf txns
    revenuePs = revenuePsOf txns
    transferPs = transferPsOf txns
    total ps = styleAmounts styles $ maSum (map pamount ps)
    kindSlice k ps negated =
      let amt = (if negated then maNegate else id) (total ps)
      in Slice (textLabel (kindLabel k)) amt (qty amt) (link [("kind", kindKey k)]) (Just (kindColour k)) Nothing
    -- the kinds' colours, always the same: income blue, transfers yellow, expenses red
    kindColour Income = 1
    kindColour Transfer = 2
    kindColour Expenses = 0
    -- The accounts under an account (or a kind's top levels), each with the
    -- postings on it and below it, grouped by the next part of the name.
    grouped :: Int -> [Posting] -> [(AccountName, [Posting])]
    grouped n ps = M.toList $ M.fromListWith (flip (++))
      [ (T.intercalate ":" (take (n + 1) (accountNameComponents (paccount p))), [p]) | p <- ps ]
    -- A group leads deeper while something is posted below its account;
    -- else to its register for the period. The entries on the account
    -- drilled into itself, beside its subcategories (reimbursements, beside
    -- reimbursements › insurance), lead to its own entries alone.
    groupSlice negated (a, ps) =
      let amt = (if negated then maNegate else id) (total ps)
          deeper = any ((> length (accountNameComponents a)) . length . accountNameComponents . paccount) ps
          target
            | deeper = link ([("kind", kindKey k) | Just k <- [mkind]] ++ [("acct", a)])
            | Just a == macct = registerOnlyLink a
            | otherwise = registerLink a
      in Slice (accountNameAsHtml a) amt (qty amt) target Nothing (Just a)
    under a ps = [p | p <- ps, isWithin a (paccount p)]
    slices0 = case (mkind, macct) of
      (Nothing, _) ->
        [ kindSlice Income revenuePs True
        , kindSlice Transfer transferPs False
        , kindSlice Expenses expensePs False ]
      (Just Transfer, _) -> [ groupSlice False (a, ps) | (a, ps) <- grouped 99 transferPs ]
      (Just k, Nothing) ->
        let ps = if k == Income then revenuePs else expensePs
        in map (groupSlice (k == Income)) (grouped 1 ps)
      (Just k, Just a) ->
        let ps = under a (if k == Income then revenuePs else expensePs)
        in map (groupSlice (k == Income)) (grouped (length (accountNameComponents a)) ps)
    slices = sortOn (Down . sQty) [s | s <- slices0, sQty s /= 0]
    grand = sum (map sQty slices)
    shareOf s = if grand == 0 then 0 else 100 * sQty s / grand :: Quantity
    -- The ring: each slice a circle's stroke, dashed to its share, turned
    -- to start where the one before ended, from the top, clockwise. The
    -- circumference is 100, so a share is a dash length. Labels sit on the
    -- ring at the slice's middle, for the slices with room for one.
    starts = scanl (+) 0 (map shareOf slices)
    -- (each slice: its colour, the slice, its share as text, the dash and
    -- the offset of its circle, its label's place, and whether it has room
    -- for a label)
    ring = [ (fromMaybe (i `mod` 8) (sColour s), s, pctText pct, dash pct, offset start, lx, ly, pct >= 7)
           | (i, s, start) <- zip3 [0 :: Int ..] slices starts, let pct = shareOf s, let (lx, ly) = labelAt start pct ]
    dash pct = T.pack (printf "%.3f %.3f" (realToFrac pct :: Double) (100 - realToFrac pct :: Double))
    offset start = T.pack (printf "%.3f" (25 - realToFrac start :: Double))
    labelAt start pct = (T.pack (printf "%.2f" x), T.pack (printf "%.2f" y))
      where
        angle = (realToFrac (start + pct / 2) :: Double) * 2 * pi / 100
        x = 21 + 15.9 * sin angle
        y = 21 - 15.9 * cos angle
    pctText pct = T.pack (printf "%.1f" (realToFrac pct :: Double))
    -- What the page is about, and the way back up: Breakdown › Expense › food
    path = [(tr trs "Reports", link [])]
        ++ [(kindLabel k, link [("kind", kindKey k)]) | Just k <- [mkind]]
        ++ [ (part, link ([("kind", kindKey k) | Just k <- [mkind]] ++ [("acct", T.intercalate ":" (take n parts))]))
           | Just a <- [macct], let parts = accountNameComponents a, (n, part) <- zip [2 ..] (drop 1 parts) ]
    -- (each step: whether it is the first, whether the last, its name, its link)
    pathRows = [ (k == 1, k == length path, name, target) | (k, (name, target)) <- zip [1 :: Int ..] path ]
    centre = case (mkind, macct) of
      (_, Just a) -> accountLeafName a
      (Just k, _) -> kindLabel k
      _ -> ""
    centreShort = if T.length centre > 11 then T.take 10 centre <> "\8230" else centre
    grandAmount = styleAmounts styles $ maSum (map sAmount slices)
    entriesLink = case macct of
      Just a -> Just (registerLink a)
      Nothing -> Nothing
    -- The accounts to pick from: the assets and liabilities touched by
    -- the entries of what is shown (the kind, the category), so each has
    -- something to show, the groups that several of them are in, and the
    -- one picked; by top level, each named without it, except where only
    -- one part would be left: a person's assets and their cards would both
    -- read "A" once picked.
    ownAccounts = S.fromList
      [ paccount p | t <- allTxnsIn spn, isShown t, p <- tpostings t, onlyReal p
                   , isType Asset (paccount p) || isType Liability (paccount p) ]
    isShown t = case mkind of
      Nothing -> True
      Just k  -> not $ null $ maybe id under macct $ kindPs k [t]
    ownGroups =
      [ g | g <- S.toList $ S.fromList $ concatMap parentAccountNames $ S.toList ownAccounts
          , let n = length (accountNameComponents g) + 1
          , S.size (S.map (take n . accountNameComponents) $ S.filter (isWithin g) ownAccounts) > 1 ]
    topOf = T.takeWhile (/= ':')
    pickLabel a = case accountNameComponents a of
      _ : rest@(_ : _ : _) -> T.intercalate " \8250 " rest
      parts -> T.intercalate " \8250 " parts
    pickLink mthr = (BreakdownR, kept ++ [("period", periodParam shown)] ++ throughParam mthr ++ qParams)
    -- (each group: its name, and its accounts: the name, the link, whether picked)
    accountPicks =
      [ (T.toTitle (topOf (NE.head g)), [(pickLabel a, pickLink (Just a), Just a == mthrough) | a <- NE.toList g])
      | g <- NE.groupBy ((==) `on` topOf) $ S.toAscList $ ownAccounts <> S.fromList ownGroups <> foldMap S.singleton mthrough ]
    accountFilter = $(hamletFile "templates/account-filter.hamlet")
    -- Over time: the periods before the one shown, of its length (a dozen
    -- weeks or months, eight quarters or years), and for each the figure
    -- of what is shown and of each part of the ring, each in its colour
    -- on the ring. The page draws one at a time, picked from a list: the
    -- whole first, then the parts; at the top, the three kinds together
    -- first, then each. Nothing for all dates or a span of one's own.
    -- hledger.js draws it from the JSON on the chart's div, with each
    -- period's label and the address of its breakdown.
    buckets = case shown of
      WeekPeriod{}    -> back 12
      MonthPeriod{}   -> back 12
      QuarterPeriod{} -> back 8
      YearPeriod{}    -> back 8
      DayPeriod{}     -> back 14
      _               -> []
    back n = reverse (take n (iterate periodPrevious shown))
    bucketLabel p = T.pack $ case p of
      MonthPeriod y m   -> formatTime (trTimeLocale trs) (if m == 1 then "%b '%y" else "%b") (fromGregorian y m 1)
      WeekPeriod b      -> formatTime (trTimeLocale trs) "%-d %b" b
      QuarterPeriod y k -> "Q" <> show k <> " '" <> drop 2 (show y)
      YearPeriod y      -> show y
      DayPeriod d       -> formatTime (trTimeLocale trs) "%-d %b" d
      _                 -> T.unpack (showPeriod p)
    signed k = if k == Income then maNegate else id
    kindPs k = case k of
      Income -> revenuePsOf
      Expenses -> expensePsOf
      Transfer -> transferPsOf
    -- (each line: its name, its colour, and its figure for a period's entries)
    lines' :: [(Text, Int, [Transaction] -> MixedAmount)]
    lines' = wholeLine ++ partLines
    wholeLine = case (mkind, macct) of
      (Just k, Just a)  -> [ (accountLeafName a, kindColour k, signed k . total . under a . kindPs k) ]
      (Just k, Nothing) -> [ (kindLabel k, kindColour k, signed k . total . kindPs k) ]
      (Nothing, _)      -> []
    partLines = case mkind of
      Nothing -> [ (kindLabel k, kindColour k, signed k . total . kindPs k) | k <- [Income, Expenses, Transfer] ]
      Just k  -> take 12
        [ (accountLeafName a, fromMaybe (i `mod` 8) (sColour s), signed k . total . under a . kindPs k)
        | (i, s) <- zip [0 :: Int ..] slices, Just a <- [sAcct s], Just a /= macct ]
    -- (each choice: its name, and the lines it draws)
    choices :: [(Text, [Int])]
    choices = case mkind of
      Nothing -> (tr trs "All", [0 .. length partLines - 1]) : [ (name, [i]) | (i, (name, _, _)) <- zip [0 ..] partLines ]
      Just _  -> [ (name, [i]) | (i, (name, _, _)) <- zip [0 ..] lines' ]
    bucketTxns = map (txnsIn . periodAsDateSpan) buckets
    lineAmounts = [ (name, colour, map f bucketTxns) | (name, colour, f) <- lines' ]
    hasData = any (\(_, _, amts) -> any ((/= 0) . qty) amts) lineAmounts
    mchartjson
      | null buckets || not hasData = Nothing
      | otherwise = Just $ encodeToLazyText $ object
          [ "labels" .= map bucketLabel buckets
          , "urls"   .= [ uncurry urlRender (linkIn p kept) | p <- buckets ]
          , "choices" .= [ object [ "label" .= name, "lines" .= is ] | (name, is) <- choices ]
          , "series" .= [ object [ "label" .= name, "colour" .= colour
                                 , "values" .= [ realToFrac (qty amt) :: Double | amt <- amts ]
                                 , "texts" .= map oneLine amts ]
                        | (name, colour, amts) <- lineAmounts ]
          ]
  defaultLayout $ do
    -- TRANSLATORS: the browser tab title of the breakdown page.
    setTitleI (HMsg "breakdown - hledger-web")
    $(widgetFile "breakdown")
