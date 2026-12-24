-- | /journal handlers.

{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Hledger.Web.Handler.JournalR where

import Data.List (nub)
import Data.Text qualified as T
import Hledger.Utils.I18n (tr, trf)
import Hledger
import Hledger.Cli.CliOptions
import Hledger.Web.App (PageHeading(..))
import Hledger.Web.Import
import Hledger.Web.Paging
import Hledger.Web.WebOptions
import Hledger.Web.Widget.AddForm (addModal)
import Hledger.Web.Widget.Common
            (accountNameAsHtml, accountQuery, mixedAmountAsHtml,
             transactionFragment, replaceInacct, journalDayQuery)
import Hledger.Web.Widget.Entry
import Hledger.Web.Widget.Period (isAllTime, pagePeriod, periodBand, periodQuery)

-- | The formatted journal view, with sidebar.
getJournalR :: Handler Html
getJournalR = do
  checkServerSideUiEnabled
  VD{perms, j, q, opts, qparam, qopts, today, trs} <- getViewData
  require ViewPermission
  pagereq <- pageRequest
  -- The journal shows each entry single-sided unless "Show both sides" was
  -- ticked, which hledger.js remembers in this cookie.
  bothSides <- (== Just "1") . lookup "journalbothsides" . reqCookies <$> getRequest
  -- The period shown: the search's dates, or the period parameter, or this
  -- month (see pagePeriod).
  mperiod <- lookupGetParam "period"
  shown <- case pagePeriod today (alltime_ opts) qparam q mperiod of
    Right p -> return p
    Left err -> PeriodAll <$ setMessage (toHtml $ "Could not parse the period: " <> T.pack err)
  let title = case inAccount qopts of
        Nothing         -> tr trs "General Journal"
        Just (a, True)  -> trf trs "Transactions in {account}" [("account", a)]
        Just (a, False) -> trf trs "Transactions in {account} (excluding subaccounts)" [("account", a)]
      title' = if q /= Any then trf trs "{title}, filtered" [("title", title)] else title
      -- An account's register, opened on the page holding this transaction.
      acctlink a t = (RegisterR, [("q", replaceInacct qparam $ accountQuery a), ("txn", T.pack $ show $ tindex t)])
      q' = filterQuery (not . queryIsDepth) q
      -- the search, and the period's dates if they are not the search's own
      qp | filterQuery queryIsDateOrDate2 q' /= Any = q'
         | otherwise = simplifyQuery $ And [q', periodQuery shown]
      rspec = (reportspec_ $ cliopts_ opts){_rsQuery = qp}
      -- The matching transactions, newest first; this page shows one page of them.
      alltxns = reverse $
        styleAmounts (journalCommodityStylesWith HardRounding j) $
        entriesReport rspec j
      (page, items) = pageOf pagereq tindex alltxns
      -- How much the period's entries spent and earned: their postings to
      -- expense accounts, and to revenue accounts, by account type.
      atype = journalAccountType j
      -- (as of today: entries dated later are shown, folded away, but not counted)
      isFuture t = tdate t > today
      -- an instance of a recurring rule carries the rule's tag
      isRecurring t = any ((== "recurring") . fst) (ttags t)
      typeTotal ty = sumPostings [p | t <- alltxns, not (isFuture t), p <- tpostings t, maybe False (`isAccountSubtypeOf` ty) $ atype (paccount p)]
      futureCount = length (filter isFuture items)
      spent = typeTotal Expense
      earned = maNegate $ typeTotal Revenue
      oneLine = wbToText . showMixedAmountB oneLineNoCostFmt{displayZeroCommodity = True}
      -- the period band, with the totals under it
      -- TRANSLATORS: under the period at the top of the journal, as in
      -- "spent $120.00 · earned $3,200.00": the total of its expenses, and
      -- of its income.
      -- (each label stays on one line with its amount; a narrow screen
      -- breaks the line at the dot between them, hledger.css)
      totals = [hamlet|
        <div .period-totals>
          <span .totals-part>
            <span .totals-label>#{tr trs "spent"} #
            <span .amount .spent>#{oneLine spent}
          \ · #
          <span .totals-part>
            <span .totals-label>#{tr trs "earned"} #
            <span .amount .earned>#{oneLine earned}
        |]
      noParams = []
      transactionFrag = transactionFragment j
      -- Each entry, with the summary a phone shows of it, and the
      -- accounts that summary names on its second line: where a payment
      -- came from, where income went, or both, for a transfer.
      entries = [(t, summarizeEntry atype t) | t <- items]
      -- a row's title: the description, or for a transfer without one,
      -- what it is (as the phone's block says)
      entryTitle t es
        | not (T.null (tdescription t)) = textElideRight 60 (tdescription t)
        | esKind es == Moving = tr trs "Transfer"
        | otherwise = ""
      lineFrom es = if esKind es == Earning then [] else take 1 (esFrom es)
      lineTo es = if esKind es == Spending then [] else take 1 (esTo es)
      bothEnds es = not (null (lineFrom es) || null (lineTo es))
      -- Is this a posting the money came from, its amounts all negative ?
      -- Single-sided, the journal shows those accounts on a line of their
      -- own, without amounts.
      isSource amt = isNegativeMixedAmount amt == Just True
      -- The entry's postings, the first that is not a source marked as the
      -- main one: single-sided, it sits on the title row (the category and
      -- the amount beside the description), and its own row is hidden.
      postingRows :: Transaction -> [(Posting, Bool)]
      postingRows t = go False (tpostings t)
        where
          go _ [] = []
          go seen (p : ps)
            | not seen && not (isSource (pamount p)) = (p, True) : go True ps
            | otherwise = (p, False) : go seen ps
      mainPosting t = listToMaybe [p | (p, True) <- postingRows t]
      -- An entry between two accounts, the usual kind: where the money
      -- came from and where it went. Single-sided it is one line, the two
      -- accounts with an arrow between them beside the description; an
      -- entry with more accounts keeps its rows.
      flowOf :: Transaction -> Maybe (Posting, Posting)
      flowOf t = case (filter (isSource . pamount) ps, filter (not . isSource . pamount) ps) of
        ([src], [dst]) -> Just (src, dst)
        _ -> Nothing
        where ps = filter (not . mixedAmountLooksZero . pamount) (tpostings t)
      -- The accounts an entry's money came from, each with the separator
      -- that follows it.
      sourceAccounts :: Transaction -> [(AccountName, Text)]
      sourceAccounts t =
        let accts = nub [paccount p | p <- tpostings t, isSource (pamount p)]
        in zip accts (drop 1 (", " <$ accts) ++ [""])

  cacheSet (PageHeading title')
  addLink <- addPageLink
  defaultLayout $ do
    -- TRANSLATORS: the browser tab title of this page.
    setTitleI (HMsg "journal - hledger-web")
    $(widgetFile "journal")
