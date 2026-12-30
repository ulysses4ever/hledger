{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Hledger.Web.Handler.AddR
  ( getAddR
  , postAddR
  , putAddR
  ) where

import Data.Aeson.Types (Result(..))
import Data.List (intersperse)
import Data.Text qualified as T
import Network.HTTP.Types.Status (status400, status403)
import Text.Blaze.Html (preEscapedToHtml)
import Yesod

import Hledger
import Hledger.Cli.Commands.Add (appendToJournalFileOrStdout, journalAddTransaction)
import Hledger.Web.Import
import Hledger.Web.WebOptions (WebOpts(..))
import Hledger.Web.Widget.AddForm (addForm, receiptButton, transactionCollapseNewlines)

getAddR :: Handler ()
getAddR = do
  checkServerSideUiEnabled
  postAddR

postAddR :: Handler ()
postAddR = do
  checkServerSideUiEnabled
  VD{j, today, opts} <- getViewData
  require AddPermission

  ((res, view), enctype) <- runFormPost $ addForm j today Nothing
  case res of
    FormSuccess (t,f) -> do
      -- a showroom shows the form, and saves nothing
      when (showroom_ opts) $ do
        setMessageI (HMsg "This is a showroom: nothing is saved.")
        redirectBack
      let t' = txnTieKnot $ transactionCollapseNewlines t
      liftIO $ do
        ensureJournalFileExists f
        appendToJournalFileOrStdout f (showTransaction t')
      setDoneMessageI (HMsg "Transaction added.")
      -- back to the page the form was opened from
      redirectBack
    FormMissing -> showForm Nothing view enctype
    FormFailure errs -> do
      -- Escape each error, then join the lines with <br>. An unbalanced
      -- transaction's error embeds an excerpt of the submitted entry (account
      -- names, amounts), so it must be escaped; only the <br> we insert is
      -- raw. (Cf EditR, which uses toHtml.)
      mapM_ (setMessage . mconcat . intersperse (preEscapedToHtml ("<br>" :: T.Text)) . map toHtml . T.lines) errs
      kind <- lookupPostParam "kind"
      showForm (Just $ fromMaybe "" kind) view enctype
  where
    -- after a rejected Save, the form shows what was entered, as the kind of
    -- entry it was sent as (hledger.js reads data-rejected)
    showForm :: Maybe T.Text -> Widget -> Enctype -> Handler ()
    showForm rejected view enctype = do
      back <- currentPage
      sendResponse =<< defaultLayout [whamlet|
        <div .add-page-heading>
          <h2>Add transaction
          ^{receiptButton}
        <div .row.add-page>
          <form#addform.form.col-xs-12.col-sm-11 method=post enctype=#{enctype} :isJust rejected:data-rejected=#{fromMaybe "" rejected}>
            <input type=hidden name=back value=#{back}>
            ^{view}
      |]

-- Add a single new transaction, send as JSON via PUT, to the journal.
-- The web form handler above should probably use PUT as well.
putAddR :: Handler RepJson
putAddR = do
  VD{j, opts} <- getViewData
  require AddPermission

  (r :: Result Transaction) <- parseCheckJsonBody
  case r of
    Error err -> sendStatusJSON status400 ("could not parse json: " ++ err ::String)
    Success t -> do
      when (showroom_ opts) $ sendStatusJSON status403 ("this is a showroom: nothing is saved" :: String)
      void $ liftIO $ journalAddTransaction j (cliopts_ opts) $ transactionCollapseNewlines t
      sendResponseCreated TransactionsR
