{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TemplateHaskell #-}

module Hledger.Web.Widget.AddForm
  ( addForm
  , addFormIn
  , addFormForRule
  , addModal
  , receiptButton
  , accountsToPostTo
  , currenciesToPick
  , defaultCurrency
  , transactionCollapseNewlines
  ) where

import Control.Applicative ((<|>))
import Control.Monad.State.Strict (evalStateT)
import Data.Bifunctor (first)
import Data.Char (isAlpha)
import Data.Function (on)
import Data.List (dropWhileEnd, elemIndex, groupBy, maximumBy, nub, sortOn, unfoldr)
import Data.Map.Strict qualified as M
import Data.Maybe (isJust, fromMaybe, listToMaybe)
import Data.Ord (comparing)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day)
import Text.Blaze.Internal (Markup)
import Text.Megaparsec (bundleErrors, eof, parseErrorTextPretty, runParser)
import Yesod

import Hledger.Utils.I18n (Translations, substitutePlaceholders, tr, trc, trf)
import Hledger
import Hledger.Web.App (App(..), currentPage, Handler, Widget, HMsg(..), Route(..), requestTranslations)
import Hledger.Web.Settings (widgetFile)
import Hledger.Web.WebOptions (receiptReaderOn)
import Hledger.Web.Widget.Common (archivedAccounts)
import Data.Function ((&))
import Control.Arrow (right)

-- | Replace newlines with spaces in the transaction fields which are written
-- to the journal file verbatim: the description, the code, and the posting
-- account names. A newline in one of these would split the rendered entry
-- across lines, letting arbitrary journal directives (eg an include) be
-- written into the file. The journal format can't represent a newline in
-- these fields anyway - their parsers stop at end of line - and the CSV
-- reader collapses them likewise, so nothing that could round trip is lost.
-- Comments are left alone: they are rendered as one ";" line per line, so
-- newlines in them are safe.
transactionCollapseNewlines :: Transaction -> Transaction
transactionCollapseNewlines t = t
  { tdescription = collapse $ tdescription t
  , tcode        = collapse $ tcode t
  , tpostings    = map collapseacct $ tpostings t
  }
  where
    collapse = T.map (\c -> if c == '\n' || c == '\r' then ' ' else c)
    -- Account names are also normalised to single spaces, since two spaces
    -- would end the account name when the entry is read back.
    collapseacct p = p{paccount = T.unwords . T.words $ paccount p}

-- | The accounts to post to: those with nothing under them, and those
-- the books post to themselves. An account that only has accounts
-- under it is a group, not a place money sits, declared or not, and a
-- posting to one was a slip (A › checking, for A › checking › chase).
-- Nor an archived account, except these ones.
accountsToPostTo :: Journal -> [AccountName] -> [AccountName]
accountsToPostTo j wanted =
  [a | a <- allNames, a `elem` used || not (any ((a <> ":") `T.isPrefixOf`) allNames), a `S.notMember` archived || a `elem` wanted]
  where
    allNames = journalAccountNamesDeclaredOrImplied j
    used = journalAccountNamesUsed j
    archived = archivedAccounts j

-- | The currencies to pick from beside an amount: the journal's.
currenciesToPick :: Journal -> [Text]
currenciesToPick = filter (not . T.null) . S.toList . journalCommodities

-- | The one of them picked at first: dollars, else the first.
defaultCurrency :: [Text] -> Text
defaultCurrency cs = if "$" `elem` cs then "$" else fromMaybe "" (listToMaybe cs)

-- | The add form in its dialog, on the journal and register pages; the
-- register's account, when given, starts the entry (see 'addFormIn').
addModal :: Route App -> Journal -> Day -> Maybe AccountName -> Widget
addModal addR j today macct = do
  (addView, addEnctype) <- handlerToWidget $ generateFormPost (addFormIn macct j today Nothing)
  back <- handlerToWidget currentPage
  [whamlet|
<dialog #addmodal aria-labelledby="addLabel">
  <div .modal-header>
    <button type="button" .close data-dismiss="modal" aria-label=_{HMsg "Close"}>&times;
    ^{receiptButton}
    <h3 .modal-title #addLabel>_{HMsg "Add a transaction"}
  <div .modal-body>
    <form#addform.form action=@{addR} method=POST enctype=#{addEnctype}>
      <input type=hidden name=back value=#{back}>
      ^{addView}
|]

-- | The camera button beside the heading over a new entry's form, which
-- fills the form from a receipt's photo or PDF (hledger.js); nothing when there is
-- no --receipt-reader. The file input it opens has no capture attribute, so
-- that a phone offers its photos and files beside its camera.
receiptButton :: Widget
receiptButton = do
  opts <- appOpts <$> getYesod
  [whamlet|
$if isJust (receiptReaderOn opts)
  <button type=button #receipt-button .receipt-button data-url=@{ReceiptR}
      data-failed=_{HMsg "The receipt could not be read."}
      data-down=_{HMsg "The receipt reader is not working right now."}
      data-toobig=_{HMsg "The file is too big (the limit is 2 MB)."}
      data-busy=_{HMsg "Too many receipts are being read. Try again in a moment."}
      title=_{HMsg "Scan a receipt"} aria-label=_{HMsg "Scan a receipt"}>
    <span .glyphicon .glyphicon-camera aria-hidden="true">
  <input type=file #receipt-file accept="image/*,application/pdf" hidden>
|]

-- | The form for a transaction: empty for a new one, or filled with an
-- existing one for editing it (the transaction page). Edited, the
-- transaction keeps its code, comment and tags, which the form does not
-- show; its status comes from the form.
addForm :: Journal -> Day -> Maybe Transaction -> Markup -> MForm Handler (FormResult (Transaction,FilePath), Widget)
addForm = addFormIn Nothing

-- | The add form on a page about one account (a register): a new entry
-- starts on it, as what it is paid from (an asset, liability or equity
-- account) or what it is (an expense or revenue account).
addFormIn :: Maybe AccountName -> Journal -> Day -> Maybe Transaction -> Markup -> MForm Handler (FormResult (Transaction,FilePath), Widget)
addFormIn macct j today mtxn = identifyForm "add" (addForm' False macct j today mtxn)

-- | The add form as a recurring rule's page embeds it: an instance of
-- the rule, whose status is the rule's business, not the form's.
addFormForRule :: Journal -> Day -> Maybe Transaction -> Markup -> MForm Handler (FormResult (Transaction,FilePath), Widget)
addFormForRule j today mtxn = identifyForm "add" (addForm' True Nothing j today mtxn)

addForm' :: Bool -> Maybe AccountName -> Journal -> Day -> Maybe Transaction -> Markup -> MForm Handler (FormResult (Transaction,FilePath), Widget)
addForm' forRule macct j today mtxn extra = do
  trs <- lift requestTranslations
  opts <- lift $ appOpts <$> getYesod
  let  -- bindings used in add-form.hamlet
    editing = isJust mtxn
    -- a new entry can be filled from a receipt (see receiptButton)
    fromReceipt = not editing && not forRule && isJust (receiptReaderOn opts)
    statusHidden = not editing || forRule
    -- the existing transaction's fields, as the form shows them
    (defPayee, defNote) = case T.breakOn " | " . tdescription <$> mtxn of
      Just (p, n) | not (T.null n) -> (Just (T.strip p), Just (T.strip (T.drop 3 n)))
      Just (p, _) -> (Just (T.strip p), Nothing)
      Nothing -> (Nothing, Nothing)
    -- each posting's account, amount and currency; the last amount is left
    -- to hledger, as in a new entry, so that changing the first amount keeps
    -- the entry balanced
    defRows = case tpostings <$> mtxn of
      Just ps@(_ : _) -> [(paccount p, if i == length ps then "" else shownNumber p, shownCommodity p) | (i, p) <- zip [1 :: Int ..] ps]
      _ -> []
    -- an amount as it is typed: the number alone, its currency picked beside
    -- it, and an income's positive (see validatePostings)
    shownNumber p = case amountsRaw (pamount p) of
      [a] -> wbToText $ showAmountB machineFmt{displayCommodity = False} (if isRevenue (paccount p) then negate a else a)
      _ -> wbToText $ showMixedAmountB oneLineNoCostFmt (pamount p)
    shownCommodity p = case amountsRaw (pamount p) of
      [a] -> acommodity a
      _ -> ""
    isRevenue a = accountType a == Just Revenue
    -- the currencies to pick from beside an amount: the journal's, dollars first
    commodities = currenciesToPick j
    defaultCommodity = defaultCurrency commodities
    pickedCommodity c = if T.null c then defaultCommodity else c
    statusOptions = [(tr trs "Unmarked", Unmarked), (tr trs "Pending", Pending), (tr trs "Cleared", Cleared)]
    -- the payees the field offers as it is typed into: the ten used most, then all of them
    payeeCounts = M.fromListWith (+) [(transactionPayee t, 1 :: Int) | t <- jtxns j, not (T.null (transactionPayee t))]
    frequentPayees = map fst $ take 10 $ sortOn (negate . snd) $ M.toList payeeCounts
    allPayees = sortOn T.toLower $ filter (not . T.null) $ journalPayeesDeclaredOrUsed j
    -- the notes the note field offers as it is typed into: the books' notes,
    -- the most used first, and with each payee the notes it is used with
    -- most, which hledger.js offers first once that payee is named
    payeeNoteCounts = M.fromListWith (+)
      [((p, n), 1 :: Int) | t <- jtxns j, let (p, n) = payeeAndNoteFromDescription (tdescription t), not (T.null n)]
    noteCounts = M.fromListWith (+) [(n, c) | ((_, n), c) <- M.toList payeeNoteCounts]
    frequentNotes = map fst $ take 500 $ sortOn (negate . snd) $ M.toList noteCounts
    payeeNotesMap = M.map (T.intercalate "\t" . map fst . take 5 . sortOn (negate . snd)) $
      M.fromListWith (++) [(p, [(n, c)]) | ((p, n), c) <- M.toList payeeNoteCounts]
    payeeNotes p = M.findWithDefault "" p payeeNotesMap
    files = fst <$> jfiles j
    deffile = journalFilePath j
    accountPlaceholder = tr trs "Account {n}"
    amountPlaceholder = tr trs "Amount {n}"
    numbered template n = substitutePlaceholders [("n", T.pack (show n))] template
    -- The second row is the account the entry is paid from or into; later
    -- rows are numbered.
    accountLabel :: Int -> Text
    accountLabel 2 = tr trs "Account"
    accountLabel n = numbered accountPlaceholder n
    amountLabel :: Int -> Text
    amountLabel 1 = tr trs "Amount"
    amountLabel n = numbered amountPlaceholder n
    -- The first row picks a category, then an account within it: under
    -- Expenses and Income, each second-level account (food, utilities, ...)
    -- is a category whose accounts are listed by their remaining parts; the
    -- other top-level accounts are each one category, under "Transfer".
    -- Each category: its key (an account name), its label, and its accounts.
    isCategoryTop t = T.toLower t `elem` ["expenses", "income", "revenues"]
    categoryKey a = case accountNameComponents a of
      t : c : _ | isCategoryTop t -> t <> ":" <> c
      t : _ -> t
      [] -> a
    categoryLabel k = case accountNameComponents k of
      _ : c : _ -> c
      t : _ -> T.toTitle t
      [] -> k
    withinLabel k a = case drop (length (accountNameComponents k)) (accountNameComponents a) of
      [] -> categoryLabel k
      rest -> T.intercalate " \8250 " rest
    -- The accounts to post to; of the archived ones, only those the entry
    -- being edited is on, or the one whose page the form is opened from.
    names = accountsToPostTo j wanted
    wanted = maybe [] (map paccount . tpostings) mtxn ++ maybe [] pure macct
    -- A category's accounts are those under it; one with none is itself
    -- the account. One with both, posted to itself and with subcategories
    -- (reimbursements, and reimbursements › insurance), lists itself first.
    within k = case [(a, withinLabel k a) | a <- names, categoryKey a == k, a /= k, not (isCategoryTop a)] of
      [] -> [(k, categoryLabel k)]
      subs -> [(k, categoryLabel k) | k `elem` journalAccountNamesUsed j] ++ subs
    categoryKeys = nub $ map categoryKey [a | a <- names, not (isCategoryTop a)]
    -- Each group: its key (the kind of entry it is), its label, its categories.
    categoryGroups :: [(Text, Text, [(Text, Text, [(Text, Text)])])]
    categoryGroups =
      [ (key, grp, cats)
      | (key, grp, isIn) <- [("expenses", tr trs "Expenses", (== "expenses") . T.toLower . topOf), ("income", tr trs "Income", (`elem` ["income", "revenues"]) . T.toLower . topOf), ("transfer", tr trs "Transfer", not . isCategoryTop . topOf)]
      , let cats = [ (k, categoryLabel k, within k) | k <- categoryKeys, isIn k ]
      , not (null cats) ]
    -- The accounts to pick from, grouped by top-level account, each shown
    -- without that top level: under "Expenses", "food › groceries". The
    -- first row is usually the expense or income, the others the account
    -- that pays or receives, so each row lists its likely groups first;
    -- every group is in every row, since a transfer names two accounts.
    topOf = T.takeWhile (/= ':')
    accountGroups :: [(Text, [(Text, Text)])]
    accountGroups =
      [ (T.toTitle (topOf (head g)), [(a, optionLabel a) | a <- g])
      | g <- groupBy ((==) `on` topOf) names ]
    accountGroupsFor :: Int -> [(Text, [(Text, Text)])]
    accountGroupsFor n = sortOn (rank . fst) accountGroups
      where
        first = if n == 1 then ["expenses", "income", "revenues"] else ["assets", "liabilities", "equity"]
        rank g = fromMaybe (length first) $ elemIndex (T.toLower g) first
    optionLabel a = case accountNameComponents a of
      _ : rest@(_ : _) -> T.intercalate " \8250 " rest
      _ -> a
    -- The second row's default: the asset or liability account with the most
    -- postings, which is what most entries are paid from. An account's type is
    -- the journal's, else what its name says (Assets, liabilities:card, ...).
    accountType a = journalAccountType j a <|> accountNameInferType a
    fundingDefault =
      case M.toList $ M.fromListWith (+) [(paccount p, 1 :: Int) | p <- journalPostings j, paccount p `elem` names, accountType (paccount p) `elem` [Just Asset, Just Cash, Just Liability]] of
        [] -> ""
        counts -> fst $ maximumBy (comparing snd) counts
    -- The account in view starts a new entry: an asset, liability or
    -- equity account is what it is paid from (the second row), an expense
    -- or revenue account what it is (the first); the browser's remembered
    -- choice leaves that row alone (hledger.js reads data-current-row).
    currentRowN :: Maybe Int
    currentRowN = case (mtxn, macct, accountType =<< macct) of
      (Nothing, Just _, Just t)
        | any (t `isAccountSubtypeOf`) [Asset, Liability, Equity] -> Just 2
        | any (t `isAccountSubtypeOf`) [Expense, Revenue] -> Just 1
      _ -> Nothing
    currentRow = maybe "" (T.pack . show) currentRowN :: Text
    -- The account a row shows: what was submitted, else the row's default.
    chosen :: Int -> Text -> Text
    chosen n acc
      | not (T.null acc) = acc
      | Just n == currentRowN, Just a <- macct = a
      | n == 2 = fundingDefault
      | otherwise = ""
    -- custom fields
    dateField = textField & checkMMap (pure . right fromEFDay . validateDate) (T.pack . show)
      where
        validateDate s =
          first (const (tr trs "Invalid date format")) $
          fixSmartDateStrEither' today (T.strip s)
    dateSettings = FieldSettings "date" Nothing Nothing (Just "date") [("class", "form-control input-lg"), ("placeholder", trc trs "placeholder" "Date")]
    descSettings = FieldSettings "desc" Nothing Nothing (Just "description") [("class", "form-control input-lg"), ("placeholder", trc trs "placeholder" "Payee"), ("size", "40"), ("autocomplete", "off")]
    noteSettings = FieldSettings "note" Nothing Nothing (Just "note") [("class", "form-control input-lg"), ("placeholder", trc trs "placeholder" "Note"), ("size", "40"), ("autocomplete", "off")]
    statusSettings = FieldSettings "status" Nothing Nothing (Just "status") [("class", "form-control input-lg")]
  (dateRes, dateView) <- mreq dateField dateSettings (tdate <$> mtxn)
  (descRes, descView) <- mopt textField descSettings (Just defPayee)
  (noteRes, noteView) <- mopt textField noteSettings (Just defNote)
  -- optional: a client that does not send it (the JSON API, an old form)
  -- leaves the status as it was, unmarked for a new entry
  (statusRes, statusView) <- mopt (selectFieldList statusOptions) statusSettings (Just . tstatus <$> mtxn)
  (acctsRes, _)       <- mreq listField acctSettings Nothing
  (amtsRes, _)        <- mreq listField amtSettings  Nothing
  (cmdtysRes, _)      <- mreq listField cmdtySettings Nothing
  (fileRes, fileView) <- mopt fileField' fileSettings Nothing
  let
    (postingsRes, displayRows) = validatePostings trs isRevenue defRows acctsRes amtsRes cmdtysRes
    -- the first row's amount, asked for at the top of the form
    (amt1, cmdty1, amtE1) = case displayRows of
      (_, (_, a, c, _, e)) : _ -> (a, c, e)
      [] -> ("", "", Nothing)
    -- hledger keeps a note after the payee in the description: "Payee | note".
    descWithNote = joinNote <$> descRes <*> noteRes
    joinNote mpayee mnote = case (T.strip <$> mpayee, T.strip <$> mnote) of
      (payee, Just note) | not (T.null note) -> Just $ case payee of
        Just p | not (T.null p) -> p <> " | " <> note
        _ -> note   -- a transfer has no payee: the note is the description
      (payee, _) -> payee
    formRes = withStatus <$> statusRes <*> validateTransaction deffile dateRes descWithNote postingsRes fileRes
    withStatus mst (t, f) = (t{tstatus = fromMaybe (maybe Unmarked tstatus mtxn) mst}, f)
  return (formRes, $(widgetFile "add-form"))
  where
    listField = Field
      { fieldParse = const . pure . Right . Just . dropWhileEnd T.null
      , fieldView = error' "listField should not be used for rendering"  -- PARTIAL:
      , fieldEnctype = UrlEncoded
      }
    fileField' :: Field Handler FilePath
    fileField' = selectFieldList [(T.pack f, f) | f <- fs] & check validateFilepath
      where
        fs = journalFilePaths j
        validateFilepath :: FilePath -> Either FormMessage FilePath
        validateFilepath f
          | f `elem` fs = Right f
          | otherwise = Left $ MsgInputNotFound $ T.pack f
    -- field settings
    acctSettings = FieldSettings "account" Nothing Nothing (Just "account") []
    amtSettings  = FieldSettings "amount" Nothing Nothing (Just "amount") []
    cmdtySettings = FieldSettings "commodity" Nothing Nothing (Just "commodity") []
    fileSettings = FieldSettings "file" Nothing Nothing (Just "file") [("class", "form-control input-lg")]

validateTransaction ::
     FilePath -> FormResult Day -> FormResult (Maybe Text) -> FormResult [Posting] -> FormResult (Maybe FilePath)
  -> FormResult (Transaction, FilePath)
validateTransaction deffile dateRes descRes postingsRes fileRes =
  case makeTransaction <$> dateRes <*> descRes <*> postingsRes <*> fileRes of
    FormSuccess (txn,f) -> case balanceSingleTransaction defbalancingopts txn of
      Left e     -> FormFailure [T.pack e]
      Right txn' -> FormSuccess (txn',f)
    x -> x
  where
    makeTransaction date mdesc postings mfile =
      (nulltransaction {
         tdate = date
        ,tdescription = fromMaybe "" mdesc
        ,tpostings = postings
        ,tsourcepos = (initialPos f, initialPos f)
        }, f)
      where f = fromMaybe deffile mfile

-- | Parse a list of postings out of a list of accounts and a corresponding list
-- of amounts, each with the currency picked beside it. An amount typed on a
-- revenue account is money received, so it is stored negated, as the books
-- have it.
validatePostings ::
     Translations -> (Text -> Bool) -> [(Text, Text, Text)] -> FormResult [Text] -> FormResult [Text] -> FormResult [Text]
  -> (FormResult [Posting], [(Int, (Text, Text, Text, Maybe Text, Maybe Text))])
validatePostings trs isRevenue defaults acctsRes amtsRes cmdtysRes = let
  missingamount = tr trs "Missing amount"
  missingaccount = tr trs "Missing account"

  -- Zip accounts, amounts and currencies, fill in missing values and drop empty rows.
  rows :: [(Text, Text, Text)]
  rows = filter (not . isEmpty) submitted
  submitted = [ (acc, amt, c) | ((acc, amt), c) <- zip pairs (formSuccess [] cmdtysRes ++ repeat "") ]
    where pairs = zipDefault "" (formSuccess [] acctsRes) (formSuccess [] amtsRes)
  isEmpty (acc, amt, _) = T.null acc && T.null amt

  -- An empty first row, with others after it: it is shown again in its place,
  -- so that the account paid from does not move up into it. If there is no
  -- amount in the others either, nothing was entered (that account is the
  -- form's own default), and this row is where to begin.
  emptyFirst = case submitted of
    r@(_, _, c) : _ | isEmpty r, not (null rows) -> Just c
    _ -> Nothing
  nothingEntered = isJust emptyFirst && and [T.null amt | (_, amt, _) <- rows]

  -- Parse values and check for incomplete rows with only an account or an amount.
  -- The boolean in unfoldr state is for special handling of 'missingamt', where
  -- one row may have only an account and not an amount.
  postings :: [(Text, Text, Text, Either (Maybe Text, Maybe Text) Posting)]
  postings = unfoldr go (True, rows)
    where
      go (True, (x, "", c):y:xs) = Just ((x, "", c, zipRow (checkAccount x) (Left missingamount)), (True, y:xs))
      go (True, (x, "", c):xs) = Just ((x, "", c, zipRow (checkAccount x) (Right missingamt)), (False, xs))
      go (False, (x, "", c):xs) = Just ((x, "", c, zipRow (checkAccount x) (Left missingamount)), (False, xs))
      go (_, ("", y, c):xs) = Just (("", y, c, zipRow (Left missingaccount) (checkAmount c y)), (False, xs))
      go (_, (x, y, c):xs) = Just ((x, y, c, zipRow (checkAccount x) (checkAmount c y)), (True, xs))
      go (_, []) = Nothing

  zipRow (Left e) (Left e') = Left (Just e, Just e')
  zipRow (Left e) (Right _) = Left (Just e, Nothing)
  zipRow (Right _) (Left e) = Left (Nothing, Just e)
  zipRow (Right acct') (Right amt) = Right (nullposting {paccount = acct, preal = atype, pamount = mixedAmount amt'})
    where
      acct = accountNameWithoutPostingType acct'
      atype = accountNamePostingType acct'
      amt' = if isRevenue acct && amt /= missingamt then negate amt else amt

  -- The parser's own message stays in English, inside a translated frame.
  -- (The signature keeps this polymorphic under MonoLocalBinds, since it mentions trs.)
  errorToFormMsg :: Either HledgerParseErrors a -> Either Text a
  errorToFormMsg = first ((\e -> trf trs "Invalid value: {error}" [("error", e)]) . T.pack .
                          foldl (\s a -> s <> parseErrorTextPretty a) "" .
                          bundleErrors)
  checkAccount = errorToFormMsg . runParser (accountnamep <* eof) "" . T.strip
  -- the currency picked beside an amount applies unless the amount names one itself
  checkAmount c = errorToFormMsg . runParser (evalStateT (amountp <* eof) nulljournal) "" . withCommodity c . T.strip
  withCommodity c amt
    | T.null c || T.null amt || T.any (\ch -> isAlpha ch || ch `elem` ("$\8364\163\8381\165" :: String)) amt = amt
    | T.all isAlpha c = amt <> " " <> c
    | T.isPrefixOf "-" amt = "-" <> c <> T.drop 1 amt
    | otherwise = c <> amt

  -- Add errors to forms with zero rows if the form is not a FormMissing
  result :: [(Text, Text, Text, Either (Maybe Text, Maybe Text) Posting)]
  result = case (acctsRes, amtsRes) of
    -- nothing submitted: show the defaults, an existing transaction's rows
    (FormMissing, FormMissing) -> [(acc, amt, c, Right nullposting) | (acc, amt, c) <- defaults]
    _ -> case postings of
      [] -> [ ("", "", "", Left (Just missingaccount, Just missingamount))
           , ("", "", "", Left (Just missingaccount, Nothing))
           ]
      xs -> xs

  -- Prepare rows for rendering - resolve Eithers into error messages and pad to
  -- at least two rows (the form has a button for more)
  display' = flip fmap result $ \(acc, amt, c, res) -> case res of
    Left (mAccountErr, mAmountErr) -> (acc, amt, c, mAccountErr, mAmountErr)
    Right _ -> (acc, amt, c, Nothing, Nothing)
  display'' = [("", "", c, whenNothing missingaccount, whenNothing missingamount) | Just c <- [emptyFirst]] ++ display'
  whenNothing e = if nothingEntered then Just e else Nothing
  display = display'' ++ replicate (2 - length display'') ("", "", "", Nothing, Nothing)

  -- And finally prepare the final FormResult [Posting]
  formResult = case traverse (\(_, _, _, x) -> x) result of
    _ | nothingEntered -> FormFailure [tr trs "Postings validation failed"]
    Left _ -> FormFailure [tr trs "Postings validation failed"]
    Right xs -> FormSuccess xs

  in (formResult, zip [(1 :: Int)..] display)

zipDefault :: a -> [a] -> [a] -> [(a, a)]
zipDefault def (b:bs) (c:cs) = (b, c):(zipDefault def bs cs)
zipDefault def (b:bs) [] = (b, def):(zipDefault def bs [])
zipDefault def [] (c:cs) = (def, c):(zipDefault def [] cs)
zipDefault _ _ _ = []

formSuccess :: a -> FormResult a -> a
formSuccess def res = case res of
  FormSuccess x -> x
  _ -> def
