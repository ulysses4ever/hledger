{-|
Reading a receipt's photo with an external command (--receipt-reader), to
fill the add form. The command gets one JSON document on stdin, the photo
and what the books know that helps to read it, and prints one JSON document,
what it read; every field of that is checked here before it is used.
-}

{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Hledger.Web.Receipt
  ( ReceiptContext(..)
  , receiptContext
  , receiptRequest
  , checkReading
  , runReceiptReader
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent.Async (withAsync)
import Control.Exception (IOException, handle, try)
import Data.Aeson (Object, Value(..), object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Lazy qualified as BL
import Data.Char (isControl, isDigit)
import Data.List (delete, sortOn)
import Data.Map.Strict qualified as M
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (Day, addDays, defaultTimeLocale, parseTimeM)
import System.Exit (ExitCode(..))
import System.IO (BufferMode(..), hClose, hSetBuffering)
import System.Process (CreateProcess(..), StdStream(..), proc, waitForProcess, withCreateProcess)
import System.Timeout (timeout)

import Hledger
import Hledger.Web.Widget.AddForm (accountsToPostTo, currenciesToPick, defaultCurrency)

-- | What the books know that helps to read a receipt, and to check a reading.
data ReceiptContext = ReceiptContext
  { rcToday      :: Day
  , rcCurrencies :: [Text]         -- ^ those the add form offers, its default first
  , rcCategories :: [AccountName]  -- ^ the expense accounts it offers
  , rcPayees     :: [(Text, Maybe (AccountName, Int, Int), Maybe AccountName)]
      -- ^ the payees used most, each with the category and the payable
      --   account it is most often entered with; and with the category, how
      --   many of its transactions have that one, and how many have any
  , rcCards      :: [(AccountName, [Text])]
      -- ^ the payable accounts declared with a last4: tag, a card's last four digits
  , rcPayable    :: [AccountName]  -- ^ the asset and liability accounts the form offers
  }

receiptContext :: Journal -> Day -> ReceiptContext
receiptContext j today = ReceiptContext
  { rcToday = today
  , rcCurrencies = [c | c <- [defcurrency], not (T.null c)] ++ delete defcurrency (currenciesToPick j)
  , rcCategories = categories
  , rcPayees = take 300
      [ (payee, (\(c, n) -> (c, n, uses)) <$> mostUsed cats, fst <$> mostUsed accts)
      | (payee, (_, uses, cats, accts)) <- sortOn (\(_, (n, _, _, _)) -> negate n) $ M.toList payees ]
  , rcCards = [(a, digits) | a <- payable, let digits = lastFours a, not (null digits)]
  , rcPayable = payable
  }
  where
    defcurrency = defaultCurrency (currenciesToPick j)
    offered = accountsToPostTo j []
    categories = filter (hasType [Expense]) offered
    payable = filter (hasType [Asset, Liability]) offered
    -- an account's type is the journal's, else what its name says
    hasType types a = case journalAccountType j a <|> accountNameInferType a of
      Just t -> any (t `isAccountSubtypeOf`) types
      Nothing -> False
    -- each payee's transactions, those with a category, those with each
    -- category, and its postings to each payable account
    payees = M.fromListWith (\(n, u, c, a) (n', u', c', a') -> (n + n', u + u', M.unionWith (+) c c', M.unionWith (+) a a'))
      [ (payee, (1 :: Int, if M.null cats then 0 else 1, cats, tally payableSet t))
      | t <- jtxns j, let payee = transactionPayee t, not (T.null payee)
      , let cats = 1 <$ tally categorySet t ]
    categorySet = S.fromList categories
    payableSet = S.fromList payable
    tally accts t = M.fromListWith (+) [(paccount p, 1 :: Int) | p <- tpostings t, paccount p `S.member` accts]
    mostUsed = listToMaybe . sortOn (negate . snd) . M.toList
    lastFours a =
      [ w | ("last4", v) <- M.findWithDefault [] a (jdeclaredaccounttags j)
      , w <- T.words (T.replace "," " " v), T.length w == 4, T.all isDigit w ]

-- | The document the reader gets: the photo, of this media type, and the
-- books' context; and whether to be thorough, when a quick reading of the
-- photo was not good enough.
receiptRequest :: ReceiptContext -> Bool -> Text -> ByteString -> Value
receiptRequest ReceiptContext{rcToday, rcCurrencies, rcCategories, rcPayees, rcCards} thorough mediatype image = object $
  ["thorough" .= True | thorough] ++
  [ "image" .= TE.decodeUtf8 (B64.encode image)
  , "media_type" .= mediatype
  , "today" .= T.pack (show rcToday)
  , "currencies" .= rcCurrencies
  , "categories" .= rcCategories
  , "payees" .=
      [ object $ ("name" .= payee) : category ++ catMaybes [("account" .=) <$> maccount]
      | (payee, mcategory, maccount) <- rcPayees
      , let category = case mcategory of
              Just (c, n, uses) -> ["category" .= c, "category_uses" .= n, "uses" .= uses]
              Nothing -> [] ]
  , "accounts" .= [object ["name" .= a, "last4" .= T.unwords digits] | (a, digits) <- rcCards]
  ]

-- | The fields of a reading which the add form can use. The reader may be
-- mistaken, or misled by what is printed on the receipt, so anything else
-- is dropped: fields unknown, empty (the reader is unsure) or malformed,
-- and names that are not the books'. An amount always comes with its
-- currency, if the books have any: the default one, unless the reader said.
-- A reader can also say that the reading was a quick one, with a true "quick".
checkReading :: ReceiptContext -> Value -> Object
checkReading ReceiptContext{rcToday, rcCurrencies, rcCategories, rcPayable} reading
  | "amount" `KM.member` valids, not ("currency" `KM.member` valids), defcurrency : _ <- rcCurrencies
  = KM.insert "currency" (String defcurrency) valids
  | otherwise = valids
  where
    valids = KM.fromList $
      [ (k, String v) | (k, valid) <- fields, Just (String v) <- [field k], valid v ] ++
      [ ("quick", Bool True) | field "quick" == Just (Bool True) ]
    field k = case reading of
      Object o -> KM.lookup k o
      _ -> Nothing
    fields =
      [ ("amount", \v -> isAmount v && currencyKnown)
      , ("currency", (`elem` rcCurrencies))
      , ("date", isPastDate)
      , ("payee", isShortLine)
      , ("category", (`elem` rcCategories))
      , ("account", (`elem` rcPayable))
      , ("note", isShortLine)
      ]
    -- an amount in a currency the form does not offer would be taken for
    -- one in its default currency
    currencyKnown = case field "currency" of
      Nothing -> True
      Just Null -> True
      Just (String c) -> T.null c || c `elem` rcCurrencies
      Just _ -> False
    -- digits, with one or two decimals or none, above zero, and of a sane length
    isAmount v = T.length v <= 12 && isDigits whole && (T.null rest || (isDigits decimals && T.length decimals <= 2)) && T.any (`elem` ['1'..'9']) v
      where
        (whole, rest) = T.breakOn "." v
        decimals = T.drop 1 rest
    isDigits t = not (T.null t) && T.all isDigit t
    -- an ISO date (the parser alone would take some other spellings), not
    -- later than tomorrow, which it may be already where the person is
    isPastDate v = T.length v == 10 && maybe False (<= addDays 1 rcToday) (parseTimeM False defaultTimeLocale "%Y-%m-%d" (T.unpack v))
    isShortLine v = not (T.null (T.strip v)) && T.length v <= 80 && not (T.any (\c -> isControl c || c `elem` ['\x2028', '\x2029']) v)

-- | Run the reader command, its arguments separated by spaces (there is no
-- shell), with this input, for at most this many seconds. Returns its
-- output, or why there is none: it could not be run, failed, or took too
-- long or said too much, and was stopped.
runReceiptReader :: String -> Int -> BL.ByteString -> IO (Either String BL.ByteString)
runReceiptReader cmd seconds input = case words cmd of
  [] -> return $ Left "the command is empty"
  prog : args ->
    either (\e -> Left $ show (e :: IOException)) id <$>
      -- (this terminates the process, if it is still running at the end)
      try (withCreateProcess (proc prog args){std_in = CreatePipe, std_out = CreatePipe} converse)
  where
    converse (Just hin) (Just hout) _ ph = do
      -- unbuffered, and written in one piece (see send), so that when time is
      -- up nothing is left to flush, which could block on a full pipe
      hSetBuffering hin NoBuffering
      -- written on the side, as the command may print before it has read it all
      result <- timeout (seconds * 1000000) $ withAsync (send hin) $ \_ -> do
        out <- BS.hGet hout (maxOutput + 1)
        if BS.length out > maxOutput
          then return $ Left "its answer is over 64 kB"
          else waitForProcess ph >>= \code -> return $ case code of
            ExitSuccess -> Right $ BL.fromStrict out
            ExitFailure n -> Left $ "exit code " ++ show n
      return $ fromMaybe (Left $ "no answer in " ++ show seconds ++ " seconds") result
    converse _ _ _ _ = return $ Left "no pipes to the command"  -- can't happen
    maxOutput = 64 * 1024
    -- a command need not read its input; small chunks would go through the
    -- handle's buffer, even an unbuffered handle's, so it is sent as one
    send hin = handle (\e -> const (return ()) (e :: IOException)) $ BS.hPut hin (BL.toStrict input) >> hClose hin
