{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Hledger.Web.Handler.ReceiptR
  ( postReceiptR
  ) where

import Control.Exception (bracket)
import Data.Aeson (decode, encode)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.IORef (IORef, atomicModifyIORef')
import Data.Text qualified as T
import Network.HTTP.Types.Status (Status, status400, status403, status404, status415, status502, status503)
import System.IO (hPutStrLn, stderr)

import Hledger.Web.Import
import Hledger.Web.Receipt (checkReading, receiptContext, receiptRequest, runReceiptReader)
import Hledger.Web.WebOptions (receiptReaderOn)

-- | Read a receipt's photo (or PDF), posted as the file "photo", with the
-- --receipt-reader command, and answer what the add form can use of it, as
-- JSON; or an error status, with a JSON object saying why. Nothing is saved.
-- With a "thorough" field the reader is asked to be that.
postReceiptR :: Handler Value
postReceiptR = do
  VD{opts, j, today, perms} <- getViewData
  cmd <- maybe (refuse status404 "no receipt reader") return $ receiptReaderOn opts
  -- (not with require and checkCsrfParamNamed, whose answers have another shape)
  unless (AddPermission `elem` perms) $ refuse status403 "not allowed to add"
  validtoken <- hasValidCsrfParamNamed defaultCsrfParamName
  unless validtoken $ refuse status403 "invalid token"
  photo <- maybe (refuse status400 "no photo") return =<< lookupFile "photo"
  image <- fileSourceByteString photo
  let declared = T.toLower $ T.strip $ T.takeWhile (/= ';') $ fileContentType photo
  mediatype <- maybe (refuse status415 "not a JPEG, PNG or WebP image, or a PDF") return $
    if declared `elem` ["image/jpeg", "image/png", "image/webp", "application/pdf"]
      then Just declared
      else sniffMediaType image
  thorough <- maybe False (not . T.null) <$> lookupPostParam "thorough"
  busy <- appReceiptBusy <$> getYesod
  let context = receiptContext j today
  result <- liftIO $ ifNotBusy busy $
    runReceiptReader cmd readerSeconds $ encode $ receiptRequest context thorough mediatype image
  case result of
    Nothing -> refuse status503 "busy"
    Just (Left err) -> unreadable err
    Just (Right out) -> case decode out of
      Just reading@(Object _) -> return $ Object $ checkReading context reading
      _ -> unreadable $ "its answer is not a JSON object (" ++ show (BL.length out) ++ " bytes)"
  where
    refuse :: Status -> Text -> Handler a
    refuse status msg = sendStatusJSON status $ object ["error" .= msg]
    unreadable err = do
      liftIO $ hPutStrLn stderr $ "hledger-web: the receipt reader failed: " ++ err
      refuse status502 "unreadable"

-- | The type of a file by its first bytes, if it is one the reader is sent.
-- Some phones' file pickers give a file no type, or a general one.
sniffMediaType :: ByteString -> Maybe Text
sniffMediaType bytes
  | "%PDF-" `BS.isPrefixOf` bytes = Just "application/pdf"
  | "\xFF\xD8\xFF" `BS.isPrefixOf` bytes = Just "image/jpeg"
  | "\x89PNG\r\n\x1A\n" `BS.isPrefixOf` bytes = Just "image/png"
  | "RIFF" `BS.isPrefixOf` bytes, "WEBP" `BS.isPrefixOf` BS.drop 8 bytes = Just "image/webp"
  | otherwise = Nothing

-- | How long the reader may take.
readerSeconds :: Int
readerSeconds = 30

-- | Do this unless two are being done already.
ifNotBusy :: IORef Int -> IO a -> IO (Maybe a)
ifNotBusy busy act = bracket enter leave $ \entered -> if entered then Just <$> act else return Nothing
  where
    enter = atomicModifyIORef' busy $ \n -> if n < 2 then (n + 1, True) else (n, False)
    leave entered = when entered $ atomicModifyIORef' busy $ \n -> (n - 1, ())
