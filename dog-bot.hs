{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Main where

import Control.Concurrent.TokenBucket (TokenBucket, newTokenBucket, tokenBucketWait)
import Control.Lens
  ( filtered,
    filteredBy,
    only,
    preview,
    to,
    universe,
    view,
    _Just,
  )
import Control.Lens.Operators ((<&>), (^.), (^..), (^?))
import Control.Lens.TH (makeClassy)
import Control.Logging (LogLevel (..), setLogLevel, setLogTimeFormat, withStderrLogging)
import Control.Logging qualified as Logging
import Control.Monad.Catch
  ( Handler (Handler),
    MonadCatch,
    MonadMask,
    SomeException,
    try,
  )
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader
  ( MonadReader,
    ReaderT (runReaderT),
  )
import Control.Retry (RetryAction (ConsultPolicy, ConsultPolicyOverrideDelay, DontRetry), fullJitterBackoff, limitRetries, recoveringDynamic)
import Data.Aeson (KeyValue ((.=)), ToJSON (toJSON), object)
import Data.Aeson qualified as Aeson
import Data.Aeson.Lens (key, _String)
import Data.Aeson.Types (Pair)
import Data.Char (isAlpha)
import Data.ByteString.Lazy qualified as BS
import Data.Foldable (for_)
import Data.List (find, partition)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Text.IO qualified as TIO
import Data.Text.Lazy qualified as Lazy
import Data.Text.Lazy.Encoding (decodeLatin1)
import Data.Traversable (for)
import Network.HTTP.Client
  ( HttpException (HttpExceptionRequest),
    HttpExceptionContent (..),
    responseHeaders,
    responseStatus,
  )
import Network.HTTP.Types.Status (Status (statusCode))
import Network.Wreq (responseBody)
import Network.Wreq qualified as Wreq
import Network.Wreq.Session qualified as Sess
import System.Directory (doesFileExist)
import System.Environment (getArgs, getEnv, lookupEnv, withArgs)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Text.Read (readMaybe)
import Text.Taggy.Lens
  ( Element,
    HasContent (contents),
    HasElement (element),
    attr,
    html,
    named,
  )
import Text.Taggy.DOM (Node (..))
import Text.Taggy.Lens qualified as Taggy
import Control.Monad (unless, void, when)

uri :: String
uri = "https://www.tiervermittlung.de/cgi-bin/haustier/db.cgi?db=hunde5&uid=default&ID=&Tierart=Hund&Rasse=&Groesse=&Geschlecht=weiblich&Alter-gt=3&Alter-lt=15.1&Zeitwert=Monate&Titel=&Name=&Staat=&Land=&PLZ=&PLZ-gt=&PLZ-lt=&Ort=&Grund=&Halter=&Notfall=&Chiffre=&keyword=&Date=&referer=&Nachricht=&E1=&E2=&E3=&E4=&E5=&E6=&E7=&E8=&E9=&E10=&mh=150&sb=0&so=descend&ww=&searchinput=&layout=&Bild=&video_only=&String_Rasse=&view_records=Suchen"

newtype Token = Token Text deriving (Show, Eq, Ord)

newtype ChatId = ChatId String deriving (Show, Eq, Ord)

data MyEnv = MyEnv
  { _envToken :: Token,
    _envChatId :: ChatId,
    _envTelegramBucket :: TokenBucket,
    _envTelegramSession :: Sess.Session,
    _envTiervermittlungSession :: Sess.Session,
    _envDryRun :: Bool
  }

makeClassy ''MyEnv

-- Listing ids grow with posting time (checked against the runs of 2026-12-03..07),
-- so the highest id sent so far is all the state needed to find new listings.
data Entry = Entry {entryId :: Int, entryLink :: Text} deriving (Show, Eq, Ord)

data Details = Details
  { detailsUri :: Text,
    detailsTitle :: Maybe Text,
    detailsPics :: [Text],
    detailsVideos :: [Video],
    detailsProfile :: Map Text Text,
    detailsAttributes :: Maybe Text
  }
  deriving (Show, Eq, Ord)

detailsRace :: Details -> Maybe Text
detailsRace = Map.lookup "Rasse" . detailsProfile

detailsAge :: Details -> Maybe Text
detailsAge = Map.lookup "Alter" . detailsProfile

data Video = YoutubeVideo Text | DirectVideo Text deriving (Show, Eq, Ord)

telegramSendMessage :: (MonadIO m, MonadReader e m, HasMyEnv e, MonadMask m) => ChatId -> Text -> m ()
telegramSendMessage (ChatId chatId) text = do
  dryRun <- view envDryRun
  if dryRun
    then liftIO . Logging.loggingLogger LevelInfo "dogbot.telegram.dryrun" . Text.unpack $ "Would send message: " <> text
    else withRetry . withToken $ do
      s <- view envTelegramSession
      theUri <- buildTelegramUri "sendMessage"
      liftIO $
        void $
          Sess.post
            s
            theUri
            (toJSON (object ["chat_id" .= chatId, "text" .= text, "parse_mode" .= ("HTML" :: Text), "disable_notification" .= True]))

telegramSendMediaGroup :: (MonadIO m, MonadReader e m, HasMyEnv e, MonadMask m) => [Wreq.Part] -> m ()
telegramSendMediaGroup parts = do
  dryRun <- view envDryRun
  if dryRun
    then liftIO $ Logging.loggingLogger LevelInfo "dogbot.telegram.dryrun" $ "Would send media group with " <> show (length parts) <> " parts"
    else withRetry . withToken $ do
      s <- view envTelegramSession
      theUri <- buildTelegramUri "sendMediaGroup"
      liftIO $ void $ Sess.post s theUri parts

buildTelegramUri :: (MonadReader e m, HasMyEnv e) => String -> m String
buildTelegramUri op = do
  Token token <- view envToken
  pure $ "https://api.telegram.org/bot" <> Text.unpack token <> "/" <> op

sendPics :: (MonadMask m, MonadIO m, MonadReader e m, HasMyEnv e) => Details -> m ()
sendPics d =
  unless (null (detailsPics d)) $
    withSystemTempDirectory "tiervermittlung-photos" $ \tmpDir -> do
      ChatId chatId <- view envChatId
      liftIO . Logging.loggingLogger LevelInfo "dogbot.telegram.sendPics" . Text.unpack $ "Sending pictures for " <> detailsUri d
      picParts <- for (detailsPics d) $ \pic -> do
        let name = mediaName pic
            fp = tmpDir </> Text.unpack name
        dl <- downloadImage (Text.unpack pic)
        _ <- liftIO $ BS.writeFile (tmpDir </> Text.unpack name) dl
        pure $ Wreq.partFile name fp
      let mediaJson =
            toJSON $
              map
                ( ( \n ->
                      object
                        ( [ "type" .= ("photo" :: String),
                            "media" .= ("attach://" <> n)
                          ]
                            ++ captionParts d
                        )
                  )
                    . mediaName
                )
                (detailsPics d)
          parts =
            [ Wreq.partString "chat_id" chatId,
              Wreq.partText "disable_notification" "true",
              Wreq.partLBS "media" (Aeson.encode mediaJson)
            ]
              ++ picParts
      liftIO $ do
        Logging.loggingLogger LevelDebug "dogbot.telegram.pics" (Text.unpack (decodeUtf8 (BS.toStrict (Aeson.encode mediaJson))))
        Logging.loggingLogger LevelDebug "dogbot.telegram.pics" ("Number of parts: " <> show (length parts))
      telegramSendMediaGroup parts

sendVideos :: (MonadMask m, MonadIO m, MonadReader e m, HasMyEnv e) => Details -> m ()
sendVideos d = do
  ChatId chatId <- view envChatId
  let (directVideos, youtubeVideos) =
        partition
          ( \case
              YoutubeVideo _ -> False
              DirectVideo _ -> True
          )
          (detailsVideos d)
  for_ youtubeVideos $ \case
    YoutubeVideo theUri -> do
      telegramSendMessage (ChatId chatId) (maybe "" (\t -> escapeHtml t <> ": ") (detailsTitle d) <> escapeHtml theUri)
    DirectVideo _ -> pure ()

  unless (null directVideos) $ do
    withSystemTempDirectory "tiervermittlung-videos" $ \tmpDir -> do
      liftIO . Logging.loggingLogger LevelInfo "dogbot.telegram.sendVideos" . Text.unpack $ "Sending videos for " <> detailsUri d <> "\n"
      let videoNames =
            concatMap
              ( \case
                  YoutubeVideo _ -> []
                  DirectVideo u -> [mediaName u]
              )
              (detailsVideos d)
      videoParts <- for directVideos $ \video -> do
        case video of
          YoutubeVideo videoUri -> do
            let name = mediaName videoUri
            pure $ Wreq.partText name videoUri
          DirectVideo videoUri -> do
            let name = mediaName videoUri
                fp = tmpDir </> Text.unpack name
            dl <- downloadImage (Text.unpack videoUri)
            _ <- liftIO $ BS.writeFile (tmpDir </> Text.unpack name) dl
            pure $ Wreq.partFile name fp
      let mediaJson =
            toJSON $
              map
                ( ( \n ->
                      object
                        ( [ "type" .= ("video" :: String),
                            "media" .= ("attach://" <> n)
                          ]
                            ++ captionParts d
                        )
                  )
                    . mediaName
                )
                videoNames
          parts =
            [ Wreq.partString "chat_id" chatId,
              Wreq.partText "disable_notification" "true",
              Wreq.partLBS "media" (Aeson.encode mediaJson)
            ]
              ++ videoParts
      liftIO $ Logging.loggingLogger LevelDebug "dogbot.telegram.videos" (Text.unpack (decodeUtf8 (BS.toStrict (Aeson.encode mediaJson))))
      telegramSendMediaGroup parts

checkDetail :: Details -> Bool
checkDetail d = maybe True (not . (\t -> any (`Text.isInfixOf` t) forbiddenKeywords) . Text.toLower) $ detailsRace d
  where
    forbiddenKeywords = ["englisch setter", "bracke", "brake", "malteser", "dackel"]

sendLink :: (MonadReader e m, MonadIO m, HasMyEnv e, MonadMask m) => Details -> m ()
sendLink d = do
  liftIO . Logging.loggingLogger LevelInfo "dogbot.telegram.sendLink" . Text.unpack $ "Sending link for " <> detailsUri d <> "\n"
  chatId <- view envChatId
  telegramSendMessage chatId (linkMessage d)

-- Telegram is sent HTML-parsed messages, so any interpolated site content
-- must be escaped. Order matters: `&` first, or it re-escapes the others.
escapeHtml :: Text -> Text
escapeHtml =
  Text.replace ">" "&gt;"
    . Text.replace "<" "&lt;"
    . Text.replace "&" "&amp;"

-- The site pads some values with runs of whitespace ("Mischling  (Mischling)").
normalizeWs :: Text -> Text
normalizeWs = Text.unwords . Text.words

dogSize :: Details -> Maybe Text
dogSize = fmap (Text.replace " bis " "–" . normalizeWs) . Map.lookup "Größe" . detailsProfile

-- Bold, HTML-escaped title used as the caption of a media group's first item.
captionParts :: Details -> [Pair]
captionParts d =
  case detailsTitle d of
    Nothing -> []
    Just t ->
      [ "caption" .= ("🐕 <b>" <> escapeHtml (normalizeWs t) <> "</b>"),
        "parse_mode" .= ("HTML" :: Text)
      ]

linkMessage :: Details -> Text
linkMessage d =
  Text.intercalate "\n" $
    catMaybes
      [ (\t -> "🐕 <b>" <> escapeHtml (normalizeWs t) <> "</b>") <$> detailsTitle d,
        ("🐾 " <>) . escapeHtml <$> prof "Rasse",
        ageSizeLine,
        locationLine,
        ("✨ " <>) . escapeHtml <$> (normalizeWs <$> detailsAttributes d),
        Just (escapeHtml (detailsUri d))
      ]
  where
    prof k = normalizeWs <$> Map.lookup k (detailsProfile d)
    ageSizeLine =
      case catMaybes
        [ ("🎂 " <>) . escapeHtml <$> prof "Alter",
          ("📏 " <>) . escapeHtml <$> dogSize d
        ] of
        [] -> Nothing
        parts -> Just (Text.intercalate "  •  " parts)
    locationLine =
      case catMaybes [prof "Aufenthalt", prof "PLZ/Ort", prof "Land"] of
        [] -> Nothing
        parts -> Just ("📍 " <> escapeHtml (Text.intercalate ", " parts))

main :: IO ()
main =
  getArgs >>= \case
    ("test" : rest) -> withArgs rest runTests
    _ -> runBot

runBot :: IO ()
runBot = runStack loadAndProcessEntries

runStack :: ReaderT MyEnv IO a -> IO a
runStack act = withStderrLogging $ do
  setLogTimeFormat "%c"
  dryRun <- maybe False (not . null) <$> lookupEnv "DRY_RUN"
  -- In dry-run mode nothing is sent to Telegram, so credentials are optional
  let requiredEnv name = if dryRun then fromMaybe "" <$> lookupEnv name else getEnv name
  token <- requiredEnv "TELEGRAM_BOT_TOKEN"
  chatId <- requiredEnv "TELEGRAM_CHAT_ID"
  bucket <- newTokenBucket
  s1 <- Sess.newAPISession
  s2 <- Sess.newAPISession
  let theEnv = MyEnv (Token (Text.pack token)) (ChatId chatId) bucket s1 s2 dryRun
  runReaderT act theEnv

loadAndProcessEntries :: (MonadReader e m, MonadIO m, MonadMask m, HasMyEnv e) => m ()
loadAndProcessEntries =
  liftIO readLastId >>= \case
    Nothing -> do
      newest <- maximum . map entryId <$> loadEntries 1
      saveLastId newest
      liftIO . Logging.loggingLogger LevelInfo "dogbot" $ "No " <> stateFile <> " yet: starting after the newest listing id=" <> show newest <> ", nothing sent"
    Just lastId -> do
      es <- loadNewEntries lastId
      liftIO . Logging.loggingLogger LevelInfo "dogbot" $ "Processing " <> show (length es) <> " entries newer than id=" <> show lastId
      chatId <- view envChatId
      unless (null es) $
        telegramSendMessage chatId $ "🐶 <b>" <> Text.pack (show (length es)) <> " neue Anzeigen</b>"
      oks <- for ([1 ..] `zip` es) $ \(i, e) -> processEntry i e <* saveLastId (entryId e)
      let failed = length (filter not oks)
      -- Entries are not retried once passed, so make the run fail visibly instead.
      when (failed > 0) . liftIO . ioError . userError $ show failed <> " of " <> show (length es) <> " entries failed, see the log"

processEntry :: (MonadIO m, MonadMask m, MonadReader e m, HasMyEnv e) => Int -> Entry -> m Bool
processEntry i (Entry _ eLink) = do
  liftIO . Logging.loggingLogger LevelInfo "dogbot" $ "Processing link " <> show i <> ": " <> Text.unpack eLink
  ok <- attempt ("process entry with link " <> eLink) $ do
    d <- loadDetailsAndExtract eLink
    -- Every listing has a profile; none parsed means the detail page layout changed.
    when (Map.null (detailsProfile d)) . liftIO . ioError . userError $ "No profile found on detail page " <> Text.unpack eLink
    if checkDetail d
      then sendEntry d
      else liftIO . Logging.loggingLogger LevelDebug "dogbot" $ "Skipping details: " <> show d
  when ok . liftIO . Logging.loggingLogger LevelInfo "dogbot" . Text.unpack $ "Finished processing entry: " <> eLink
  pure ok

-- A failed album must not keep the other album or the link from going out,
-- but the entry still counts as failed.
sendEntry :: (MonadIO m, MonadMask m, MonadReader e m, HasMyEnv e) => Details -> m ()
sendEntry d = do
  liftIO . Logging.loggingLogger LevelInfo "dogbot" $ "Loaded detail: " <> show d
  picsOk <- attempt ("send pictures for " <> detailsUri d) (sendPics d)
  videosOk <- attempt ("send videos for " <> detailsUri d) (unless (null (detailsVideos d)) (sendVideos d))
  sendLink d
  unless (picsOk && videosOk) . liftIO . ioError $ userError "Sending media failed"

-- Logs a failure instead of propagating it. Telegram exceptions embed the bot
-- token in the request URL, hence the redaction.
attempt :: forall m e. (MonadIO m, MonadCatch m, MonadReader e m, HasMyEnv e) => Text -> m () -> m Bool
attempt what act =
  try @m @SomeException act >>= \case
    Right () -> pure True
    Left err -> do
      token <- view envToken
      liftIO . Logging.loggingLogger LevelError "dogbot" . Text.unpack . redactToken token $ "Failed to " <> what <> ": " <> Text.pack (show err)
      pure False

-- Committed back to the repo by the workflow after each run.
stateFile :: FilePath
stateFile = "last-id.txt"

readLastId :: IO (Maybe Int)
readLastId = do
  exists <- doesFileExist stateFile
  if not exists
    then pure Nothing
    else do
      content <- TIO.readFile stateFile
      maybe (ioError (userError ("Cannot parse " <> stateFile <> ": " <> show content))) (pure . Just) (readMaybe (Text.unpack (Text.strip content)))

-- Dry runs leave the state alone so they can be repeated.
saveLastId :: (MonadIO m, MonadReader e m, HasMyEnv e) => Int -> m ()
saveLastId i = do
  dryRun <- view envDryRun
  unless dryRun . liftIO $ writeFile stateFile (show i <> "\n")

-- 100 listings per page; the cap bounds a backlog after a long outage.
maxPages :: Int
maxPages = 5

loadNewEntries :: (MonadIO m, MonadMask m, MonadReader e m, HasMyEnv e) => Int -> m [Entry]
loadNewEntries lastId = go 1 []
  where
    go page acc = do
      es <- loadEntries page
      let acc' = acc ++ es
      if any ((> lastId) . entryId) es && page < maxPages
        then go (page + 1) acc'
        else do
          when (page == maxPages) . liftIO . Logging.loggingLogger LevelWarn "dogbot" $ "Stopped at page " <> show maxPages <> ", older new listings are skipped"
          pure (newEntries lastId acc')

-- Oldest first, so a run that dies midway resumes where it stopped.
-- Pages overlap by a listing, hence the dedupe.
newEntries :: Int -> [Entry] -> [Entry]
newEntries lastId = Map.elems . Map.fromList . map (\e -> (entryId e, e)) . filter ((> lastId) . entryId)

searchUri :: Int -> String
searchUri page = uri <> "&nh=" <> show page

loadEntries :: (MonadIO m, MonadMask m, MonadReader e m, HasMyEnv e) => Int -> m [Entry]
loadEntries page = do
  s <- view envTiervermittlungSession
  liftIO . Logging.loggingLogger LevelDebug "dogbot" $ "Loading entries, page " <> show page
  r <- withRetry (liftIO $ Sess.get s (searchUri page))
  let es = extractEntries (decodeLatin1 (r ^. responseBody))
  -- The first page always has listings; none means the search page layout changed.
  when (page == 1 && null es) . liftIO . ioError $ userError "No listings found on the search page"
  pure es

extractEntries :: Lazy.Text -> [Entry]
extractEntries body =
  mapMaybe toEntry $ body ^.. html . to universe . traverse . element . named (only "div") . filtered (hasClass "card")
  where
    toEntry e =
      Entry
        <$> (e ^? attr "id" . _Just >>= readMaybe . Text.unpack)
        <*> (e ^? to universe . traverse . named (only "a") . attr "href" . _Just)

loadDetailsAndExtract :: (MonadIO m, MonadMask m, MonadReader e m, HasMyEnv e) => Text -> m Details
loadDetailsAndExtract detailUri = do
  s <- view envTiervermittlungSession
  body <- withRetry (liftIO $ Sess.get s (Text.unpack detailUri) <&> view responseBody <&> decodeLatin1)
  pure $ extractDetails detailUri body

extractDetails :: Text -> Lazy.Text -> Details
extractDetails detailUri body = Details detailUri (extractTitle body) (extractPics body) (extractVideos body) (extractProfileAttrs body) (extractAttributes body)

-- #daten is a flat run of "<b>Key:</b> value<br>" pairs. taggy nests everything after a
-- bare <br> inside it (up to the end of the page), so close them first.
extractProfileAttrs :: Lazy.Text -> Map Text Text
extractProfileAttrs body =
  Map.fromList . pairs $ Lazy.replace "<br>" "<br/>" body ^.. html . to universe . traverse . element . filteredBy (matchId "daten") . Taggy.children . traverse
  where
    isKey = \case
      NodeElement e -> e ^. Taggy.name == "b"
      NodeContent _ -> False
    pairs = \case
      NodeElement b : rest | isKey (NodeElement b) ->
        let (valueNodes, rest') = break isKey rest
            k = renameKey . Text.dropWhileEnd (== ':') . Text.strip . Text.concat $ b ^.. contents
            v = normalizeWs (Text.concat (map nodeText valueNodes))
         in [(k, v) | not (Text.null v)] ++ pairs rest'
      _ : rest -> pairs rest
      [] -> []
    -- PLZ/Ort's value is wrapped in a maps link.
    nodeText = \case
      NodeContent t -> t
      NodeElement e -> Text.concat (e ^.. to universe . traverse . contents)
    -- checkDetail and linkMessage predate the site's 2026-12 rename.
    renameKey = \case
      "Rasse/Gattung" -> "Rasse"
      k -> k

extractAttributes :: Lazy.Text -> Maybe Text
extractAttributes body =
  case body ^.. html . to universe . traverse . element . filtered (hasClass "dk-eig") . contents of
    [] -> Nothing
    -- Each chip is prefixed with a check mark ("✓ kinderlieb").
    chips -> Just (Text.intercalate ", " (map (Text.strip . Text.dropWhile (not . isAlpha)) chips))

extractTitle :: Lazy.Text -> Maybe Text
extractTitle = fmap Text.strip . preview (html . to universe . traverse . element . filteredBy (matchClass "Daten_Item_H1") . contents)

-- Gallery links: pictures carry no rel, videos rel="video" (mp4) or rel="youtube".
swipeboxLinks :: Lazy.Text -> [(Maybe Text, Text)]
swipeboxLinks body =
  [ (Text.strip <$> e ^. attr "rel", h)
    | e <- body ^.. html . to universe . traverse . element . named (only "a") . filtered (hasClass "swipebox"),
      Just h <- [e ^. attr "href"]
  ]

extractPics :: Lazy.Text -> [Text]
extractPics body = [h | (Nothing, h) <- swipeboxLinks body]

extractVideos :: Lazy.Text -> [Video]
extractVideos = mapMaybe toVideo . swipeboxLinks
  where
    toVideo = \case
      (Just "video", h) -> Just (DirectVideo h)
      -- youtube.com links get a preview in Telegram, the nocookie domain does not.
      (Just "youtube", h) -> Just (YoutubeVideo (Text.replace "youtube-nocookie.com" "youtube.com" h))
      _ -> Nothing

hasClass :: Text -> Element -> Bool
hasClass c e = maybe False ((c `elem`) . Text.words) (e ^. attr "class")

matchAttr :: (Applicative f) => Text -> Text -> (() -> f ()) -> Element -> f Element
matchAttr attrName given = attr attrName . _Just . only given

matchId :: (Applicative f) => Text -> (() -> f ()) -> Element -> f Element
matchId = matchAttr "id"

matchClass :: (Applicative f) => Text -> (() -> f ()) -> Element -> f Element
matchClass = matchAttr "class"

mediaName :: Text -> Text
mediaName = Text.takeWhileEnd (/= '/')

downloadImage :: forall m e. (MonadMask m, MonadIO m, MonadReader e m, HasMyEnv e) => String -> m BS.ByteString
downloadImage theUri = do
  liftIO $ Logging.loggingLogger LevelDebug "dogbot.download" $ "Downloading: " <> theUri
  s <- view envTiervermittlungSession
  withRetry (liftIO $ Sess.get s theUri <&> view responseBody)

withRetry :: (MonadIO m, MonadMask m, MonadReader e m, HasMyEnv e) => m a -> m a
withRetry action = do
  token <- view envToken
  recoveringDynamic (fullJitterBackoff (round @Double 1e6) <> limitRetries 5) [const $ Handler (retryStatusException token)] $ const action

-- Telegram HTTP exceptions embed the full request URL, whose path contains
-- the bot token; anything derived from them must be redacted before logging.
redactToken :: Token -> Text -> Text
redactToken (Token token)
  | Text.null token = id
  | otherwise = Text.replace token "<redacted>"

retryStatusException :: (MonadIO m) => Token -> HttpException -> m RetryAction
retryStatusException _ (HttpExceptionRequest _ (StatusCodeException r rBody)) = do
  let s = statusCode (responseStatus r)
      body = decodeUtf8 rBody
      retryAfterFromHeader = (>>= readMaybe @Int) $ fmap (Text.unpack . decodeUtf8 . snd) $ find (\(k, _) -> k == "retry-after") $ responseHeaders r
      consultPolicy = maybe ConsultPolicy (\delay -> ConsultPolicyOverrideDelay (delay * 1000 * 1000)) retryAfterFromHeader
      description = body ^? key "description" . _String
      shouldRetry = s `elem` codesToRetry || s >= 500 || maybe False (`elem` descriptionsToRetry) description
  liftIO $ Logging.loggingLogger LevelDebug "dogbot.retry.http" $ "Response body: " <> body
  liftIO $ Logging.loggingLogger LevelDebug "dogbot.retry.http" $ "Response headers: " <> show (responseHeaders r)
  if shouldRetry
    then do
      liftIO $ Logging.loggingLogger LevelDebug "dogbot.retry.http" $ "Retrying after status " <> show s <> " with policy " <> show consultPolicy
      pure consultPolicy
    else do
      liftIO $ Logging.loggingLogger LevelDebug "dogbot.retry.http" $ "NOT retrying after status " <> show s
      pure DontRetry
  where
    codesToRetry =
      [ 429
      ]
    descriptionsToRetry =
      [ "Bad Request: group send failed"
      ]
retryStatusException token (HttpExceptionRequest _ content)
  | transientNetworkError content = do
      liftIO . Logging.loggingLogger LevelDebug "dogbot.retry.http" . Text.unpack . redactToken token $ "Retrying transient network error: " <> Text.pack (show content)
      pure ConsultPolicy
retryStatusException token e = do
  liftIO . Logging.loggingLogger LevelDebug "dogbot.retry.http" . Text.unpack . redactToken token $ "Not retrying unknown exception: " <> Text.pack (show e)
  pure DontRetry

transientNetworkError :: HttpExceptionContent -> Bool
transientNetworkError = \case
  ResponseTimeout -> True
  ConnectionTimeout -> True
  ConnectionFailure _ -> True
  ConnectionClosed -> True
  _ -> False

withToken :: (MonadIO m, MonadReader e m, HasMyEnv e) => m a -> m a
withToken action = do
  bucket <- view envTelegramBucket
  liftIO $ tokenBucketWait bucket burstSize inverseRate
  action
  where
    burstSize = 1
    inverseRate = round @Double 5e6

-- Tests

-- Logging calls error outside withStderrLogging; errors only, to keep the test output readable.
runTests :: IO ()
runTests = withStderrLogging $ setLogLevel LevelError >> defaultMain tests

tests :: TestTree
tests = testGroup "Tests" [unitTests]

unitTests :: TestTree
unitTests =
  testGroup
    "Unit tests"
    [ testCase "Parse search result cards" $ do
        entries <- extractEntries <$> fixture "search.html"
        length entries @?= 100
        take 2 entries
          @?= [ Entry 2985433 "https://www.tiervermittlung.de/details.pl?IDin=2985433",
                Entry 2952437 "https://www.tiervermittlung.de/details.pl?IDin=2952437"
              ],
      testCase "New entries are newer than the last id, deduplicated, oldest first" $ do
        let e i = Entry i (Text.pack (show i))
        newEntries 10 [e 30, e 5, e 20, e 10, e 20, e 11] @?= [e 11, e 20, e 30]
        newEntries 30 [e 30, e 5] @?= [],
      testCase "Parse entry with direct video" $ do
        d <- extractDetails "u" <$> fixture "detail-video-direct.html"
        detailsTitle d @?= Just "🩷𝗠𝗔𝗥𝗜𝗘 🩷"
        detailsPics d
          @?= [ "https://www.tiervermittlung.de/cgi-bin/haustier/items/2985433/pics/j2985433.pic",
                "https://www.tiervermittlung.de/cgi-bin/haustier/items/2985433/pics/j2985433-1.pic",
                "https://www.tiervermittlung.de/cgi-bin/haustier/items/2985433/pics/j2985433-2.pic"
              ]
        detailsVideos d @?= [DirectVideo "https://www.tiervermittlung.de/cgi-bin/haustier/items/2985433/video/2985433.mp4"]
        detailsRace d @?= Just "Mischling (Mischling)"
        detailsAge d @?= Just "8 Monate"
        dogSize d @?= Just "30–50 cm",
      testCase "Parse entry with youtube video" $ do
        d <- extractDetails "u" <$> fixture "detail-video-youtube.html"
        length (detailsPics d) @?= 5
        detailsVideos d @?= [YoutubeVideo "https://www.youtube.com/watch?v=PZ_E08MAFEM&hl=de&fs=1&autoplay=0&rel=0"]
        detailsAge d @?= Just "5 Monate (geb. 01.07.2026)",
      testCase "Parse entry without video into a full link card" $ do
        d <- extractDetails "https://www.tiervermittlung.de/details.pl?IDin=2952437" <$> fixture "detail-plz.html"
        length (detailsPics d) @?= 5
        detailsVideos d @?= []
        Map.keys (detailsProfile d) @?= ["Alter", "Aufenthalt", "Bundesland", "Geschlecht", "Größe", "Land", "Name", "PLZ/Ort", "Rasse", "Tierart"]
        linkMessage d
          @?= "🐕 <b>Abeja - verspielte Junghündin</b>\n🐾 Rhodesian-Ridgeback-Mix\n🎂 10 Monate  •  📏 über 50 cm\n📍 Tierheim, 35102 Lohra-Reimershausen, Deutschland\n✨ kinderlieb, für Familien geeignet, für Senioren geeignet, für Hundeanfänger geeignet, für behinderte Menschen geeignet, verträglich mit Rüden, verträglich mit Hündinnen, verträglich mit Katzen\nhttps://www.tiervermittlung.de/details.pl?IDin=2952437",
      testCase "Extract picture base name" $ do
        mediaName "https://www.tiervermittlung.de/cgi-bin/haustier/items/1492551/pics/j1492551-2.pic" @?= "j1492551-2.pic",
      testCase "Link message includes profile fields" $ do
        let d = Details "https://example.com/dog" (Just "Bella") [] [] (Map.fromList [("Rasse", "Mischling"), ("Alter", "5 Monate"), ("Land", "Deutschland")]) Nothing
        linkMessage d @?= "🐕 <b>Bella</b>\n🐾 Mischling\n🎂 5 Monate\n📍 Deutschland\nhttps://example.com/dog",
      testCase "Link message escapes HTML-significant characters" $ do
        let d = Details "https://example.com/d?a=1&b=2" (Just "Tom & Jerry") [] [] Map.empty Nothing
        linkMessage d @?= "🐕 <b>Tom &amp; Jerry</b>\nhttps://example.com/d?a=1&amp;b=2",
      testCase "Link message without title or profile is just the link" $ do
        linkMessage (Details "some-uri" Nothing [] [] Map.empty Nothing) @?= "some-uri",
      testCase "escapeHtml replaces &, <, > without double-escaping" $ do
        escapeHtml "a & b < c > d" @?= "a &amp; b &lt; c &gt; d",
      testCase "dogSize shortens the Größe field" $ do
        dogSize (Details "u" Nothing [] [] (Map.fromList [("Größe", "30 bis 50 cm")]) Nothing) @?= Just "30–50 cm"
        dogSize (Details "u" Nothing [] [] (Map.fromList [("Größe", "über 50 cm")]) Nothing) @?= Just "über 50 cm"
        dogSize (Details "u" Nothing [] [] Map.empty Nothing) @?= Nothing,
      testCase "Redact token from log messages" $ do
        redactToken (Token "123:abc") "https://api.telegram.org/bot123:abc/sendMessage" @?= "https://api.telegram.org/bot<redacted>/sendMessage"
        redactToken (Token "") "unchanged" @?= "unchanged",
      testCase "attempt reports success and failure without throwing" $ do
        env <- testEnv
        ok <- runReaderT (attempt "succeed" (pure ())) env
        failed <- runReaderT (attempt "fail" (liftIO (ioError (userError "boom")))) env
        (ok, failed) @?= (True, False),
      testCase "A failed album still sends the link but fails the entry" $ do
        env <- testEnv
        -- An invalid URL fails at once; a reachable-but-failing one would wait out the retries.
        let d = Details "u" (Just "Bella") ["not a url"] [DirectVideo "not a url either"] (Map.fromList [("Rasse", "Mischling")]) Nothing
        r <- try @IO @SomeException (runReaderT (sendEntry d) env)
        either show (const "no error") r @?= "user error (Sending media failed)",
      testCase "Allow details without race" $ do
        let d = Details "some-uri" Nothing [] [] Map.empty Nothing
        checkDetail d @?= True,
      testCase "Filter out some details based on race" $ do
        checkDetail (Details "some-uri" Nothing [] [] (Map.fromList [("Rasse", "Mischling Bracke")]) Nothing) @?= False
        checkDetail (Details "some-uri" Nothing [] [] (Map.fromList [("Rasse", "Ein dackel-hund")]) Nothing) @?= False
    ]

-- Fixtures are raw site responses, which are Latin-1.
fixture :: FilePath -> IO Lazy.Text
fixture f = decodeLatin1 <$> BS.readFile ("fixtures" </> f)

-- Dry run, so nothing reaches Telegram.
testEnv :: IO MyEnv
testEnv = MyEnv (Token "123:abc") (ChatId "chat") <$> newTokenBucket <*> Sess.newAPISession <*> Sess.newAPISession <*> pure True
