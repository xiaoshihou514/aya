{- | 公开信息检索：必应新闻（RSS 接口，不需要密钥）、维基百科与维基共享资源（MediaWiki 接口）。

深度报道用它查背景与各方报道。必应新闻的链接是跳转地址，这里取出其中的原文地址；
维基百科的条目用接口取纯文本，简体中文按 @zh-cn@ 转换。深度报告的视频从维基共享资源找照片。
-}
module Aya.Search (
  Hit (..),
  CommonsFile (..),
  CommonsVideo (..),
  searchNews,
  searchWikipedia,
  searchCommons,
  searchCommonsVideos,
  readWikipedia,
  wikipediaPage,
  hostOf,
) where

import Aya.Feed (cleanText, elementText, htmlToText)
import Aya.Http (Http, fetchApi, fetchText)
import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import System.IO.Unsafe (unsafePerformIO)
import Data.Aeson (Value (..), eitherDecodeStrict, withObject, (.:), (.:?))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither)
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.URI (escapeURIString, isUnreserved, unEscapeString)
import Text.HTML.TagSoup

-- | 一条检索结果。
data Hit = Hit
  { title :: Text
  , url :: Text
  , media :: Text
  , snippet :: Text
  , published :: Text
  }
  deriving stock (Show)

encode :: Text -> Text
encode = T.pack . escapeURIString isUnreserved . T.unpack . TE.decodeUtf8Lenient . TE.encodeUtf8

-- | 必应新闻。@market@ 例如 @zh-CN@、@en-US@。
searchNews :: Http -> Text -> Text -> IO (Either Text [Hit])
searchNews http market query = do
  page <- fetchText http ("https://www.bing.com/news/search?format=rss&count=20&mkt=" <> market <> "&q=" <> encode query)
  pure (fmap parse page)
 where
  parse body = mapMaybe hit (partitions (isTagOpenName "item") (parseTags body))
  hit tags = do
    let link = elementText "link" tags
    target <- original link
    pure
      Hit
        { title = cleanText (elementText "title" tags)
        , url = target
        , media = cleanText (elementText "News:Source" tags)
        , snippet = T.take 240 (htmlToText (elementText "description" tags))
        , published = cleanText (elementText "pubDate" tags)
        }
  -- 跳转地址形如 …/apiclick.aspx?…&url=https%3a%2f%2f…&c=…
  original link = case T.breakOn "url=" link of
    (_, rest)
      | not (T.null rest) ->
          let encoded = T.takeWhile (/= '&') (T.drop 4 (T.replace "&amp;" "&" rest))
           in Just (T.pack (unEscapeString (T.unpack encoded)))
    _ | "http" `T.isPrefixOf` link -> Just link
    _ -> Nothing

-- | 维基百科全文检索，返回条目名、地址与摘要。
searchWikipedia :: Http -> Text -> Text -> IO (Either Text [Hit])
searchWikipedia http lang query = do
  body <- fetchApi http (api lang <> "action=query&list=search&format=json&srlimit=8&srsearch=" <> encode query)
  pure do
    text <- body
    value <- either (Left . T.pack) Right (eitherDecodeStrict (TE.encodeUtf8 text))
    either (Left . T.pack) Right (parseEither results value)
 where
  results = withObject "search" \o -> do
    query' <- o .: "query"
    entries <- query' .: "search"
    traverse entry (toList (entries :: [Value]))
  entry = withObject "entry" \o -> do
    title <- o .: "title"
    snippet <- o .:? "snippet"
    pure
      Hit
        { title
        , url = "https://" <> lang <> ".wikipedia.org/wiki/" <> encode (T.replace " " "_" title)
        , media = "维基百科"
        , snippet = htmlToText (fromMaybe "" snippet)
        , published = ""
        }

-- | 维基百科条目的地址拆成语种与条目名。
wikipediaPage :: Text -> Maybe (Text, Text)
wikipediaPage address = do
  rest <- T.stripPrefix "https://" address
  let (host, path) = T.breakOn "/" rest
  lang <- T.stripSuffix ".wikipedia.org" (T.replace ".m.wikipedia.org" ".wikipedia.org" host)
  title <- T.stripPrefix "/wiki/" path
  pure (lang, T.replace "_" " " (T.pack (unEscapeString (T.unpack (T.takeWhile (/= '#') title)))))

-- | 维基百科条目的纯文本，最多 @limit@ 个字符。
readWikipedia :: Http -> Int -> Text -> Text -> IO (Either Text Text)
readWikipedia http limit lang title = do
  body <- fetchApi http (api lang <> "action=query&prop=extracts&explaintext=1&redirects=1&format=json&titles=" <> encode title)
  pure do
    text <- body
    value <- either (Left . T.pack) Right (eitherDecodeStrict (TE.encodeUtf8 text))
    extract <- either (Left . T.pack) Right (parseEither extracts value)
    if T.null (T.strip extract) then Left "条目不存在或没有正文" else Right (T.take limit extract)
 where
  extracts = withObject "extracts" \o -> do
    query' <- o .: "query"
    pages <- query' .: "pages"
    case KeyMap.elems pages of
      Object page : _ -> fromMaybe "" <$> page .:? "extract"
      _ -> pure ""

-- | 维基共享资源上的一个图片文件：文件页地址、原图尺寸、作者、许可与文件说明。
data CommonsFile = CommonsFile
  { title :: Text
  , page :: Text
  , width :: Int
  , height :: Int
  , artist :: Text
  , license :: Text
  , description :: Text
  }
  deriving stock (Show)

{- | 在维基共享资源里检索照片（只要位图，不要 SVG），按相关度排，最多 @limit@ 个。
地图、旗帜、徽章、示意图一律不要：地图要按中国大陆的标准审过才能用（见视频的地图规定），
旗帜与徽章不是新闻照片。台湾当局机构发布或拍摄其官方场面的照片也不要（文件名、说明或作者里有
“中華民國”“總統府”等，见 'rocOfficial'）：按“中国外交部记者会”检索，排在前面的常是这类照片。
许可是共享资源的自由许可，作者与许可随图署名。
-}
searchCommons :: Http -> Int -> Text -> IO (Either Text [CommonsFile])
searchCommons http limit query = attempt (1 :: Int)
 where
  -- 共享资源的检索按来源地址限制并发，同时来的请求多了会答“too busy”（这时没有 query 字段，不能当成
  -- 没检索到）：全程序的检索排队一个一个来，还忙就等一会儿再试（见 'commonsBackoff'）。
  attempt n = do
    body <-
      withMVar commonsLock \_ -> (<* threadDelay 800000) $ fetchApi
        http
        ( "https://commons.wikimedia.org/w/api.php?action=query&format=json&generator=search&gsrnamespace=6&gsrlimit=20&gsrsearch="
            <> encode (query <> " filetype:bitmap")
            <> "&prop=imageinfo&iiprop=url%7Csize%7Cextmetadata&iiextmetadatafilter=Artist%7CLicenseShortName%7CImageDescription&iiextmetadatalanguage=zh"
        )
    let parsed = do
          text <- body
          value <- either (Left . T.pack) Right (eitherDecodeStrict (TE.encodeUtf8 text))
          case value of
            Object o | Just (Object e) <- KeyMap.lookup "error" o -> Left (maybe "接口出错" (\case String t -> t; _ -> "接口出错") (KeyMap.lookup "info" e))
            _ -> pure ()
          files <- either (Left . T.pack) Right (parseEither pages value)
          Right (take limit [f | (_, f) <- sortOn fst files, usable f])
    case parsed of
      Left _ | n < commonsAttempts -> commonsBackoff n >> attempt (n + 1)
      _ -> pure parsed
  pages = withObject "commons" \o -> do
    q <- o .:? "query"
    case q of
      Nothing -> pure []
      Just q' -> do
        ps <- q' .: "pages"
        case ps of
          Object m -> pure (mapMaybe file (KeyMap.elems m))
          _ -> pure []
  file = \case
    Object p -> do
      String title <- KeyMap.lookup "title" p
      Number index <- KeyMap.lookup "index" p
      Array infos <- KeyMap.lookup "imageinfo" p
      Object info <- headMaybe (toList infos)
      String page <- KeyMap.lookup "descriptionurl" info
      Number w <- KeyMap.lookup "width" info
      Number h <- KeyMap.lookup "height" info
      let meta key = case KeyMap.lookup "extmetadata" info of
            Just (Object m) | Just (Object v) <- KeyMap.lookup key m, Just (String t) <- KeyMap.lookup "value" v -> htmlToText t
            _ -> ""
      pure (index, CommonsFile{title, page, width = truncate w, height = truncate h, artist = T.strip (meta "Artist"), license = T.strip (meta "LicenseShortName"), description = T.strip (meta "ImageDescription")})
    _ -> Nothing
  headMaybe = \case
    x : _ -> Just x
    [] -> Nothing
  usable f =
    f.width >= 1200
      && f.height >= 600
      && not (T.null f.license)
      && not (any (`T.isInfixOf` T.toLower f.title) excluded)
      && not (rocOfficial (T.unwords [f.title, f.description, f.artist]))
  excluded = ["map", "karte", "carte", "mapa", "карта", "地图", "locator", "location", "flag", "coat of arms", "coat_of_arms", "emblem", "seal of", "logo", "diagram", "chart", "graph", "orthographic", ".svg", ".gif", ".tif", "relief", "topograph", "border", "boundary"]

-- | 维基共享资源上的一段视频：文件页、取片用的地址（转码的版本，不超过 1080 线）、时长、拍摄日期。
data CommonsVideo = CommonsVideo
  { file :: CommonsFile
  , url :: Text
  , duration :: Double
  , date :: Text
  }
  deriving stock (Show)

{- | 在维基共享资源里检索视频（资料画面：城市、街道、河流、设施、仪式），按相关度排，最多 @limit@ 个。
只要横幅、不低于 720 线、5 秒到 10 分钟、有许可的；筛掉的与照片相同（地图、旗帜，台湾当局的官方场面）。
取片地址用共享资源转码好的 WebM（原片常是几百兆的 4K），没有转码的用原片。
-}
searchCommonsVideos :: Http -> Int -> Text -> IO (Either Text [CommonsVideo])
searchCommonsVideos http limit query = attempt (1 :: Int)
 where
  attempt n = do
    body <-
      withMVar commonsLock \_ -> (<* threadDelay 800000) $ fetchApi
        http
        ( "https://commons.wikimedia.org/w/api.php?action=query&format=json&generator=search&gsrnamespace=6&gsrlimit=20&gsrsearch="
            <> encode (query <> " filetype:video")
            <> "&prop=videoinfo&viprop=url%7Csize%7Cderivatives%7Cextmetadata&viextmetadatafilter=Artist%7CLicenseShortName%7CImageDescription%7CDateTimeOriginal&viextmetadatalanguage=zh"
        )
    let parsed = do
          text <- body
          value <- either (Left . T.pack) Right (eitherDecodeStrict (TE.encodeUtf8 text))
          case value of
            Object o | Just (Object e) <- KeyMap.lookup "error" o -> Left (maybe "接口出错" (\case String t -> t; _ -> "接口出错") (KeyMap.lookup "info" e))
            _ -> pure ()
          videos <- either (Left . T.pack) Right (parseEither pages value)
          Right (take limit [v | (_, v) <- sortOn fst videos, usable v])
    case parsed of
      Left _ | n < commonsAttempts -> commonsBackoff n >> attempt (n + 1)
      _ -> pure parsed
  pages = withObject "commons" \o -> do
    q <- o .:? "query"
    case q of
      Nothing -> pure []
      Just q' -> do
        ps <- q' .: "pages"
        case ps of
          Object m -> pure (mapMaybe video (KeyMap.elems m))
          _ -> pure []
  video = \case
    Object p -> do
      String title <- KeyMap.lookup "title" p
      Number index <- KeyMap.lookup "index" p
      Array infos <- KeyMap.lookup "videoinfo" p
      Object info <- case toList infos of
        x : _ -> Just x
        [] -> Nothing
      String page <- KeyMap.lookup "descriptionurl" info
      String original <- KeyMap.lookup "url" info
      Number w <- KeyMap.lookup "width" info
      Number h <- KeyMap.lookup "height" info
      let meta key = case KeyMap.lookup "extmetadata" info of
            Just (Object m) | Just (Object v) <- KeyMap.lookup key m, Just (String t) <- KeyMap.lookup "value" v -> htmlToText t
            _ -> ""
          seconds = case KeyMap.lookup "duration" info of
            Just (Number d) -> realToFrac d
            _ -> 0
          -- 转码的 WebM 里不超过 1080 线的最大一个。
          derived =
            [ (dh, src)
            | Just (Array ds) <- [KeyMap.lookup "derivatives" info]
            , Object d <- toList ds
            , Just (String src) <- [KeyMap.lookup "src" d]
            , Just (String kind) <- [KeyMap.lookup "type" d]
            , "video/webm" `T.isPrefixOf` kind
            , Just (Number dh) <- [KeyMap.lookup "height" d]
            , dh <= 1080
            ]
          source = case reverse (sortOn fst derived) of
            (_, src) : _ -> src
            [] -> original
          file' = CommonsFile{title, page, width = truncate w, height = truncate h, artist = T.strip (meta "Artist"), license = T.strip (meta "LicenseShortName"), description = T.strip (meta "ImageDescription")}
      pure (index, CommonsVideo{file = file', url = source, duration = seconds, date = T.take 10 (T.strip (meta "DateTimeOriginal"))})
    _ -> Nothing
  usable v =
    v.file.width > v.file.height
      && v.file.height >= 720
      && v.duration >= 5
      && v.duration <= 600
      && not (T.null v.file.license)
      && not (any (`T.isInfixOf` T.toLower v.file.title) ["map", "karte", "flag", "logo", "animation", "diagram", "timelapse of the earth"])
      && not (rocOfficial (T.unwords [v.file.title, v.file.description, v.file.artist]))

{- | 共享资源的检索忙的时候（高峰时段三次里常有两次答“too busy”），隔 4、8、12……秒再试，最多六次；
等待不占排队锁，别的检索照常进行。
-}
commonsAttempts :: Int
commonsAttempts = 6

commonsBackoff :: Int -> IO ()
commonsBackoff n = threadDelay (n * 4000000)

-- | 维基共享资源检索的排队锁（全程序一个）。
commonsLock :: MVar ()
commonsLock = unsafePerformIO (newMVar ())
{-# NOINLINE commonsLock #-}

{- | 文件名、说明或作者显示这是台湾当局机构发布的、或拍的是其官方场面的照片（按中国大陆的规范不能用）。
只是一道粗筛：图里实际有什么由出片前的看图校对把关。
-}
rocOfficial :: Text -> Bool
rocOfficial raw =
  any (`T.isInfixOf` t) ["中華民國", "中华民国", "總統府", "总统府", "行政院", "立法院", "監察院", "考試院", "青天白日", "國軍", "國防部", "republic of china"]
    || (any (`T.isInfixOf` t) ["taiwan", "taipei", "臺灣", "台灣", "臺北", "台北"] && any (`T.isInfixOf` t) official)
 where
  -- “中华人民共和国”的英文里也有 republic of china，先去掉。
  t = T.replace "people's republic of china" "" (T.replace "people’s republic of china" "" (T.toLower raw))
  -- 军事类的词不算：“美舰过航台湾海峡”这类照片可以用，台军的照片由看图校对把关。
  official = ["president", "presidential", "ministry", "minister", "legislative", "executive yuan", "national day", "總統", "总统", "部長", "部长", "外交部", "國慶", "国庆"]

-- | 维基百科的接口地址；中文按简体转换。
api :: Text -> Text
api lang = "https://" <> lang <> ".wikipedia.org/w/api.php?" <> (if lang == "zh" then "variant=zh-cn&" else "")

-- | 地址的主机名，去掉 @www.@。
hostOf :: Text -> Text
hostOf address =
  let afterScheme = snd (T.breakOnEnd "://" address)
      host = T.toLower (T.takeWhile (`notElem` ("/:?#" :: String)) afterScheme)
   in fromMaybe host (T.stripPrefix "www." host)
