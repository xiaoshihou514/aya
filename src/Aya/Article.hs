{- | 读一篇报道的正文，供智能体细读。结果按地址缓存在内存里；给了研究目录时还落盘（需求 I1）：

* @<目录>/<散列>.txt@ 是抽取出的全文（不截断，返回给模型时才按上限截断）；
* @<目录>/index.json@ 是索引：地址、文件、标题、字数与读取时间。

报纸与视频共用这个目录：视频的深度报告做出处检查时要用到深度报道读过的原文。
-}
module Aya.Article (
  Reader,
  newReader,
  newStoredReader,
  readArticle,
  storeText,
  extractArticle,

  -- * 研究目录
  StoredPage (..),
  storedPages,
  storedText,
  pageFile,
) where

import Aya.Feed (cleanText)
import Aya.Http (Http, fetchText)
import Aya.Json (snakeOptions)
import Control.Concurrent.MVar
import Control.Exception (SomeException, try)
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeFileStrict, genericParseJSON, genericToJSON)
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.Bits (xor)
import Data.ByteString.Lazy qualified as BL
import Data.Char (ord)
import Data.IORef
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, getCurrentTime)
import Data.Word (Word64)
import GHC.Generics (Generic)
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.FilePath ((</>))
import Text.HTML.TagSoup

data Reader = Reader
  { http :: Http
  , cache :: IORef (Map.Map Text (Either Text Text))
  -- ^ 地址到全文（不截断）或失败原因。
  , limit :: Int
  , store :: Maybe (FilePath, MVar ())
  -- ^ 研究目录与写索引用的锁。
  }

-- | 正文最多保留 @limit@ 个字符。
newReader :: Http -> Int -> IO Reader
newReader http limit = do
  cache <- newIORef Map.empty
  pure Reader{http, cache, limit, store = Nothing}

-- | 同 'newReader'，另把读到的正文写进研究目录；目录里已有的直接取用，不再下载。
newStoredReader :: Http -> Int -> FilePath -> IO Reader
newStoredReader http limit directory = do
  cache <- newIORef Map.empty
  lock <- newMVar ()
  pure Reader{http, cache, limit, store = Just (directory, lock)}

-- | 取一篇报道的标题与正文；失败时给出原因。
readArticle :: Reader -> Text -> IO (Either Text Text)
readArticle reader address = fmap (T.take reader.limit) <$> fullText
 where
  fullText = do
    cached <- Map.lookup address <$> readIORef reader.cache
    case cached of
      Just result -> pure result
      Nothing -> do
        onDisk <- maybe (pure Nothing) (\(directory, _) -> storedText directory address) reader.store
        case onDisk of
          Just text -> do
            modifyIORef' reader.cache (Map.insert address (Right text))
            pure (Right text)
          Nothing -> do
            fetched <- fetchText reader.http address
            let result = fmap extractArticle fetched
            modifyIORef' reader.cache (Map.insert address result)
            either (const (pure ())) (storeText reader address) result
            pure result

-- | 把一篇正文记进缓存与研究目录（例如维基百科条目，它不经 'readArticle' 下载）。
storeText :: Reader -> Text -> Text -> IO ()
storeText reader address text = do
  modifyIORef' reader.cache (Map.insert address (Right text))
  case reader.store of
    Nothing -> pure ()
    Just (directory, lock) -> do
      -- 落盘失败（磁盘满、权限）不影响细读本身。
      _ <- try @SomeException $ withMVar lock \_ -> do
        createDirectoryIfMissing True directory
        TIO.writeFile (directory </> pageFile address) text
        now <- getCurrentTime
        pages <- storedPages directory
        let entry = StoredPage{url = address, file = pageFile address, title = titleOf text, chars = T.length text, readAt = now}
            updated = filter ((/= address) . (.url)) pages <> [entry]
            index = directory </> "index.json"
        BL.writeFile (index <> ".tmp") (encodePretty updated)
        renameFile (index <> ".tmp") index
      pure ()
 where
  titleOf body = case T.stripPrefix "标题：" (T.strip (headOr "" (T.lines body))) of
    Just title -> T.take 120 title
    Nothing -> ""
  headOr fallback = \case
    x : _ -> x
    [] -> fallback

-- | 研究目录索引里的一项。
data StoredPage = StoredPage
  { url :: Text
  , file :: FilePath
  , title :: Text
  , chars :: Int
  , readAt :: UTCTime
  }
  deriving stock (Show, Generic)

instance ToJSON StoredPage where toJSON = genericToJSON snakeOptions
instance FromJSON StoredPage where parseJSON = genericParseJSON snakeOptions

-- | 研究目录的索引；没有或读不了时为空。
storedPages :: FilePath -> IO [StoredPage]
storedPages directory = do
  let index = directory </> "index.json"
  exists <- doesFileExist index
  if not exists
    then pure []
    else either (const []) id <$> eitherDecodeFileStrict index

-- | 研究目录里一个地址的全文。
storedText :: FilePath -> Text -> IO (Maybe Text)
storedText directory address = do
  let path = directory </> pageFile address
  exists <- doesFileExist path
  if exists then Just <$> TIO.readFile path else pure Nothing

-- | 一个地址在研究目录里的文件名：地址的散列（FNV-1a）。
pageFile :: Text -> FilePath
pageFile address = showHex (T.foldl' step 14695981039346656037 address) "" <> ".txt"
 where
  step :: Word64 -> Char -> Word64
  step h c = (h `xor` fromIntegral (ord c)) * 1099511628211

{- | 抽取正文：去掉脚本、导航、页眉页脚，取段落文字。段落太少的页面（例如只有导语的
快讯）退回用 meta 描述加全部可见文字。
-}
extractArticle :: Text -> Text
extractArticle html = T.intercalate "\n\n" (filter (not . T.null) [heading, body])
 where
  tags = removeSections (canonicalizeTags (parseTags html))
  heading = maybe "" ("标题：" <>) (metaContent "og:title" `orMaybe` elementTitle)
  paragraphs = nub (filter ((>= 8) . T.length) (map cleanText (paragraphTexts tags)))
  paragraphText = T.intercalate "\n" paragraphs
  body
    | T.length paragraphText >= 300 = paragraphText
    | otherwise =
        T.intercalate "\n" (filter (not . T.null) [maybe "" id (metaContent "og:description" `orMaybe` metaContent "description"), paragraphText, cleanText (innerText tags)])
  elementTitle = case dropWhile (not . isTagOpenName "title") tags of
    _ : rest -> Just (cleanText (innerText (takeWhile (not . isTagCloseName "title") rest)))
    [] -> Nothing
  metaContent key =
    listToMaybe
      [ cleanText content
      | TagOpen "meta" attributes <- tags
      , lookup "property" attributes == Just key || lookup "name" attributes == Just key
      , Just content <- [lookup "content" attributes]
      ]
  orMaybe (Just x) _ = Just x
  orMaybe Nothing y = y

-- | 每个 @<p>@ 的文字。
paragraphTexts :: [Tag Text] -> [Text]
paragraphTexts (TagOpen "p" _ : rest) =
  let (inside, after) = break (\tag -> isTagCloseName "p" tag || isTagOpenName "p" tag) rest
   in innerText inside : paragraphTexts after
paragraphTexts (_ : rest) = paragraphTexts rest
paragraphTexts [] = []

-- | 去掉不属于正文的元素及其内容。
removeSections :: [Tag Text] -> [Tag Text]
removeSections = go
 where
  skipped = ["script", "style", "noscript", "nav", "footer", "header", "aside", "form", "svg", "iframe"]
  go (TagOpen name _ : rest)
    | name `elem` skipped = go (drop 1 (dropWhile (not . isTagCloseName name) rest))
  go (tag : rest) = tag : go rest
  go [] = []
