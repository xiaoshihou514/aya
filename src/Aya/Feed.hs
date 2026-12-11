{- | 把抓到的文本解析成条目：RSS、Atom 与 RDF，网页里的链接，央视的 JSONP。

都用 tagsoup 宽松地解析：新闻源的 XML 经常不规范，严格的解析器会整份拒绝。
-}
module Aya.Feed (
  RawItem (..),
  parseFeed,
  parseLinks,
  followLinks,
  parseCctv,
  cleanText,
  htmlToText,
  elementText,
) where

import Aya.Http (resolveUrl)
import Aya.Time (dayFromUrl, parseFeedTime)
import Control.Applicative ((<|>))
import Data.Aeson (Value (..), eitherDecodeStrict, withObject, (.:), (.:?))
import Data.Aeson.Types (Parser, parseMaybe)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time (Day, UTCTime)
import Control.DeepSeq (NFData)
import GHC.Generics (Generic)
import Text.HTML.TagSoup
import Text.Regex.TDFA ((=~))

-- | 解析出的一条，尚未编号。
data RawItem = RawItem
  { title :: Text
  , link :: Text
  , published :: Maybe UTCTime
  , day :: Maybe Day
  , summary :: Text
  }
  deriving stock (Show, Generic)

{- | 条目要在解析之后立即完全求值：惰性的字段引用着整份解析出的标签列表，
不求值的话，一百多个源的标签列表会一直留到写出 JSON 时（实测最大驻留约 2GB）。
-}
instance NFData RawItem

-- | 合并空白、去掉首尾空白。
cleanText :: Text -> Text
cleanText = T.unwords . T.words

-- | 去掉 HTML 标签，只留文字。
htmlToText :: Text -> Text
htmlToText = cleanText . innerText . parseTags

--------------------------------------------------------------------------------
-- RSS、Atom、RDF
--------------------------------------------------------------------------------

-- | 解析 RSS 2.0、Atom 或 RSS 1.0（RDF）。
parseFeed :: Text -> Text -> [RawItem]
parseFeed base body = mapMaybe toItem (partitions isItemOpen tags)
 where
  tags = canonicalizeTags (parseTags body)
  isItemOpen (TagOpen name _) = name == "item" || name == "entry"
  isItemOpen _ = False
  toItem block = do
    let fields = takeWhile (\tag -> not (isTagCloseName "item" tag || isTagCloseName "entry" tag)) (drop 1 block)
        textOf name = htmlToText (elementText name fields)
        dateText = listToMaybe (filter (not . T.null) (map textOf ["pubdate", "dc:date", "published", "updated", "date"]))
    title <- nonEmpty (textOf "title")
    link <- linkOf fields >>= resolveUrl base
    pure
      RawItem
        { title = T.take 300 title
        , link
        , published = dateText >>= parseFeedTime
        , day = dayFromUrl link
        , summary = T.take 300 (firstNonEmpty (map textOf ["description", "summary", "content:encoded", "content"]))
        }
  linkOf fields =
    atomLink fields
      <|> nonEmpty (cleanText (elementText "link" fields))
      <|> (nonEmpty (cleanText (elementText "guid" fields)) >>= httpOnly)
      <|> (nonEmpty (cleanText (elementText "id" fields)) >>= httpOnly)
  atomLink fields =
    listToMaybe
      [ href
      | TagOpen "link" attributes <- fields
      , Just href <- [lookup "href" attributes]
      , maybe True (== "alternate") (lookup "rel" attributes)
      ]
  httpOnly text = if "http" `T.isPrefixOf` text then Just text else Nothing

-- | 某个元素内部的原始文本（含 CDATA 与转义的 HTML）。
elementText :: Text -> [Tag Text] -> Text
elementText name fields =
  case dropWhile (not . isTagOpenName name) fields of
    [] -> ""
    _ : rest -> T.concat [text | TagText text <- takeWhile (not . isTagCloseName name) rest]

nonEmpty :: Text -> Maybe Text
nonEmpty text = if T.null text then Nothing else Just text

firstNonEmpty :: [Text] -> Text
firstNonEmpty = fromMaybe "" . listToMaybe . filter (not . T.null)

--------------------------------------------------------------------------------
-- 网页链接
--------------------------------------------------------------------------------

-- | 页面里的全部链接：原始的 href 与锚文字。
anchors :: Text -> [(Text, Text)]
anchors body = go (canonicalizeTags (parseTags body))
 where
  go (TagOpen "a" attributes : rest) =
    let (inside, after) = break (isTagCloseName "a") rest
        visible = cleanText (innerText inside)
        anchorText = if T.null visible then cleanText (fromMaybe "" (lookup "title" attributes)) else visible
     in case lookup "href" attributes of
          Just href -> (href, anchorText) : go after
          Nothing -> go after
  go (_ : rest) = go rest
  go [] = []

{- | 匹配正则的文章链接。同一地址出现多次时取最长的锚文字（图片链接没有文字）；
太短的标题丢弃。
-}
parseLinks :: Text -> Text -> Text -> [RawItem]
parseLinks base pattern body =
  [ RawItem{title = T.take 300 text, link, published = Nothing, day = dayFromUrl link, summary = ""}
  | (link, text) <- ordered
  , T.length text >= 5
  ]
 where
  matched =
    [ (absolute, text)
    | (href, text) <- anchors body
    , href =~ pattern
    , Just absolute <- [resolveUrl base href]
    ]
  best = Map.fromListWith longer matched
  longer a b = if T.length a >= T.length b then a else b
  -- 保留链接在页面中首次出现的顺序：通常越靠前越重要。
  firstSeen = Map.fromListWith min (zip (map fst matched) [0 :: Int ..])
  ordered = sortOn (\(link, _) -> Map.findWithDefault 0 link firstSeen) (Map.toList best)

-- | 要先跟进的分页链接（例如电子版的各版面），去重后按出现顺序。
followLinks :: Text -> Text -> Text -> [Text]
followLinks base pattern body =
  dedupe [absolute | (href, _) <- anchors body, href =~ pattern, Just absolute <- [resolveUrl base href]]
 where
  dedupe = go mempty
  go _ [] = []
  go seen (x : xs)
    | x `elem` seen = go seen xs
    | otherwise = x : go (x : seen) xs

--------------------------------------------------------------------------------
-- 央视
--------------------------------------------------------------------------------

-- | 央视新闻的 JSONP：@world({"data":{"list":[...]}})@。
parseCctv :: Text -> [RawItem]
parseCctv body =
  case eitherDecodeStrict (encodeUtf8 payload) of
    Left _ -> []
    Right value -> fromMaybe [] (parseMaybe entries value)
 where
  payload = T.dropWhileEnd (\c -> c == ')' || c == ';' || c == ' ' || c == '\n') (T.drop 1 (T.dropWhile (/= '(') body))
  entries :: Value -> Parser [RawItem]
  entries = withObject "cctv" \o -> do
    datum <- o .: "data"
    list <- withObject "data" (.: "list") datum
    mapM entry list
  entry = withObject "entry" \o -> do
    title <- o .: "title"
    link <- o .: "url"
    focus <- o .:? "focus_date"
    brief <- o .:? "brief"
    pure
      RawItem
        { title = cleanText title
        , link
        , published = focus >>= parseFeedTime
        , day = dayFromUrl link
        , summary = T.take 300 (maybe "" cleanText brief)
        }
