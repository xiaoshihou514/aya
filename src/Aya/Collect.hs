{- | 采集：并发抓取全部新闻源，按时间窗过滤，外围源再按关键词预筛，最后给条目编号。

这一步不经过模型，结果写进 @items.json@，可以单独重跑或在之后复用。
-}
module Aya.Collect (
  SourceStat (..),
  Collection (..),
  collect,
  mentionsKeywords,
) where

import Aya.Config (Config (..), PolicyConfig (..))
import Aya.Feed
import Aya.Http (Http, fetchText)
import Aya.Json (fieldOptions)
import Aya.Log (Log, say, warn, within)
import Aya.Time (eastAsia, eastAsiaDay)
import Aya.Types
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.QSem
import Control.DeepSeq (force)
import Control.Exception (bracket_, evaluate)
import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Char (isAlpha, isAscii)
import Data.List (nubBy)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time
import GHC.Generics (Generic)

-- | 一个源的采集结果。
data SourceStat = SourceStat
  { sourceId :: Text
  , name :: Text
  , region :: Text
  , ring :: Ring
  , fetched :: Int
  -- ^ 解析出的条目数。
  , fresh :: Int
  -- ^ 时间窗内的条目数。
  , kept :: Int
  -- ^ 交给智能体的条目数（外围源经过关键词预筛）。
  , failure :: Maybe Text
  , millis :: Int
  }
  deriving stock (Show, Generic)

instance ToJSON SourceStat where
  toJSON = genericToJSON fieldOptions

instance FromJSON SourceStat where
  parseJSON = genericParseJSON fieldOptions

-- | 一期的全部采集结果。
data Collection = Collection
  { collectedAt :: UTCTime
  , editionDay :: Day
  , items :: [Item]
  -- ^ 交给分区编辑的条目：主体源的全部，外围源中提到本报关注地区的。
  , outerRest :: [Item]
  -- ^ 外围源中没有通过预筛的条目，只供主编检索。
  , stats :: [SourceStat]
  }
  deriving stock (Show, Generic)

instance ToJSON Collection where
  toJSON = genericToJSON fieldOptions

instance FromJSON Collection where
  parseJSON = genericParseJSON fieldOptions

-- | 抓取全部新闻源。
collect :: Log -> Config -> Http -> [Source] -> UTCTime -> IO Collection
collect logger config http sources now = do
  semaphore <- newQSem config.fetchConcurrency
  let today = eastAsiaDay now
  results <- forConcurrently sources \source ->
    bracket_ (waitQSem semaphore) (signalQSem semaphore) (collectOne (within "采集" logger) config http today now source)
  pure
    Collection
      { collectedAt = now
      , editionDay = today
      , items = concat [selected | (_, selected, _) <- results]
      , outerRest = concat [rest | (_, _, rest) <- results]
      , stats = [stat | (stat, _, _) <- results]
      }

collectOne :: Log -> Config -> Http -> Day -> UTCTime -> Source -> IO (SourceStat, [Item], [Item])
collectOne logger config http today now source = do
  started <- getCurrentTime
  outcome <- fetchSource http today source
  finished <- getCurrentTime
  let elapsed = round (1000 * nominalDiffTimeToSeconds (diffUTCTime finished started))
      raws = either (const []) id outcome
      windowStart = addUTCTime (negate (fromIntegral config.windowHours * 3600)) now
      isFresh raw = case raw.published of
        -- 只给日期的源把时间写成当地零点，这种按日期判断。
        Just time | dateOnly time -> eastAsiaDay time >= addDays (-1) today
        Just time -> time >= windowStart && time <= addUTCTime (12 * 3600) now
        Nothing -> maybe True (>= addDays (-1) today) raw.day
      freshItems = take config.maxItemsPerSource (filter (\raw -> isFresh raw && not (blocked raw)) (nubBy sameLink raws))
      -- 内容禁区的关键词：标题或摘要含有就丢弃，不区分大小写。
      blocked raw = any (`T.isInfixOf` T.toLower (raw.title <> " " <> raw.summary)) (map T.toLower config.policy.excludeKeywords)
      numbered = zipWith (toItem source) [1 :: Int ..] freshItems
      relevant item = mentionsKeywords config.outerKeywords (item.title <> " " <> item.summary)
      (selected, rest) = case source.ring of
        Core -> (numbered, [])
        Outer -> (filter relevant numbered, filter (not . relevant) numbered)
      stat =
        SourceStat
          { sourceId = source.sourceId
          , name = source.name
          , region = source.region
          , ring = source.ring
          , fetched = length raws
          , fresh = length freshItems
          , kept = length selected
          , failure = either Just (const Nothing) outcome
          , millis = elapsed
          }
  case outcome of
    Left problem -> warn logger (source.name <> "：失败（" <> problem <> "）")
    Right _ ->
      say logger $
        source.name <> "：" <> tshow (length raws) <> " 条，时间窗内 "
          <> tshow (length freshItems) <> " 条，保留 " <> tshow (length selected) <> " 条"
  pure (stat, selected, rest)
 where
  sameLink a b = a.link == b.link
  tshow = T.pack . show
  dateOnly time = localTimeOfDay (utcToLocalTime eastAsia time) == midnight

toItem :: Source -> Int -> RawItem -> Item
toItem source index raw =
  Item
    { itemId = source.sourceId <> "-" <> T.pack (show index)
    , sourceId = source.sourceId
    , sourceName = source.name
    , region = source.region
    , ring = source.ring
    , lang = source.lang
    , title = raw.title
    , url = raw.link
    , published = raw.published
    , day = raw.day
    , summary = raw.summary
    }

-- | 按源的种类抓取并解析。
fetchSource :: Http -> Day -> Source -> IO (Either Text [RawItem])
fetchSource http today source = do
  let address = expandDate today source.url
  page <- fetchText http address
  either (pure . Left) (fmap Right . evaluate . force) =<< case page of
    Left problem -> pure (Left problem)
    Right body -> case source.fetcher of
      Rss -> pure (Right (parseFeed address body))
      Cctv -> pure (Right (parseCctv body))
      Links{linkPattern, followPattern, maxFollow} -> do
        let first = parseLinks address linkPattern body
            pages = maybe [] (\pattern -> take maxFollow (followLinks address pattern body)) followPattern
        more <- forConcurrently (filter (/= address) pages) \pageAddress -> do
          fetched <- fetchText http pageAddress
          pure (either (const []) (parseLinks pageAddress linkPattern) fetched)
        pure (Right (first <> concat more))

-- | 地址里的日期占位符按东八区的当天替换。
expandDate :: Day -> Text -> Text
expandDate today =
  T.replace "{yyyymm}" (format "%Y%m")
    . T.replace "{yyyy}" (format "%Y")
    . T.replace "{mm}" (format "%m")
    . T.replace "{dd}" (format "%d")
 where
  format pattern = T.pack (formatTime defaultTimeLocale pattern today)

{- | 文本是否提到本报关注的地区（东北亚、东南亚、中亚），即是否含有某个关键词。关键词不区分大小写；
纯拉丁字母的关键词按整词匹配（避免“Xi”匹配到“Mexico”），其他文字按子串匹配（俄语等可写词干）。
-}
mentionsKeywords :: [Text] -> Text -> Bool
mentionsKeywords keywords text = any matches keywords
 where
  lowered = T.toLower text
  matches keyword
    | T.all (\c -> isAscii c) lowered' = any boundary (T.breakOnAll lowered' lowered)
    | otherwise = lowered' `T.isInfixOf` lowered
   where
    lowered' = T.toLower keyword
    boundary (before, after) =
      let prior = if T.null before then Nothing else Just (T.last before)
          next = T.uncons (T.drop (T.length lowered') after)
       in not (maybe False isAlpha prior) && not (maybe False (isAlpha . fst) next)
