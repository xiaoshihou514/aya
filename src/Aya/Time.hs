-- | 新闻源里各式各样的时间与日期。
module Aya.Time (
  eastAsia,
  eastAsiaDay,
  parseFeedTime,
  dayFromUrl,
  formatEastAsia,
) where

import Control.Applicative ((<|>))
import Data.List (find)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time
import Text.Read (readMaybe)
import Text.Regex.TDFA ((=~))

-- | 东八区。日报的“今天”和电子版的日期都按它算。
eastAsia :: TimeZone
eastAsia = hoursToTimeZone 8

-- | 某一时刻在东八区的日期。
eastAsiaDay :: UTCTime -> Day
eastAsiaDay = localDay . utcToLocalTime eastAsia

-- | 东八区的“月-日 时:分”。
formatEastAsia :: UTCTime -> Text
formatEastAsia = T.pack . formatTime defaultTimeLocale "%m-%d %H:%M" . utcToLocalTime eastAsia

{- | 解析 RSS、Atom 与各家接口里的时间。没有时区的时间按东八区理解（央视等中文源）。
1970 年之类的占位时间当作未知。
-}
parseFeedTime :: Text -> Maybe UTCTime
parseFeedTime raw = case zoned <|> naive of
  Just time
    | yearOf time >= 2000 -> Just time
  _ -> Nothing
 where
  text = T.unpack (T.unwords (T.words raw))
  zoned = firstJust [parseTimeM True defaultTimeLocale format text | format <- zonedFormats]
  naive =
    localTimeToUTC eastAsia
      <$> firstJust [parseTimeM True defaultTimeLocale format text | format <- naiveFormats]
  yearOf time = let (year, _, _) = toGregorian (utctDay time) in year

zonedFormats :: [String]
zonedFormats =
  [ "%a, %d %b %Y %H:%M:%S %z"
  , "%a, %d %b %Y %H:%M:%S %Z"
  , "%a, %d %b %Y %H:%M %z"
  , "%a, %d %b %Y %H:%M %Z"
  , "%d %b %Y %H:%M:%S %z"
  , "%a %b %d %Y %H:%M:%S %z"
  , "%Y-%m-%dT%H:%M:%S%Q%Ez"
  , "%Y-%m-%dT%H:%M:%S%QZ"
  , "%Y-%m-%dT%H:%M%Ez"
  , "%Y-%m-%d %H:%M:%S%Ez"
  ]

naiveFormats :: [String]
naiveFormats =
  [ "%Y-%m-%d %H:%M:%S"
  , "%Y-%m-%d %H:%M"
  , "%Y-%m-%dT%H:%M:%S"
  , "%Y/%m/%d %H:%M:%S"
  , "%Y-%m-%d"
  ]

firstJust :: [Maybe a] -> Maybe a
firstJust = foldr (<|>) Nothing

{- | 从链接里读出日期，例如 @/20261211/@、@/2026-12/11/@、@/n1/2026/1211/@、@t20261210_@。
先找前后都不是数字的连续八位日期，再找带分隔符的写法；取第一个在 2020 年到 2035 年之间、
月日合法的匹配。更长的数字串（例如时事通信的 @k=2026121100454@）不算日期。
-}
dayFromUrl :: Text -> Maybe Day
dayFromUrl link = find plausible (mapMaybe toDay (compact <> separated))
 where
  compact :: [[Text]]
  compact = map (\groups -> take 1 groups <> take 3 (drop 2 groups)) (link =~ ("(^|[^0-9])(20[0-9]{2})([01][0-9])([0-3][0-9])([^0-9]|$)" :: Text))
  separated :: [[Text]]
  separated = link =~ ("(20[0-9]{2})[-/]([01][0-9])[-/]?([0-3][0-9])([^0-9]|$)" :: Text)
  toDay = \case
    (_ : year : month : dayOfMonth : _) ->
      fromGregorianValid <$> readText year <*> readText month <*> readText dayOfMonth >>= id
    _ -> Nothing
  plausible d = let (year, _, _) = toGregorian d in year >= 2020 && year <= 2035
  readText :: (Read a) => Text -> Maybe a
  readText = readMaybe . T.unpack
