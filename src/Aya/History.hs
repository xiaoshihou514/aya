{- | 前几期：避免与前几期雷同。

* 采集时去掉前几期已经采集过的条目（按链接），它们在前几期已经交给过编辑；
* 分区编辑、主编、深度报道与编辑部都看到前几期的标题，旧闻没有新进展就不再登，有新进展写成续报；
* 程序按标题与导语的字面重合度标出“疑似旧闻”，主编编排时参考，程序自动补稿与候补简讯都不用它们。

前几期从输出目录里按日期找：@<output_dir>/<日期>/edition.json@。
-}
module Aya.History (
  Past (..),
  History (..),
  emptyHistory,
  dropSeen,
  pastHeadlines,
  pastFeatures,
  pastOpinions,
  resemble,
  shortDate,
) where

import Aya.Collect (Collection (..))
import Aya.Edition
import Aya.Types (Item (..))
import Data.Char (isAlphaNum, isAscii, ord)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, defaultTimeLocale, formatTime)

-- | 前面的一期。
data Past = Past
  { day :: Day
  , edition :: Edition
  }

data History = History
  { past :: [Past]
  -- ^ 从近到远。
  , seenUrls :: Set.Set Text
  -- ^ 前几期采集过的条目链接。
  , threshold :: Double
  -- ^ 字面重合度达到它就标为疑似旧闻。
  }

emptyHistory :: History
emptyHistory = History{past = [], seenUrls = Set.empty, threshold = 1.1}

-- | 去掉前几期采集过的条目，返回去掉的条数。
dropSeen :: History -> Collection -> (Collection, Int)
dropSeen history collection =
  ( collection{items = fresh collection.items, outerRest = fresh collection.outerRest}
  , length collection.items + length collection.outerRest - length (fresh collection.items) - length (fresh collection.outerRest)
  )
 where
  fresh = filter (\item -> not (Set.member item.url history.seenUrls))

-- | “12月11日”。
shortDate :: Day -> Text
shortDate = T.pack . formatTime defaultTimeLocale "%-m月%-d日"

-- | 前几期版面上的稿件，一行一篇：日期｜版面｜角色｜主题｜导语（截断）。
pastHeadlines :: History -> [Text]
pastHeadlines history =
  [ shortDate p.day <> "｜" <> s.board <> "｜" <> a.role <> "｜" <> a.headline <> "｜" <> T.take 60 a.lead
  | p <- history.past
  , s <- p.edition.sections
  , a <- s.articles
  ]

-- | 前几期的深度报道。
pastFeatures :: History -> [Text]
pastFeatures history = [shortDate p.day <> "：" <> f.topic <> "（《" <> f.headline <> "》）" | p <- history.past, f <- p.edition.features]

-- | 前几期的评论。
pastOpinions :: History -> [Text]
pastOpinions history = [shortDate p.day <> "：" <> o.column <> "《" <> o.title <> "》" | p <- history.past, o <- p.edition.opinions]

{- | 与前几期最相像的一篇：比较主题加导语开头的字面重合度（汉字按相邻两字、拉丁字母与数字按词），
重合部分占较短一方的比例。达到阈值时返回那一期的日期与主题。
-}
resemble :: History -> Text -> Text -> Maybe (Day, Text)
resemble history headline lead = case sortOn (Down . fst) candidates of
  (score, hit) : _ | score >= history.threshold -> Just hit
  _ -> Nothing
 where
  mine = grams (headline <> " " <> T.take 80 lead)
  candidates =
    [ (overlap mine (grams (a.headline <> " " <> T.take 80 a.lead)), (p.day, a.headline))
    | p <- history.past
    , s <- p.edition.sections
    , a <- s.articles <> s.reserve
    ]

overlap :: Set.Set Text -> Set.Set Text -> Double
overlap a b
  | Set.null a || Set.null b = 0
  | otherwise = fromIntegral (Set.size (Set.intersection a b)) / fromIntegral (min (Set.size a) (Set.size b))

-- | 汉字相邻两字一组，拉丁字母与数字按词。
grams :: Text -> Set.Set Text
grams text = Set.fromList (concatMap pieces (T.groupBy sameKind text))
 where
  han c = ord c >= 0x4E00 && ord c <= 0x9FFF
  latin c = isAscii c && isAlphaNum c
  sameKind x y = (han x && han y) || (latin x && latin y)
  pieces w
    | T.all han w = [T.take 2 (T.drop i w) | i <- [0 .. T.length w - 2]]
    | T.all latin w && T.length w > 1 = [T.toLower w]
    | otherwise = []
