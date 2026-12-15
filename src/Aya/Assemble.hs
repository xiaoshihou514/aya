-- | 由主编的编排生成一期的基础信息（'Edition'）。
module Aya.Assemble (
  assemble,
  fallbackLayout,
) where

import Aya.Edition
import Aya.Types
import Data.List (nubBy, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day)

--------------------------------------------------------------------------------
-- 由主编的编排生成
--------------------------------------------------------------------------------

{- | 把主编的编排解析成基础信息：按配置的版次排好版面，去掉空版，每篇编排以第一篇引用的稿件为底，
套上主编的改写，合并全部引用稿件的来源。没有用上的稿件按建议版面放进候补简讯（疑似旧闻除外）。
旧版主编写的评论（如果有）收作第一篇评论。
-}
assemble :: [Board] -> (Filed -> Bool) -> Map.Map Text Item -> [Filed] -> Layout -> Day -> [Text] -> Edition
assemble boards isStale items filedList layout day colophon =
  Edition
    { day
    , sections = numberArticles (filter nonEmpty (map toSection ordered))
    , opinions =
        [ Opinion{column = "东亚时评", title, byline = "射命丸文", paragraphs, subject = Nothing}
        | Just title <- [layout.commentaryTitle]
        , Just paragraphs <- [layout.commentary]
        , not (null paragraphs)
        ]
    , features = []
    , colophon
    }
 where
  filed = Map.fromList [(f.storyId, f) | f <- filedList]
  frontName = maybe "" (.name) (safeHead boards)
  order name = fromMaybe (length boards) (lookup name (zip (map (.name) boards) [0 :: Int ..]))
  ordered = sortOn (\page -> order page.board) layout.pages
  toSection page =
    let resolved = mapMaybe (resolve filed items) page.stories
        (briefs, stories) = (filter isBrief resolved, filter (not . isBrief) resolved)
     in Section
          { board = page.board
          , articles = sortOn (\a -> if a.role == "头条" then 0 else 1 :: Int) stories <> briefs
          , reserve = reserveFor page.board
          }
  nonEmpty section = not (null section.articles)
  used = Set.fromList (concatMap (.refs) (concatMap (.stories) layout.pages))
  unused = sortOn (\f -> Down f.story.importance) [f | f <- filedList, not (Set.member f.storyId used), not (isStale f)]
  reserveFor board
    | board == frontName = []
    | otherwise = mapMaybe (resolve filed items . asBrief) [f | f <- unused, f.story.board == board]
  asBrief f = bare "简讯" f.storyId

-- | 给全部稿件编号：版面稿件 A01 起，候补简讯 R01 起，按版次与先后。
numberArticles :: [Section] -> [Section]
numberArticles sections =
  zipWith3
    (\section printed spare -> section{articles = printed, reserve = spare})
    sections
    (regroup (map (.articles) sections) (zipWith (label "A") [1 ..] (concatMap (.articles) sections)))
    (regroup (map (.reserve) sections) (zipWith (label "R") [1 ..] (concatMap (.reserve) sections)))
 where
  label :: Text -> Int -> Article -> Article
  label prefix n article = article{articleId = prefix <> T.justifyRight 2 '0' (T.pack (show n))}
  regroup shape flat = go shape flat
   where
    go [] _ = []
    go (group : rest) xs = let (here, there) = splitAt (length group) xs in here : go rest there

bare :: Text -> Text -> Placement
bare role storyId =
  Placement
    { refs = [storyId]
    , role
    , kicker = Nothing
    , headline = Nothing
    , subheadline = Nothing
    , dateline = Nothing
    , lead = Nothing
    , body = Nothing
    , background = Nothing
    , extraSources = Nothing
    }

-- | 一篇编排：以第一篇引用的稿件为底，套上主编的改写，合并全部引用稿件的来源。
resolve :: Map.Map Text Filed -> Map.Map Text Item -> Placement -> Maybe Article
resolve filed items placement = do
  let referenced = mapMaybe (`Map.lookup` filed) placement.refs
  base <- (.story) <$> safeHead referenced
  let refs = nubBy (\a b -> a.itemId == b.itemId) (concatMap (\f -> f.story.sources) referenced <> fromMaybe [] placement.extraSources)
      brief = placement.role == "简讯"
  pure
    Article
      { articleId = ""
      , role = placement.role
      , kicker = orElse placement.kicker base.kicker
      , headline = fromMaybe base.headline placement.headline
      , subheadline = orElse placement.subheadline base.subheadline
      , dateline = fromMaybe base.dateline placement.dateline
      , lead = fromMaybe base.lead placement.lead
      , body = if brief then [] else fromMaybe base.body placement.body
      , background = if brief then Nothing else orElse placement.background base.background
      , editorNote = Nothing
      , region = base.region
      , importance = maximum (map (\f -> f.story.importance) referenced)
      , suggestedBoard = Just base.board
      , refs = map (.storyId) referenced
      , sources = mergeByMedia (mapMaybe citation refs)
      , image = Nothing
      }
 where
  orElse (Just x) _ = Just x
  orElse Nothing y = y
  citation ref = do
    item <- Map.lookup ref.itemId items
    pure Citation{media = item.sourceName, title = item.title, url = item.url, note = ref.note, itemId = Just item.itemId}

-- | 同一家媒体的几条报道合并成一条：链接取第一条，说法用分号连起来。
mergeByMedia :: [Citation] -> [Citation]
mergeByMedia sources =
  [ Citation{media = first.media, title = first.title, url = first.url, itemId = first.itemId, note = T.intercalate "；" (filter (not . T.null) (nubOrd [x.note | x <- sources, x.media == first.media]))}
  | first <- firstOfEach sources
  ]
 where
  firstOfEach = foldr (\x acc -> x : filter (\y -> y.media /= x.media) acc) []

-- | 主编没有交稿时，按分区编辑建议的版面直接拼版：最重要的四篇进要闻版，第一篇作头条。
fallbackLayout :: [Board] -> [Filed] -> Layout
fallbackLayout boards filed =
  Layout
    { commentaryTitle = Nothing
    , commentary = Nothing
    , pages = front : [Page{board = b.name, stories = [place Nothing f | f <- rest, f.story.board == b.name]} | b <- drop 1 boards]
    }
 where
  ranked = sortOn (\f -> Down f.story.importance) filed
  (top, rest) = splitAt 4 ranked
  front = Page{board = maybe "要闻" (.name) (safeHead boards), stories = zipWith (\i f -> place (Just (if i == (0 :: Int) then "头条" else "消息")) f) [0 ..] top}
  place chosen f = bare (fromMaybe (if f.story.kind == "简讯" then "简讯" else "消息") chosen) f.storyId

safeHead :: [a] -> Maybe a
safeHead (x : _) = Just x
safeHead [] = Nothing

nubOrd :: (Ord a) => [a] -> [a]
nubOrd = go Set.empty
 where
  go _ [] = []
  go seen (x : xs)
    | Set.member x seen = go seen xs
    | otherwise = x : go (Set.insert x seen) xs
