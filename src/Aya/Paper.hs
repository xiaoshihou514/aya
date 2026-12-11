{- | 成品报纸：把主编的编排（引用分区稿件编号）解析成可排版的版面，并输出 Markdown。

原标题、链接与媒体名由程序按条目编号填入，模型不经手链接。排版用的 @paper.json@
也是这里的 'Paper' 直接编码而来，见 "Aya.Typst"。
-}
module Aya.Paper (
  PrintedSource (..),
  PrintedImage (..),
  Printed (..),
  PrintedPage (..),
  Paper (..),
  resolvePages,
  fallbackLayout,
  renderMarkdown,
  longDate,
) where

import Aya.Json (snakeOptions)
import Aya.Types
import Data.Aeson (ToJSON (..), genericToJSON)
import Data.List (nubBy, sortOn)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time
import GHC.Generics (Generic)

data PrintedSource = PrintedSource
  { name :: Text
  , title :: Text
  , url :: Text
  , note :: Text
  }
  deriving stock (Show, Generic)

instance ToJSON PrintedSource where
  toJSON = genericToJSON snakeOptions

-- | 稿件配图：出版目录里的相对路径、图片来源（媒体名）与像素尺寸。
data PrintedImage = PrintedImage
  { file :: Text
  , credit :: Text
  , width :: Int
  , height :: Int
  }
  deriving stock (Show, Generic)

instance ToJSON PrintedImage where
  toJSON = genericToJSON snakeOptions

-- | 版面上的一篇稿件。
data Printed = Printed
  { role :: Text
  , kicker :: Maybe Text
  , headline :: Text
  , subheadline :: Maybe Text
  , dateline :: Text
  , lead :: Text
  , body :: [Text]
  , background :: Maybe Text
  , region :: Text
  , sources :: [PrintedSource]
  , image :: Maybe PrintedImage
  }
  deriving stock (Show, Generic)

instance ToJSON Printed where
  toJSON = genericToJSON snakeOptions

data PrintedPage = PrintedPage
  { number :: Int
  , board :: Text
  , stories :: [Printed]
  -- ^ 消息，第一条是本版头条（第一版则是全报头条）。
  , briefs :: [Printed]
  , reserve :: [Printed]
  -- ^ 候补简讯：建议放在本版、但主编没有用的稿件，按重要性排列。排版时在排得下的前提下补进简讯栏，填满版面。
  }
  deriving stock (Show, Generic)

instance ToJSON PrintedPage where
  toJSON = genericToJSON snakeOptions

-- | 一期报纸。
data Paper = Paper
  { masthead :: Text
  , subtitle :: Text
  , dateText :: Text
  , editor :: Text
  , commentaryTitle :: Text
  , commentary :: [Text]
  , pages :: [PrintedPage]
  , colophon :: [Text]
  }
  deriving stock (Show, Generic)

instance ToJSON Paper where
  toJSON = genericToJSON snakeOptions

-- | 按版次排好、去掉空版、编好版号的版面。
resolvePages :: Map.Map Text Filed -> Map.Map Text Item -> Layout -> [PrintedPage]
resolvePages filed items layout =
  zipWith number [1 ..] (filter nonEmpty (map toPage ordered))
 where
  order name = fromMaybe (length boards) (lookup name (zip (map fst boards) [0 :: Int ..]))
  ordered = sortOn (\page -> order page.board) layout.pages
  toPage page =
    let printed = mapMaybe (resolve filed items) page.stories
        (briefs, stories) = (filter ((== "简讯") . (.role)) printed, filter ((/= "简讯") . (.role)) printed)
     in PrintedPage{number = 0, board = page.board, stories = sortOn (\p -> if p.role == "头条" then 0 else 1 :: Int) stories, briefs, reserve = reserveFor page.board}
  nonEmpty page = not (null page.stories && null page.briefs)
  used = Set.fromList (concatMap (.refs) (concatMap (.stories) layout.pages))
  unused = sortOn (\f -> Down f.story.importance) [f | f <- Map.elems filed, not (Set.member f.storyId used)]
  reserveFor board
    | board == "要闻" = []
    | otherwise = mapMaybe (resolve filed items . asBrief) [f | f <- unused, f.story.board == board]
  asBrief f =
    Placement
      { refs = [f.storyId]
      , role = "简讯"
      , kicker = Nothing
      , headline = Nothing
      , subheadline = Nothing
      , dateline = Nothing
      , lead = Nothing
      , body = Nothing
      , background = Nothing
      , extraSources = Nothing
      }
  number n page = page{number = n}

-- | 一篇编排：以第一篇引用的稿件为底，套上主编的改写，合并全部引用稿件的来源。
resolve :: Map.Map Text Filed -> Map.Map Text Item -> Placement -> Maybe Printed
resolve filed items placement = do
  let referenced = mapMaybe (`Map.lookup` filed) placement.refs
  base <- (.story) <$> safeHead referenced
  let refs = nubBy (\a b -> a.itemId == b.itemId) (concatMap (\f -> f.story.sources) referenced <> fromMaybe [] placement.extraSources)
  pure
    Printed
      { role = placement.role
      , kicker = orElse placement.kicker base.kicker
      , headline = fromMaybe base.headline placement.headline
      , subheadline = orElse placement.subheadline base.subheadline
      , dateline = fromMaybe base.dateline placement.dateline
      , lead = fromMaybe base.lead placement.lead
      , body = if placement.role == "简讯" then [] else fromMaybe base.body placement.body
      , background = if placement.role == "简讯" then Nothing else orElse placement.background base.background
      , region = base.region
      , sources = mergeByMedia (mapMaybe printedSource refs)
      , image = Nothing
      }
 where
  orElse (Just x) _ = Just x
  orElse Nothing y = y
  printedSource ref = do
    item <- Map.lookup ref.itemId items
    pure PrintedSource{name = item.sourceName, title = item.title, url = item.url, note = ref.note}

-- | 同一家媒体的几条报道合并成一条：链接取第一条，说法用分号连起来。
mergeByMedia :: [PrintedSource] -> [PrintedSource]
mergeByMedia sources =
  [ PrintedSource
      { name = first.name
      , title = first.title
      , url = first.url
      , note = T.intercalate "；" (filter (not . T.null) (nubOrdText [x.note | x <- sources, x.name == first.name]))
      }
  | first <- firstOfEach sources
  ]
 where
  firstOfEach = foldr (\x acc -> x : filter (\y -> y.name /= x.name) acc) []
  nubOrdText = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

safeHead :: [a] -> Maybe a
safeHead (x : _) = Just x
safeHead [] = Nothing

-- | 主编没有交稿时，按分区编辑建议的版面直接拼版：最重要的一篇作头条，其余重要的进要闻版。
fallbackLayout :: [Filed] -> Layout
fallbackLayout filed =
  Layout
    { commentaryTitle = "编者按"
    , commentary = ["主编今天没有按时交稿，本期由各分区编辑的稿件按建议版面直接拼版。"]
    , pages = front : [Page{board = name, stories = [place Nothing f | f <- rest, f.story.board == name]} | (name, _) <- drop 1 boards]
    }
 where
  ranked = sortOn (\f -> Down f.story.importance) filed
  (top, rest) = splitAt 4 ranked
  front = Page{board = "要闻", stories = zipWith (\i f -> place (Just (if i == (0 :: Int) then "头条" else "消息")) f) [0 ..] top}
  place chosen f =
    Placement
      { refs = [f.storyId]
      , role = fromMaybe (if f.story.kind == "简讯" then "简讯" else "消息") chosen
      , kicker = Nothing
      , headline = Nothing
      , subheadline = Nothing
      , dateline = Nothing
      , lead = Nothing
      , body = Nothing
      , background = Nothing
      , extraSources = Nothing
      }

-- | Markdown 版。
renderMarkdown :: Paper -> Text
renderMarkdown paper =
  T.unlines $
    [ "# " <> paper.masthead
    , ""
    , "**" <> paper.dateText <> "** · " <> paper.subtitle <> " · 主编：" <> paper.editor
    , ""
    ]
      <> concatMap page paper.pages
      <> ["## " <> paper.commentaryTitle, ""]
      <> concatMap (\p -> [p, ""]) paper.commentary
      <> ["——射命丸文", "", "---", "", "### 本期说明", ""]
      <> map ("- " <>) paper.colophon
 where
  page p =
    ["## 第" <> tshow p.number <> "版 · " <> p.board, ""]
      <> concatMap story p.stories
      <> (if null p.briefs then [] else ["### 简讯", ""] <> concatMap brief p.briefs)
  story s =
    maybe [] (\k -> ["*" <> k <> "*"]) s.kicker
      <> ["### " <> (if s.role == "头条" then "【头条】" else "") <> s.headline]
      <> maybe [] (\sub -> ["**" <> sub <> "**"]) s.subheadline
      <> maybe [] (\img -> ["", "![图：" <> img.credit <> "](" <> img.file <> ")"]) s.image
      <> ["", "**本报" <> s.dateline <> "综合电**　" <> s.lead, ""]
      <> concatMap (\p -> [p, ""]) s.body
      <> maybe [] (\b -> [b, ""]) s.background
      <> sourceLines s
      <> [""]
  brief s = ["- **" <> s.headline <> "**　" <> s.lead <> " " <> T.intercalate " " [link src | src <- s.sources]] <> [""]
  sourceLines s
    | length s.sources > 1 =
        ["> **各方说法**"] <> ["> **" <> src.name <> "**：" <> (if T.null src.note then "" else src.note <> " ") <> link src | src <- s.sources]
    | otherwise = ["> 来源：" <> T.intercalate "　" ["**" <> src.name <> "** " <> link src | src <- s.sources]]
  link src = "[" <> escape src.title <> "](" <> src.url <> ")"
  escape = T.replace "[" "［" . T.replace "]" "］"

-- | “2026年12月11日 星期五”。
longDate :: Day -> Text
longDate day =
  T.pack (formatTime defaultTimeLocale "%Y年%-m月%-d日" day) <> " " <> weekday
 where
  weekday = case dayOfWeek day of
    Monday -> "星期一"
    Tuesday -> "星期二"
    Wednesday -> "星期三"
    Thursday -> "星期四"
    Friday -> "星期五"
    Saturday -> "星期六"
    Sunday -> "星期日"

tshow :: (Show a) => a -> Text
tshow = T.pack . show
