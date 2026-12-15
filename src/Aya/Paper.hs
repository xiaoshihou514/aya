{- | 成品报纸：把基础信息（'Edition'）编成版面，交给排版，并输出 Markdown。

排版用的 @paper.json@ 是这里的 'Paper' 直接编码而来，见 "Aya.Typst"。新闻版的消息与简讯分开列出；
评论（本报评论与短评）合成一版，深度报道单独占一版，都按配置插在指定的版次。
-}
module Aya.Paper (
  Paper (..),
  PaperPage (..),
  paperOf,
  renderMarkdown,
  longDate,
) where

import Aya.Edition
import Aya.Json (snakeOptions)
import Data.Aeson (ToJSON (..), genericToJSON, object, (.=))
import Data.List (partition, sortOn)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time
import GHC.Generics (Generic)

-- | 一版：新闻版、评论版或深度报道版。
data PaperPage
  = NewsPage
      { number :: Int
      , board :: Text
      , stories :: [Article]
      -- ^ 消息，第一条是本版头条（第一版则是全报头条）。
      , briefs :: [Article]
      , reserve :: [Article]
      -- ^ 候补简讯，排版时在排得下的前提下补进简讯栏。
      }
  | OpinionPage
      { number :: Int
      , board :: Text
      , opinions :: [Opinion]
      -- ^ 第一篇是本报评论，其余是短评。
      }
  | FeaturePage
      { number :: Int
      , board :: Text
      , feature :: Feature
      }
  deriving stock (Show)

instance ToJSON PaperPage where
  toJSON = \case
    NewsPage{number, board, stories, briefs, reserve} ->
      object ["kind" .= ("news" :: Text), "number" .= number, "board" .= board, "stories" .= stories, "briefs" .= briefs, "reserve" .= reserve]
    OpinionPage{number, board, opinions} ->
      object ["kind" .= ("opinion" :: Text), "number" .= number, "board" .= board, "opinions" .= opinions]
    FeaturePage{number, board, feature} ->
      object ["kind" .= ("feature" :: Text), "number" .= number, "board" .= board, "feature" .= feature]

-- | 一期报纸。
data Paper = Paper
  { masthead :: Text
  , subtitle :: Text
  , dateText :: Text
  , editor :: Text
  , pages :: [PaperPage]
  , opinions :: [Opinion]
  , colophon :: [Text]
  }
  deriving stock (Show, Generic)

instance ToJSON Paper where
  toJSON = genericToJSON snakeOptions

{- | 编版：新闻版按版次；评论版（有短评时；只有一篇本报评论就排在头版底部）与深度报道各占一版，插在配置的版次（至少是第二版），
然后统一编号。@opinionBoard@、@opinionPage@ 是评论版的版名与版次。
-}
paperOf :: Text -> Text -> Text -> [Text] -> Text -> Int -> Edition -> Paper
paperOf masthead subtitle editor extraColophon opinionBoard opinionPage edition =
  Paper
    { masthead
    , subtitle
    , dateText = longDate edition.day
    , editor
    , pages = zipWith renumber [1 ..] (foldl insert news (sortOn fst special))
    , opinions = edition.opinions
    , colophon = edition.colophon <> extraColophon
    }
 where
  news =
    [ NewsPage{number = 0, board = s.board, stories, briefs, reserve = s.reserve}
    | s <- edition.sections
    , let (briefs, stories) = partition isBrief s.articles
    ]
  -- 要插进新闻版之间的版面与它们的版次；版次小的先插，后插的位置才对。
  special =
    [(opinionPage, OpinionPage{number = 0, board = opinionBoard, opinions = edition.opinions}) | length edition.opinions > 1]
      <> [(f.page, FeaturePage{number = 0, board = f.board, feature = f}) | f <- edition.features]
  insert pages (position, page) =
    let (before, after) = splitAt (max 1 (position - 1)) pages
     in before <> [page] <> after
  renumber n = \case
    page@NewsPage{} -> page{number = n}
    page@OpinionPage{} -> page{number = n}
    page@FeaturePage{} -> page{number = n}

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
      <> ["---", "", "### 本期说明", ""]
      <> map ("- " <>) paper.colophon
 where
  page = \case
    NewsPage{number, board, stories, briefs} ->
      ["## 第" <> tshow number <> "版 · " <> board, ""]
        <> concatMap story stories
        <> (if null briefs then [] else ["### 简讯", ""] <> concatMap brief briefs)
    OpinionPage{number, board, opinions} -> ["## 第" <> tshow number <> "版 · " <> board, ""] <> concatMap opinion opinions
    FeaturePage{number, board, feature} -> ["## 第" <> tshow number <> "版 · " <> board, ""] <> featureLines feature
  story s =
    maybe [] (\k -> ["*" <> k <> "*"]) s.kicker
      <> ["### " <> (if s.role == "头条" then "【头条】" else "") <> s.headline]
      <> maybe [] (\sub -> ["**" <> sub <> "**"]) s.subheadline
      <> maybe [] (\img -> ["", "![图：" <> img.credit <> "](" <> img.file <> ")"]) s.image
      <> maybe [] (\n -> ["", "> **编者按**　" <> n]) s.editorNote
      <> ["", "**本报" <> s.dateline <> "综合电**　" <> s.lead, ""]
      <> concatMap (\p -> [p, ""]) s.body
      <> maybe [] (\b -> [b, ""]) s.background
      <> sourceLines s.sources
      <> [""]
  brief s = ["- **" <> s.headline <> "**　" <> s.lead <> " " <> T.intercalate " " (map link s.sources)] <> [""]
  sourceLines sources
    | length sources > 1 =
        ["> **各方说法**"] <> ["> **" <> c.media <> "**：" <> (if T.null c.note then "" else c.note <> " ") <> link c | c <- sources]
    | otherwise = ["> 来源：" <> T.intercalate "　" ["**" <> c.media <> "** " <> link c | c <- sources]]
  featureLines f =
    maybe [] (\k -> ["*" <> k <> "*"]) f.kicker
      <> ["### " <> f.headline]
      <> maybe [] (\sub -> ["**" <> sub <> "**"]) f.subheadline
      <> maybe [] (\img -> ["", "![图：" <> img.credit <> "](" <> img.file <> ")"]) f.image
      <> ["", "*" <> f.byline <> "*", "", "> " <> f.summary, ""]
      <> concat [["#### " <> c.heading, ""] <> concatMap (\p -> [p, ""]) c.paragraphs | c <- f.chapters]
      <> (if null f.timeline then [] else ["#### 大事记", ""] <> ["- **" <> m.date <> "**　" <> m.event | m <- f.timeline] <> [""])
      <> ["#### 参考材料", ""]
      <> ["- " <> c.media <> "：" <> link c <> (if T.null c.note then "" else "（" <> c.note <> "）") | c <- f.sources]
      <> [""]
  opinion o =
    ["### " <> o.column <> "｜" <> o.title, ""]
      <> ["*评" <> where' <> "《" <> a.headline <> "》*" | Just identifier <- [o.subject], (where', a) <- take 1 (located identifier)]
      <> [""]
      <> concatMap (\p -> [p, ""]) o.paragraphs
      <> ["——" <> o.byline, ""]
  -- 一篇稿件在第几版。
  located identifier =
    [ ("第" <> tshow number <> "版", a)
    | NewsPage{number, stories, briefs} <- paper.pages
    , a <- stories <> briefs
    , a.articleId == identifier
    ]
  link c = "[" <> escape c.title <> "](" <> c.url <> ")"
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
