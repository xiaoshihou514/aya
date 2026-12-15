{-# LANGUAGE RecordWildCards #-}

{- | 一期报纸的基础信息：主编交版之后，全部内容都放进 'Edition'，流水线的各步只读写它。

* 'Article' 是版面上的一篇稿件，自带全部来源（媒体名、原标题、链接），不再依赖分区稿件与条目编号；
* 'Section' 是一个新闻版面，'Opinion' 是评论（本报评论与短评，合起来占一版），'Feature' 是单独占一版的深度报道；
* 'colophon' 是“本期说明”，各步骤把自己的模型、用量与问题记录追加进去。

由主编的编排生成基础信息见 "Aya.Assemble"。'Edition' 以 JSON 存盘（@edition.base.json@、@edition.json@ 等），可以单独重跑某一步或重新排版。
'traverseTexts' 按统一的编号遍历全部正文文字，语言编辑用它逐段改稿。
-}
module Aya.Edition (
  -- * 基础信息
  Edition (..),
  Section (..),
  Article (..),
  Citation (..),
  Picture (..),
  Opinion (..),
  Feature (..),
  Chapter (..),
  Milestone (..),

  -- * 查找与改写
  allArticles,
  printedArticles,
  overArticles,
  traverseTexts,
  Passage (..),
  passages,
  applyPassages,
  unitOf,
  isBrief,
  setArticleImage,
  setFeatureImage,
) where

import Aya.Json (snakeOptions)
import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Functor.Const (Const (..))
import Data.Functor.Identity (Identity (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day)
import GHC.Generics (Generic)

--------------------------------------------------------------------------------
-- 类型
--------------------------------------------------------------------------------

-- | 一条来源：媒体、原标题、链接，以及这家媒体的角度。来自当日采集的条目时带条目编号。
data Citation = Citation
  { media :: Text
  , title :: Text
  , url :: Text
  , note :: Text
  , itemId :: Maybe Text
  }
  deriving stock (Show, Eq, Generic)

-- | 配图：出版目录里的相对路径、图片来源（媒体名）与像素尺寸。
data Picture = Picture
  { file :: Text
  , credit :: Text
  , width :: Int
  , height :: Int
  }
  deriving stock (Show, Generic)

-- | 版面上的一篇稿件。
data Article = Article
  { articleId :: Text
  -- ^ 本期内唯一，例如 A07；候补简讯是 R03。
  , role :: Text
  -- ^ 头条、消息或简讯。
  , kicker :: Maybe Text
  , headline :: Text
  , subheadline :: Maybe Text
  , dateline :: Text
  , lead :: Text
  , body :: [Text]
  , background :: Maybe Text
  , editorNote :: Maybe Text
  -- ^ 编者按，由“编辑部理念”一步添加。
  , region :: Text
  , importance :: Int
  , suggestedBoard :: Maybe Text
  -- ^ 分区编辑建议的版面，调整版面时用来安置撤下的稿件。
  , refs :: [Text]
  -- ^ 出自哪些分区稿件。
  , sources :: [Citation]
  , image :: Maybe Picture
  }
  deriving stock (Show, Generic)

-- | 一个新闻版面。@articles@ 按版面上的先后排列，第一篇是本版头条；简讯的 @role@ 是“简讯”。
data Section = Section
  { board :: Text
  , articles :: [Article]
  , reserve :: [Article]
  -- ^ 候补简讯：建议放在本版、但主编没有用的稿件，按重要性排列。排版时版面有空余才补进简讯栏。
  }
  deriving stock (Show, Generic)

-- | 一篇评论：本报评论（“东亚时评”）或配某篇稿件的短评。
data Opinion = Opinion
  { column :: Text
  , title :: Text
  , byline :: Text
  , paragraphs :: [Text]
  , subject :: Maybe Text
  -- ^ 短评所评稿件的编号；本报评论没有。
  }
  deriving stock (Show, Generic)

-- | 深度报道的一节。
data Chapter = Chapter
  { heading :: Text
  , paragraphs :: [Text]
  }
  deriving stock (Show, Generic)

-- | 大事记的一条。
data Milestone = Milestone
  { date :: Text
  , event :: Text
  }
  deriving stock (Show, Generic)

-- | 深度报道，单独占一版。
data Feature = Feature
  { board :: Text
  , page :: Int
  -- ^ 排在第几版。
  , topic :: Text
  , kicker :: Maybe Text
  , headline :: Text
  , subheadline :: Maybe Text
  , summary :: Text
  -- ^ 提要，放在标题下面。
  , chapters :: [Chapter]
  , timeline :: [Milestone]
  , related :: [Text]
  -- ^ 本期相关稿件的编号。
  , sources :: [Citation]
  , byline :: Text
  , image :: Maybe Picture
  }
  deriving stock (Show, Generic)

-- | 一期报纸的基础信息。
data Edition = Edition
  { day :: Day
  , sections :: [Section]
  -- ^ 按版次排列，第一个是要闻版。
  , opinions :: [Opinion]
  , features :: [Feature]
  , colophon :: [Text]
  }
  deriving stock (Show, Generic)

instance ToJSON Citation where toJSON = genericToJSON snakeOptions
instance FromJSON Citation where parseJSON = genericParseJSON snakeOptions
instance ToJSON Picture where toJSON = genericToJSON snakeOptions
instance FromJSON Picture where parseJSON = genericParseJSON snakeOptions
instance ToJSON Article where toJSON = genericToJSON snakeOptions
instance FromJSON Article where parseJSON = genericParseJSON snakeOptions
instance ToJSON Section where toJSON = genericToJSON snakeOptions
instance FromJSON Section where parseJSON = genericParseJSON snakeOptions
instance ToJSON Opinion where toJSON = genericToJSON snakeOptions
instance FromJSON Opinion where parseJSON = genericParseJSON snakeOptions
instance ToJSON Chapter where toJSON = genericToJSON snakeOptions
instance FromJSON Chapter where parseJSON = genericParseJSON snakeOptions
instance ToJSON Milestone where toJSON = genericToJSON snakeOptions
instance FromJSON Milestone where parseJSON = genericParseJSON snakeOptions
instance ToJSON Feature where toJSON = genericToJSON snakeOptions
instance FromJSON Feature where parseJSON = genericParseJSON snakeOptions
instance ToJSON Edition where toJSON = genericToJSON snakeOptions
instance FromJSON Edition where parseJSON = genericParseJSON snakeOptions

isBrief :: Article -> Bool
isBrief article = article.role == "简讯"

setArticleImage :: Maybe Picture -> Article -> Article
setArticleImage picture Article{..} = Article{image = picture, ..}

setFeatureImage :: Maybe Picture -> Feature -> Feature
setFeatureImage picture Feature{..} = Feature{image = picture, ..}

--------------------------------------------------------------------------------
-- 查找与改写
--------------------------------------------------------------------------------

-- | 全部稿件，包括候补简讯。
allArticles :: Edition -> [Article]
allArticles edition = concatMap (\s -> s.articles <> s.reserve) edition.sections

-- | 版面上的稿件（不含候补）。
printedArticles :: Edition -> [Article]
printedArticles edition = concatMap (.articles) edition.sections

-- | 逐篇改写全部稿件（包括候补简讯）。
overArticles :: (Article -> Article) -> Edition -> Edition
overArticles f edition =
  edition{sections = [s{articles = map f s.articles, reserve = map f s.reserve} | s <- edition.sections]}

{- | 按统一的编号遍历全部正文文字。编号形如：

* 稿件：@A07.headline@、@A07.lead@、@A07.body.2@、@A07.note@（编者按）、@A07.source.1@（来源说明）；
* 评论：@O1.title@、@O1.p.3@；
* 深度报道：@F1.headline@、@F1.summary@、@F1.c2.heading@、@F1.c2.p.1@、@F1.t4@（大事记）。

序号从 1 开始。电头与地区不在其中。
-}
traverseTexts :: forall f. (Applicative f) => (Text -> Text -> f Text) -> Edition -> f Edition
traverseTexts visit edition =
  (\sections opinions features -> edition{sections, opinions, features})
    <$> traverse section edition.sections
    <*> traverse opinion (zip [1 :: Int ..] edition.opinions)
    <*> traverse feature (zip [1 :: Int ..] edition.features)
 where
  at :: Text -> Text -> Text -> f Text
  at unit field = visit (unit <> "." <> field)
  maybeAt unit field = traverse (at unit field)
  indexed :: Text -> Text -> [Text] -> f [Text]
  indexed unit field = traverse (\(i, t) -> at unit (field <> "." <> tshow i) t) . zip [1 :: Int ..]
  section s = (\articles reserve -> s{articles, reserve}) <$> traverse article s.articles <*> traverse article s.reserve
  article a =
    let u = a.articleId
     in (\kicker headline subheadline lead body background editorNote sources -> a{kicker, headline, subheadline, lead, body, background, editorNote, sources})
          <$> maybeAt u "kicker" a.kicker
          <*> at u "headline" a.headline
          <*> maybeAt u "subheadline" a.subheadline
          <*> at u "lead" a.lead
          <*> indexed u "body" a.body
          <*> maybeAt u "background" a.background
          <*> maybeAt u "note" a.editorNote
          <*> citations u a.sources
  citations u = traverse (\(i, c) -> (\note -> c{note}) <$> (if T.null c.note then pure c.note else at u ("source." <> tshow i) c.note)) . zip [1 :: Int ..]
  opinion (i, o) =
    let u = "O" <> tshow i
     in (\title paragraphs -> o{title, paragraphs}) <$> at u "title" o.title <*> indexed u "p" o.paragraphs
  feature (i, x) =
    let u = "F" <> tshow i
     in (\kicker headline subheadline summary chapters timeline sources -> x{kicker, headline, subheadline, summary, chapters, timeline, sources})
          <$> maybeAt u "kicker" x.kicker
          <*> at u "headline" x.headline
          <*> maybeAt u "subheadline" x.subheadline
          <*> at u "summary" x.summary
          <*> traverse (chapter u) (zip [1 :: Int ..] x.chapters)
          <*> traverse (\(j, m) -> (\event -> m{event}) <$> at u ("t" <> tshow j) m.event) (zip [1 :: Int ..] x.timeline)
          <*> citations u x.sources
  chapter u (j, c) =
    let prefix = "c" <> tshow j
     in (\heading paragraphs -> c{heading, paragraphs}) <$> at u (prefix <> ".heading") c.heading <*> indexed u (prefix <> ".p") c.paragraphs

-- | 一段文字及其编号。
data Passage = Passage
  { ref :: Text
  , text :: Text
  }
  deriving stock (Show)

passages :: Edition -> [Passage]
passages = getConst . traverseTexts (\ref text -> Const [Passage{ref, text}])

-- | 按编号替换文字；没有给出的保持原样。
applyPassages :: Map.Map Text Text -> Edition -> Edition
applyPassages replacements = runIdentity . traverseTexts (\ref text -> Identity (Map.findWithDefault text ref replacements))

-- | 编号所属的单位：稿件、评论或深度报道的编号。
unitOf :: Text -> Text
unitOf = T.takeWhile (/= '.')

--------------------------------------------------------------------------------
-- 辅助
--------------------------------------------------------------------------------

tshow :: (Show a) => a -> Text
tshow = T.pack . show
