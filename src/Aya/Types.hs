-- | 新闻源、条目与稿件的类型。
module Aya.Types (
  -- * 新闻源
  Ring (..),
  Fetcher (..),
  Source (..),
  SourceFile (..),

  -- * 条目
  Item (..),

  -- * 稿件
  SourceRef (..),
  Story (..),
  Filed (..),

  -- * 分区与版面（来自配置）
  Desk (..),
  Board (..),

  -- * 主编的编排
  Placement (..),
  Page (..),
  Layout (..),
) where

import Aya.Json (configOptions, fieldOptions, snakeOptions)
import Data.Aeson
import Data.Text (Text)
import Data.Time (Day, UTCTime)
import GHC.Generics (Generic)

--------------------------------------------------------------------------------
-- 新闻源
--------------------------------------------------------------------------------

-- | 主体（东北亚、东南亚、中亚）还是外围（其他地区，只挑与这些地区相关的）。
data Ring = Core | Outer
  deriving stock (Eq, Ord, Show)

instance FromJSON Ring where
  parseJSON = withText "Ring" \case
    "core" -> pure Core
    "outer" -> pure Outer
    other -> fail ("未知的 ring：" <> show other)

instance ToJSON Ring where
  toJSON Core = "core"
  toJSON Outer = "outer"

-- | 怎么从一个源取到条目。
data Fetcher
  = -- | RSS、Atom 或 RDF。
    Rss
  | {- | 网页里匹配正则的链接，锚文字作标题。@follow@ 匹配的链接先跟进一层
    （电子版的各个版面），最多 @maxFollow@ 页。
    -}
    Links {linkPattern :: Text, followPattern :: Maybe Text, maxFollow :: Int}
  | -- | 央视新闻的 JSONP 接口。
    Cctv
  deriving stock (Show)

data Source = Source
  { sourceId :: Text
  , name :: Text
  , region :: Text
  , lang :: Text
  , url :: Text
  , ring :: Ring
  , fetcher :: Fetcher
  , note :: Maybe Text
  }
  deriving stock (Show)

instance FromJSON Source where
  parseJSON = withObject "Source" \o -> do
    kind <- o .: "kind"
    fetcher <- case kind :: Text of
      "rss" -> pure Rss
      "links" -> Links <$> o .: "link" <*> o .:? "follow" <*> o .:? "maxFollow" .!= 5
      "cctv" -> pure Cctv
      other -> fail ("未知的 kind：" <> show other)
    Source
      <$> o .: "id"
      <*> o .: "name"
      <*> o .: "region"
      <*> o .: "lang"
      <*> o .: "url"
      <*> o .: "ring"
      <*> pure fetcher
      <*> o .:? "note"

-- | 源列表文件。
newtype SourceFile = SourceFile [Source]

instance FromJSON SourceFile where
  parseJSON = withObject "SourceFile" \o -> SourceFile <$> o .: "sources"

--------------------------------------------------------------------------------
-- 条目
--------------------------------------------------------------------------------

-- | 采集到的一条新闻。
data Item = Item
  { itemId :: Text
  , sourceId :: Text
  , sourceName :: Text
  , region :: Text
  , ring :: Ring
  , lang :: Text
  , title :: Text
  , url :: Text
  , published :: Maybe UTCTime
  -- ^ 源给出的发布时间。
  , day :: Maybe Day
  -- ^ 只知道日期时（例如从链接里读出的日期）。
  , summary :: Text
  }
  deriving stock (Show, Generic)

instance ToJSON Item where
  toJSON = genericToJSON fieldOptions

instance FromJSON Item where
  parseJSON = genericParseJSON fieldOptions

--------------------------------------------------------------------------------
-- 稿件
--------------------------------------------------------------------------------

-- | 稿件引用的一条报道，及这家媒体的角度。
data SourceRef = SourceRef
  { itemId :: Text
  , note :: Text
  }
  deriving stock (Show, Generic)

instance FromJSON SourceRef where
  parseJSON = withObject "SourceRef" \o -> SourceRef <$> o .: "item_id" <*> o .:? "note" .!= ""

instance ToJSON SourceRef where
  toJSON = genericToJSON snakeOptions

{- | 一篇稿件，按消息的结构写：标题（引题、主题、副题）、电头、导语、主体、背景。
简讯只有导语，主体为空。
-}
data Story = Story
  { kicker :: Maybe Text
  -- ^ 引题。
  , headline :: Text
  -- ^ 主题。
  , subheadline :: Maybe Text
  -- ^ 副题。
  , dateline :: Text
  -- ^ 电头里的“地点+月日”，例如“东京12月10日”。
  , lead :: Text
  -- ^ 导语。
  , body :: [Text]
  -- ^ 主体的各段。
  , background :: Maybe Text
  , kind :: Text
  -- ^ 体裁：消息或简讯。
  , board :: Text
  -- ^ 建议的版面。
  , region :: Text
  -- ^ 涉及的国家或地区。
  , importance :: Int
  , sources :: [SourceRef]
  , followUp :: Maybe Text
  -- ^ 续报：相对前几期报道的新进展。
  }
  deriving stock (Show, Generic)

instance FromJSON Story where
  parseJSON = withObject "Story" \o ->
    Story
      <$> o .:? "kicker"
      <*> o .: "headline"
      <*> o .:? "subheadline"
      <*> o .: "dateline"
      <*> o .: "lead"
      <*> o .:? "body" .!= []
      <*> o .:? "background"
      <*> o .:? "kind" .!= "消息"
      <*> o .:? "board" .!= "时政外交"
      <*> o .:? "region" .!= ""
      <*> o .:? "importance" .!= 3
      <*> o .: "sources"
      <*> o .:? "follow_up"

instance ToJSON Story where
  toJSON = genericToJSON snakeOptions

-- | 分区编辑交来的一篇稿件，带稿件编号。
data Filed = Filed
  { storyId :: Text
  , desk :: Text
  , story :: Story
  }
  deriving stock (Show, Generic)

instance FromJSON Filed where
  parseJSON = genericParseJSON fieldOptions

instance ToJSON Filed where
  toJSON = genericToJSON fieldOptions

--------------------------------------------------------------------------------
-- 版面
--------------------------------------------------------------------------------

{- | 一个分区：负责哪些地区的源，关注什么。@code@ 用作稿件编号的前缀。
外围分区（@ring = "outer"@）负责全部外围源，不看 @regions@。@rules@ 是本分区特有的选稿规则，可省略。
@keywords@ 也可省略：其他地区的主体源里，标题提到其中之一的条目也交给本分区（按内容派稿，
例如台湾媒体报道冲绳的稿件也交给日本分区）。
-}
data Desk = Desk
  { name :: Text
  , code :: Text
  , regions :: [Text]
  , ring :: Ring
  , focus :: Text
  , rules :: Maybe [Text]
  , keywords :: Maybe [Text]
  }
  deriving stock (Show, Generic)

instance FromJSON Desk where
  parseJSON = genericParseJSON configOptions

{- | 一个版面：版名、分工与选稿标准。配置里按版次排列，第一个是要闻版。
@outer@ 的版面只收外围分区的稿件（国际视野），其余版面只收主体分区的稿件。
-}
data Board = Board
  { name :: Text
  , duty :: Text
  -- ^ 一句话的分工，写进分区编辑与主编的提示词。
  , criteria :: [Text]
  -- ^ 选稿标准，逐条列出：什么稿件该上这一版，什么不上，排序先看什么。
  , minStories :: Int
  , maxStories :: Int
  -- ^ 本版编排的篇数（含简讯）。
  , outer :: Bool
  }
  deriving stock (Show, Generic)

instance FromJSON Board where
  parseJSON = genericParseJSON configOptions

{- | 主编对一篇稿件的安排：引用一篇或几篇分区稿件，指定在版面上的角色，可以改写标题与正文。
引用几篇稿件时表示合并，此时必须给出合并后的主题、导语与主体。
-}
data Placement = Placement
  { refs :: [Text]
  , role :: Text
  -- ^ 头条、消息或简讯。
  , kicker :: Maybe Text
  , headline :: Maybe Text
  , subheadline :: Maybe Text
  , dateline :: Maybe Text
  , lead :: Maybe Text
  , body :: Maybe [Text]
  , background :: Maybe Text
  , extraSources :: Maybe [SourceRef]
  -- ^ 主编检索到、要补充进来的报道。
  }
  deriving stock (Show, Generic)

instance FromJSON Placement where
  parseJSON = genericParseJSON snakeOptions

instance ToJSON Placement where
  toJSON = genericToJSON snakeOptions

-- | 一个版面上的稿件，按版面上的先后排列。
data Page = Page
  { board :: Text
  , stories :: [Placement]
  }
  deriving stock (Show, Generic)

instance FromJSON Page where
  parseJSON = genericParseJSON snakeOptions

instance ToJSON Page where
  toJSON = genericToJSON snakeOptions

{- | 主编交来的整期编排。评论现在由“编辑部理念”一步撰写；旧版的 @editor.json@ 里
主编写的评论仍然读得进来。
-}
data Layout = Layout
  { commentaryTitle :: Maybe Text
  , commentary :: Maybe [Text]
  -- ^ 评论的各段。
  , pages :: [Page]
  }
  deriving stock (Show, Generic)

instance FromJSON Layout where
  parseJSON = genericParseJSON snakeOptions

instance ToJSON Layout where
  toJSON = genericToJSON snakeOptions
