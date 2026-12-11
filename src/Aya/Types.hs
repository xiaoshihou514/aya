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
  Section (..),
  Edition (..),
) where

import Aya.Json (fieldOptions, snakeOptions)
import Data.Aeson
import Data.Text (Text)
import Data.Time (Day, UTCTime)
import GHC.Generics (Generic)

--------------------------------------------------------------------------------
-- 新闻源
--------------------------------------------------------------------------------

-- | 主体（东亚、东南亚）还是外围（其他地区，只挑与东亚相关的）。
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

-- | 一条稿件：一个事件，可能综合多家媒体。
data Story = Story
  { title :: Text
  , summary :: Text
  , importance :: Int
  , sources :: [SourceRef]
  }
  deriving stock (Show, Generic)

instance FromJSON Story where
  parseJSON = withObject "Story" \o ->
    Story <$> o .: "title" <*> o .: "summary" <*> o .:? "importance" .!= 3 <*> o .: "sources"

instance ToJSON Story where
  toJSON = genericToJSON snakeOptions

-- | 日报的一个栏目。
data Section = Section
  { desk :: Text
  , stories :: [Story]
  }
  deriving stock (Show, Generic)

instance FromJSON Section where
  parseJSON = genericParseJSON snakeOptions

instance ToJSON Section where
  toJSON = genericToJSON snakeOptions

-- | 一期日报。
data Edition = Edition
  { editorial :: Text
  , headlines :: [Story]
  , sections :: [Section]
  , outsideView :: [Story]
  }
  deriving stock (Show, Generic)

instance FromJSON Edition where
  parseJSON = genericParseJSON snakeOptions

instance ToJSON Edition where
  toJSON = genericToJSON snakeOptions
