-- | 配置文件 aya.json。
module Aya.Config (
  Config (..),
  loadConfig,
  loadSources,
) where

import Aya.Json (fieldOptions)
import Aya.Llm (LlmConfig)
import Aya.Types (Source, SourceFile (..))
import Data.Aeson (FromJSON (..), eitherDecodeFileStrict, genericParseJSON)
import Data.Text (Text)
import GHC.Generics (Generic)

data Config = Config
  { llm :: LlmConfig
  , sourcesFile :: FilePath
  -- ^ 新闻源列表，相对于当前目录。
  , styleFile :: FilePath
  -- ^ 写作规范，放进编辑的系统提示词。
  , templateFile :: FilePath
  -- ^ Typst 报纸模板。
  , fetchImages :: Bool
  -- ^ 是否从原文网页取配图。
  , outputDir :: FilePath
  -- ^ 默认的输出位置：每期放在它下面以日期命名的目录里。
  , outputOverride :: Maybe FilePath
  -- ^ 命令行的 @--out@ 指定的输出目录，不从配置文件读。
  , windowHours :: Int
  -- ^ 只收这么多小时以内的条目。
  , fetchConcurrency :: Int
  , maxItemsPerSource :: Int
  , maxHeadlinesPerRun :: Int
  -- ^ 一次分区编辑最多看多少条标题；超过时拆成几次。
  , deskConcurrency :: Int
  -- ^ 同时运行的分区编辑数。
  , deskReadBudget :: Int
  -- ^ 每次分区编辑最多细读几篇正文。
  , editorReadBudget :: Int
  , articleChars :: Int
  -- ^ 细读时正文最多保留的字符数。
  , maxTurns :: Int
  -- ^ 一次智能体运行最多几轮模型请求。
  , agentTimeoutMinutes :: Int
  -- ^ 一次智能体运行的总时限，超时算作没有提交。
  , outerKeywords :: [Text]
  -- ^ 外围源的条目要提到其中之一才交给智能体。不区分大小写；纯拉丁字母的词按整词匹配。
  }
  deriving stock (Show, Generic)

instance FromJSON Config where
  parseJSON = genericParseJSON fieldOptions

loadConfig :: FilePath -> IO Config
loadConfig path = eitherDecodeFileStrict path >>= either (fail . (("读取配置 " <> path <> " 失败：") <>)) pure

loadSources :: FilePath -> IO [Source]
loadSources path = do
  decoded <- eitherDecodeFileStrict path
  case decoded of
    Left problem -> fail ("读取新闻源 " <> path <> " 失败：" <> problem)
    Right (SourceFile sources) -> pure sources
