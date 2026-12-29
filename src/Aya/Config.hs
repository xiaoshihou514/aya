{- | 配置文件 @aya.toml@。

键一律用下划线风格；写错或多余的键直接报错。流水线各步的设置各占一张表：
@[pipeline]@ 决定跑哪些步骤、按什么顺序，@[copyedit]@、@[ideology]@、@[feature]@ 分别是
语言编辑、编辑部理念与深度报道的设置。分区（@[[desks]]@）与版面（@[[boards]]@）也写在这里，
版面的选稿标准逐条列出。
-}
module Aya.Config (
  Config (..),
  Pipeline (..),
  HistoryConfig (..),
  PolicyConfig (..),
  CopyeditConfig (..),
  Replacement (..),
  IdeologyConfig (..),
  FeatureConfig (..),
  VideoConfig (..),
  BriefingConfig (..),
  DeepConfig (..),
  loadConfig,
  loadSources,
  frontBoard,
) where

import Aya.Json (configOptions)
import Aya.Llm (LlmConfig)
import Aya.Toml (decodeTomlFile)
import Aya.Types (Board (..), Desk, Source, SourceFile (..))
import Control.Monad (forM_, unless, when)
import Data.Aeson (FromJSON (..), eitherDecodeFileStrict, genericParseJSON)
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)

data Config = Config
  { llm :: LlmConfig
  , sourcesFile :: FilePath
  -- ^ 新闻源列表，相对于当前目录。
  , styleFile :: FilePath
  -- ^ 写作规范，放进各编辑的系统提示词。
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
  -- ^ 分区编辑与主编一次运行最多几轮模型请求。
  , agentTimeoutMinutes :: Int
  -- ^ 分区编辑与主编一次运行的总时限，超时算作没有提交。
  , stallSeconds :: Int
  -- ^ 模型这么多秒没有任何输出，就中断这次请求，接着已有的进度重试（最多两次）。
  , outerKeywords :: [Text]
  -- ^ 外围源的条目要提到其中之一才交给智能体。不区分大小写；纯拉丁字母的词按整词匹配。
  , newsValue :: [Text]
  -- ^ 分区编辑判断新闻价值的通用标准，逐条列出。
  , importanceScale :: [Text]
  -- ^ 稿件重要性（1 到 5）的打分标尺，逐条列出，写进分区编辑的提示词。
  , desks :: [Desk]
  , boards :: [Board]
  -- ^ 按版次排列，第一个是要闻版。
  , policy :: PolicyConfig
  , history :: HistoryConfig
  , pipeline :: Pipeline
  , copyedit :: CopyeditConfig
  , ideology :: IdeologyConfig
  , feature :: FeatureConfig
  , video :: VideoConfig
  }
  deriving stock (Show, Generic)

instance FromJSON Config where
  parseJSON = genericParseJSON configOptions

{- | 内容禁区：@rules@ 逐条写进所有编辑（分区编辑、主编、深度报道、编辑部、语言编辑）的提示词；
标题或摘要含 @exclude_keywords@ 的条目在采集时直接丢弃；@exclude_domains@ 是检索公开信息时不采信的网站。
采集哪些新闻源只由 @sources.json@ 决定，不用的源直接从那里删掉。
-}
data PolicyConfig = PolicyConfig
  { rules :: [Text]
  , excludeKeywords :: [Text]
  , excludeDomains :: [Text]
  -- ^ 带斜杠的按地址前缀匹配，否则按域名（含子域名）匹配。
  }
  deriving stock (Show, Generic)

instance FromJSON PolicyConfig where
  parseJSON = genericParseJSON configOptions

-- | 参考前几期，避免雷同。
data HistoryConfig = HistoryConfig
  { lookbackDays :: Int
  -- ^ 参考前几天的报纸；0 表示不参考。
  , dropSeenItems :: Bool
  -- ^ 采集时去掉前几期已经采集过的条目。
  , similarity :: Double
  -- ^ 标题与导语的字面重合度达到它，就标为疑似旧闻（0 到 1）。
  }
  deriving stock (Show, Generic)

instance FromJSON HistoryConfig where
  parseJSON = genericParseJSON configOptions

-- | 主编交版之后依次运行的步骤：@feature@（深度报道）、@ideology@（编辑部理念）、@copyedit@（语言编辑）。
newtype Pipeline = Pipeline {steps :: [Text]}
  deriving stock (Show, Generic)

instance FromJSON Pipeline where
  parseJSON = genericParseJSON configOptions

-- | 语言编辑：先按 @replace@ 做固定替换，再由模型逐版通读改稿。
data CopyeditConfig = CopyeditConfig
  { model :: Maybe Text
  , thinkingLevel :: Maybe Text
  -- ^ 覆盖思考强度。
  -- ^ 覆盖主模型，写成“提供商:模型”。
  , rules :: [Text]
  -- ^ 写作规范之外的改稿要求，逐条列出。
  , replace :: [Replacement]
  , concurrency :: Int
  -- ^ 同时改几版。
  , maxTurns :: Int
  , timeoutMinutes :: Int
  }
  deriving stock (Show, Generic)

instance FromJSON CopyeditConfig where
  parseJSON = genericParseJSON configOptions

-- | 固定替换：@from@ 一律换成 @to@。@to@ 里本来就包含 @from@ 时，已经是 @to@ 的地方不再替换。
data Replacement = Replacement
  { from :: Text
  , to :: Text
  }
  deriving stock (Show, Generic)

instance FromJSON Replacement where
  parseJSON = genericParseJSON configOptions

{- | 编辑部理念：本报的立场与方针。这一步按理念调整要闻版、加编者按，撰写本报评论与配稿件的短评。
评论合起来占一版（@board@、@page@）。
-}
data IdeologyConfig = IdeologyConfig
  { model :: Maybe Text
  , thinkingLevel :: Maybe Text
  -- ^ 覆盖思考强度。
  , statement :: Text
  -- ^ 办报理念，一段话。
  , principles :: [Text]
  -- ^ 编辑原则。
  , priorities :: [Text]
  -- ^ 优先关注的议题，按先后排列。
  , avoid :: [Text]
  -- ^ 不做的事。
  , column :: Text
  -- ^ 评论的栏目名。
  , byline :: Text
  -- ^ 评论的署名。
  , minChars :: Int
  , maxChars :: Int
  -- ^ 评论的字数范围。
  , editorNotes :: Int
  -- ^ 编者按最多几条；0 表示不加。
  , board :: Text
  -- ^ 评论版的版名。
  , page :: Int
  -- ^ 评论版排在第几版。
  , shortCommentaries :: Int
  -- ^ 短评的篇数：每篇配本期的一篇稿件；0 表示不写。
  , shortColumn :: Text
  -- ^ 短评的栏目名。
  , shortByline :: Text
  -- ^ 短评的署名。
  , shortMinChars :: Int
  , shortMaxChars :: Int
  -- ^ 每篇短评的字数范围。
  , searchBudget :: Int
  , readBudget :: Int
  -- ^ 写评论前查背景：最多检索几次、细读几个网页。
  , cliches :: [Text]
  -- ^ 评论与编者按里不许出现的车轱辘话，出现就退回重写。
  , rerankFront :: Bool
  -- ^ 是否按理念重排要闻版、改选头条。
  , maxTurns :: Int
  , timeoutMinutes :: Int
  }
  deriving stock (Show, Generic)

instance FromJSON IdeologyConfig where
  parseJSON = genericParseJSON configOptions

-- | 深度报道：选一个议题，检索公开信息，写成一篇有背景、有分析的长稿，单独占一版。
data FeatureConfig = FeatureConfig
  { model :: Maybe Text
  , thinkingLevel :: Maybe Text
  -- ^ 覆盖思考强度。
  , topic :: Maybe Text
  -- ^ 指定议题；不设置时由深度报道编辑从当期稿件里选。
  , candidates :: [Text]
  -- ^ 不指定议题时优先考虑的方向。
  , board :: Text
  -- ^ 版名。
  , page :: Int
  -- ^ 排在第几版。
  , byline :: Text
  -- ^ 署名。
  , minChars :: Int
  , maxChars :: Int
  , engines :: [Text]
  -- ^ 检索来源：@items@（当日采集的条目）、@news@（必应新闻）、@wikipedia@（维基百科）。
  , wikipediaLangs :: [Text]
  , newsMarket :: Text
  -- ^ 必应新闻的市场，例如 @zh-CN@、@en-US@。
  , searchBudget :: Int
  -- ^ 最多检索几次。
  , readBudget :: Int
  -- ^ 最多细读几个网页。
  , maxTurns :: Int
  , timeoutMinutes :: Int
  }
  deriving stock (Show, Generic)

instance FromJSON FeatureConfig where
  parseJSON = genericParseJSON configOptions

{- | 视频：出完报纸以后，按一期的产物做新闻简报与深度报告两个节目（@aya video@）。

画面、配音、合成都由视频框架“真真”（@zhenzhen@ 仓库）完成：它的命令行程序 @zz@ 在远程机器上运行，
经真真仓库的 @scripts/remote@ 调用、传文件、取回成片。音色、语速、读法词典写在真真的配置里，这里不重复。
-}
data VideoConfig = VideoConfig
  { programs :: [Text]
  -- ^ 做哪些节目：@briefing@（新闻简报）、@deep@（深度报告）。
  , zhenzhen :: FilePath
  -- ^ 真真仓库（本机），相对于当前目录。
  , remoteEnv :: Maybe FilePath
  -- ^ aya 自己的远程设置文件（换掉真真的 @~/.config/zhenzhen/remote.env@），里面的工作目录归 aya 独占，
  -- 出完片就清空。不写时用真真的设置与目录，不清。
  , remoteDir :: Text
  -- ^ 远程工作目录（真真的 @$ZZ_HOME@）下放每期素材与成片的目录，每期再按日期分开。
  , remoteConcurrency :: Int
  -- ^ 同时向远程机器发起的连接数上限（经跳板机，连接太多会被拒）。
  , styleFile :: FilePath
  -- ^ 播音稿规范，放进撰稿智能体的系统提示词。
  , speechBackend :: Text
  -- ^ 配音后端：@local@（在运行 zz 的远程机器上用处理器配音）或 @command@（用 @speech_command@ 起的工作进程，例如到实验室 GPU）。
  , speechCommand :: [Text]
  -- ^ @command@ 后端的启动命令（参数列表）；@$ZZ_ROOT@ 是远程的真真仓库。
  , look :: Maybe Text
  -- ^ 两个节目共用的画面风格（见 'lookNames'）；节目自己写了的优先，都不写时用真真的默认。
  , model :: Maybe Text
  , thinkingLevel :: Maybe Text
  , briefing :: BriefingConfig
  , deep :: DeepConfig
  }
  deriving stock (Show, Generic)

instance FromJSON VideoConfig where
  parseJSON = genericParseJSON configOptions

-- | 新闻简报：编导排串联单，撰稿按段分批写播音稿与画面。
data BriefingConfig = BriefingConfig
  { program :: Text
  -- ^ 节目名，上片头。
  , targetMinutes :: Double
  , tolerance :: Double
  -- ^ 时长允许偏差的比例。
  , maxSceneSeconds :: Double
  -- ^ 一个画面（一步）的配音不超过这么多秒。
  , imageBudget :: Int
  -- ^ 要闻撰稿最多从原文网页找几次图。
  , commonsImages :: Int
  -- ^ 原文网页的图不够时，按编导写的检索词从维基共享资源取几张资料照片（0 不用）。
  , footageClips :: Int
  -- ^ 每条稿件最多取几段实拍（原文网页的视频、央视分条视频；0 不用）。
  , look :: Maybe Text
  -- ^ 这个节目的画面风格（见 'lookNames'），简报一般用 @brief@。
  , model :: Maybe Text
  , thinkingLevel :: Maybe Text
  , maxTurns :: Int
  , timeoutMinutes :: Int
  }
  deriving stock (Show, Generic)

instance FromJSON BriefingConfig where
  parseJSON = genericParseJSON configOptions

-- | 深度报告：总编导定提纲，章节撰稿并行写各部分，统稿衔接与删重，核查逐句核对出处。
data DeepConfig = DeepConfig
  { program :: Text
  , targetMinutes :: Double
  , tolerance :: Double
  , maxSceneSeconds :: Double
  , outlineSearchBudget :: Int
  , outlineReadBudget :: Int
  -- ^ 总编导最多检索、细读几次。
  , searchBudget :: Int
  , readBudget :: Int
  -- ^ 每部分的撰稿最多检索、细读几次。
  , imageBudget :: Int
  , chartBudget :: Int
  , previewBudget :: Int
  -- ^ 每部分最多找几次图、做几张图表、预览几次画面。
  , commonsImages :: Int
  -- ^ 每个检索词从维基共享资源取几张照片（0 不用）。
  , footageClips :: Int
  -- ^ 全片最多取几段实拍（从材料的原文网页找；0 不用）。
  , look :: Maybe Text
  -- ^ 这个节目的画面风格（见 'lookNames'），深度报告一般用 @documentary@。
  , factCheck :: Bool
  -- ^ 是否逐句核查。
  , model :: Maybe Text
  , thinkingLevel :: Maybe Text
  , maxTurns :: Int
  , timeoutMinutes :: Int
  }
  deriving stock (Show, Generic)

instance FromJSON DeepConfig where
  parseJSON = genericParseJSON configOptions

{- | 真真的画面风格：@flat@ 平面、@diorama@ 纸模沙盘，以及三套配方 @brief@（晨报明快）、
@documentary@（夜读纪录）、@editorial@（社论杂志）。
-}
lookNames :: [Text]
lookNames = ["flat", "diorama", "brief", "documentary", "editorial"]

knownSteps :: [Text]
knownSteps = ["feature", "ideology", "copyedit"]

loadConfig :: FilePath -> IO Config
loadConfig path = do
  config <- decodeTomlFile path >>= either (fail . ("读取配置失败：" <>)) pure
  let unknown = [s | s <- config.pipeline.steps, s `notElem` knownSteps]
      boardNames = map (.name) config.boards
  unless (null unknown) (fail ("未知的流水线步骤：" <> T.unpack (T.intercalate "、" unknown) <> "；可用的有 " <> T.unpack (T.intercalate "、" knownSteps)))
  when (length config.boards < 2) (fail "至少要配置两个版面")
  when (nub boardNames /= boardNames) (fail "版面名称有重复")
  when (config.feature.board `elem` boardNames) (fail "深度报道的版名不能与新闻版面重名")
  when (config.ideology.board `elem` (config.feature.board : boardNames)) (fail "评论版的版名不能与其他版面重名")
  case [p | p <- config.video.programs, p `notElem` ["briefing", "deep"]] of
    [] -> pure ()
    unknownPrograms -> fail ("未知的视频节目：" <> T.unpack (T.intercalate "、" unknownPrograms) <> "；可用的有 briefing、deep")
  unless (config.video.speechBackend `elem` ["local", "command"]) (fail "[video] speech_backend 只能是 local 或 command")
  when (config.video.speechBackend == "command" && null config.video.speechCommand) (fail "[video] speech_backend 为 command 时要写 speech_command")
  forM_ [config.video.look, config.video.briefing.look, config.video.deep.look] \l -> forM_ l \name ->
    unless (name `elem` lookNames) (fail ("[video] 的 look 只能是 " <> T.unpack (T.intercalate "、" lookNames)))
  pure config

loadSources :: FilePath -> IO [Source]
loadSources path = do
  decoded <- eitherDecodeFileStrict path
  case decoded of
    Left problem -> fail ("读取新闻源 " <> path <> " 失败：" <> problem)
    Right (SourceFile sources) -> pure sources

-- | 要闻版：配置里的第一个版面。
frontBoard :: Config -> Text
frontBoard config = case config.boards of
  first : _ -> first.name
  [] -> "要闻"
