-- | 命令行：采集、出报、单独运行流水线、重新排版、做视频、冒烟测试。
module Aya.Cli (runCli) where

import Aya.Agents
import Aya.Article (newStoredReader)
import Aya.Collect (Collection (..), SourceStat (..), collect)
import Aya.Config
import Aya.Assemble (assemble, fallbackLayout)
import Aya.Edition (Edition (..))
import Aya.History
import Aya.Http (newHttp)
import Aya.Log (Log, Sink, alert, logToFile, newRunLog, say, warn, within)
import Aya.Images (illustrate)
import Aya.Json (readJson, writeJson)
import Aya.Llm
import Aya.Paper
import Aya.Pipeline (runPipeline, stepNames)
import Aya.Steps.Feature (runFeature)
import Control.Concurrent.Async (withAsync)
import Aya.Runtime (Env (..))
import Aya.Types (Desk (..), Item (..), Ring (..))
import Aya.Typst (typesetPaper)
import Aya.Video (VideoOptions (..), runVideo, speechHealth)
import Control.Exception (SomeException, displayException, try)
import Control.Monad (forM, unless, when)
import Data.Set qualified as Set
import Data.IORef (newIORef)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time
import Data.Void (Void)
import Luwu qualified as L
import Luwu.Agent.Tool qualified as LT
import Luwu.Ai qualified as AI
import Options.Applicative
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Exit (exitFailure)
import System.FilePath ((</>))

data Command
  = Collect
  | Run RunOptions
  | Steps FilePath StepOptions
  | Smoke (Maybe Text) Bool
  | Render FilePath
  | Video FilePath ModelOptions VideoOptions

-- | 换模型的参数，出报与单独运行流水线共用。
data ModelOptions = ModelOptions
  { modelOverride :: Maybe Text
  , fallbackOverride :: Maybe Text
  , noFallback :: Bool
  }

data RunOptions = RunOptions
  { collectionFile :: Maybe FilePath
  , desksFile :: Maybe FilePath
  , editorFile :: Maybe FilePath
  , models :: ModelOptions
  , onlyDesks :: [Text]
  , onlySteps :: [Text]
  , skipSteps :: Bool
  }

data StepOptions = StepOptions
  { input :: Maybe FilePath
  , stepModels :: ModelOptions
  , chosenSteps :: [Text]
  }

data Options = Options
  { configFile :: FilePath
  , outDir :: Maybe FilePath
  , subcommand :: Command
  }

parser :: ParserInfo Options
parser =
  info
    (options <**> helper)
    (fullDesc <> progDesc "射命丸文：抓取东北亚、东南亚与中亚主流媒体的当日新闻，整理成中文日报《東亞視界》。")
 where
  options =
    Options
      <$> strOption (long "config" <> short 'c' <> metavar "文件" <> value "aya.toml" <> showDefault <> help "配置文件（TOML）")
      <*> optional (strOption (long "out" <> short 'o' <> metavar "目录" <> help "输出目录：采集结果、稿件、配图、Typst 源码与 PDF 都放在这里；默认是 out/<日期>"))
      <*> hsubparser
        ( command "collect" (info (pure Collect) (progDesc "只采集，写出 collection.json"))
            <> command "run" (info (Run <$> runOptions) (progDesc "采集并出报（可复用已有的采集结果、分区稿件与主编编排）"))
            <> command "steps" (info (Steps <$> strArgument (metavar "目录") <*> stepOptions) (progDesc "在已有的一期上单独运行流水线的步骤，再出版"))
            <> command "render" (info (Render <$> strArgument (metavar "目录")) (progDesc "用目录里的 edition.json 重新取图、排版，不调用模型"))
            <> command "video" (info (Video <$> strArgument (metavar "目录") <*> modelOptions <*> videoOptions) (progDesc "用目录里的一期做新闻简报与深度报告视频（经视频框架真真在远程机器上出片）"))
            <> command "smoke" (info (Smoke <$> optional (strArgument (metavar "模型")) <*> switch (long "speech" <> help "改为检查视频的配音：在远程机器上真的合成一句")) (progDesc "用一次工具调用检查模型接入"))
        )
  modelOptions =
    ModelOptions
      <$> optional (strOption (long "model" <> metavar "模型" <> help "覆盖配置里的主模型，写成“提供商:模型”"))
      <*> optional (strOption (long "fallback" <> metavar "模型" <> help "覆盖配置里的备用模型"))
      <*> switch (long "no-fallback" <> help "不使用备用模型")
  videoOptions =
    VideoOptions
      <$> many (strOption (long "only" <> long "program" <> metavar "节目" <> help "只做这些节目（可重复）：briefing（新闻简报）、deep（深度报告）"))
      <*> switch (long "draft" <> help "草稿：不真的配音、低分辨率，只看画面与时长")
      <*> switch (long "keep" <> help "出完片不清远程工作目录，留着素材好用 --rerender 重新出片")
      <*> switch (long "no-render" <> help "只写分镜（video/<节目>/storyboard.json），不出片")
      <*> switch (long "rerender" <> help "不调用模型：用 video/<节目>/storyboard.json 重新出片")
      <*> optional (strOption (long "script" <> metavar "文件" <> help "不调用模型：按这份分镜出片（节目由分镜的 id 决定）"))
      <*> switch (long "proof" <> help "与 --rerender 或 --script 同用：出片前先看图校对（调用能看图的模型），不合规范、图文不符的图去掉")
  stepHelp = "（可重复）：" <> T.unpack (T.intercalate "、" [name <> "（" <> label <> "）" | (name, label) <- stepNames])
  runOptions =
    RunOptions
      <$> optional (strOption (long "collection" <> metavar "文件" <> help "复用已有的 collection.json，不再采集"))
      <*> optional (strOption (long "desks" <> metavar "文件" <> help "复用已有的 desks.json，不再运行分区编辑（需同时给出 --collection）"))
      <*> optional (strOption (long "editor" <> metavar "文件" <> help "复用已有的 editor.json，不再运行主编（需同时给出 --collection 与 --desks）"))
      <*> modelOptions
      <*> many (strOption (long "desk" <> metavar "分区" <> help "只运行这些分区（可重复），用于调试"))
      <*> many (strOption (long "step" <> metavar "步骤" <> help ("只运行这些流水线步骤，按给出的顺序" <> stepHelp)))
      <*> switch (long "no-steps" <> help "不运行流水线，主编交版后直接出版")
  stepOptions =
    StepOptions
      <$> optional (strOption (long "from" <> metavar "文件" <> help "输入的基础信息，默认是目录里的 edition.base.json"))
      <*> modelOptions
      <*> many (strOption (long "step" <> metavar "步骤" <> help ("要运行的步骤，按给出的顺序；默认按配置" <> stepHelp)))

-- | 一次运行的日志：写日志用的 'Log'，以及把日志接到输出目录 run.log 的句柄。
data Session = Session
  { logger :: Log
  , sink :: Sink
  }

runCli :: IO ()
runCli = do
  opts <- execParser parser
  loaded <- loadConfig opts.configFile
  (logger, sink) <- newRunLog
  let config = loaded{outputOverride = opts.outDir}
      ses = Session{logger, sink}
  case opts.subcommand of
    Collect -> do
      result <- collectNow ses config
      summarize ses result
    Smoke _ True -> do
      healthy <- speechHealth config ses.logger
      unless healthy exitFailure
    Smoke identifier False -> smoke ses config identifier
    Video directory modelOpts videoOpts -> do
      logToFile sink (directory </> "run.log")
      made <- makeVideos ses (withModels modelOpts config) directory videoOpts
      unless made exitFailure
    Run runOpts -> runEdition ses config runOpts
    Steps directory stepOpts -> do
      logToFile sink (directory </> "run.log")
      runSteps ses config directory stepOpts
    Render directory -> do
      logToFile sink (directory </> "run.log")
      saved <- doesFileExist (directory </> "edition.json")
      edition <-
        if saved
          then readJson (directory </> "edition.json")
          else do
            -- 旧的输出目录没有 edition.json，由采集结果、分区稿件与主编编排生成。
            result <- readJson (directory </> "collection.json")
            deskReports <- readJson (directory </> "desks.json")
            editorReport <- readJson (directory </> "editor.json")
            pure (baseEdition config emptyHistory [] result deskReports editorReport)
      rerender ses config directory edition

-- | 采集并写出到当天的目录。
collectNow :: Session -> Config -> IO Collection
collectNow ses config = do
  sources <- loadSources config.sourcesFile
  http <- newHttp
  now <- getCurrentTime
  result <- collect ses.logger config http sources now
  directory <- editionDirectory ses config result
  writeJson (directory </> "collection.json") result
  say ses.logger ("采集结果已写入 " <> T.pack (directory </> "collection.json"))
  pure result

-- | 采集的汇总。
summarize :: Session -> Collection -> IO ()
summarize ses result = do
  let logger = within "采集" ses.logger
  let stats = result.stats
      failed = [s | s <- stats, isJust s.failure]
      silent = [s | s <- stats, isNothing s.failure, s.fresh == 0]
  say logger ("源 " <> tshow (length stats) <> " 个，失败 " <> tshow (length failed) <> " 个，时间窗内为空 " <> tshow (length silent) <> " 个")
  say logger ("交给编辑的条目 " <> tshow (length result.items) <> " 条，外围未入选 " <> tshow (length result.outerRest) <> " 条")
  let byRegion = Map.fromListWith (+) [(s.region, s.kept) | s <- stats]
  say logger ("各地区保留：" <> T.intercalate "，" [region <> " " <> tshow n | (region, n) <- Map.toList byRegion])
  unless (null failed) do
    warn logger ("失败的源：" <> T.intercalate "；" [s.name <> "（" <> fromMaybe "" s.failure <> "）" | s <- failed])
  unless (null silent) do
    say logger ("时间窗内为空的源：" <> T.intercalate "；" [s.name <> "（解析出 " <> tshow s.fetched <> " 条）" | s <- silent])

-- | 按命令行换模型。
withModels :: ModelOptions -> Config -> Config
withModels opts config =
  config
    { llm =
        base
          { primaryModel = fromMaybe base.primaryModel opts.modelOverride
          , fallbackModel = if opts.noFallback then Nothing else maybe base.fallbackModel Just opts.fallbackOverride
          }
    }
 where
  base = config.llm

-- | 准备智能体的运行环境。
newEnv :: Session -> Config -> History -> Collection -> FilePath -> IO Env
newEnv ses config history result directory = do
  llm <- newLlm config.llm
  primary <- resolveModel llm config.llm.primaryModel
  fallback <- forM config.llm.fallbackModel (resolveModel llm)
  http <- newHttp
  let research = directory </> "research"
  reader <- newStoredReader http config.articleChars research
  primaryFailures <- newIORef 0
  styleGuide <- TIO.readFile config.styleFile
  pure
    Env
      { config
      , access = llm
      , reader
      , collection = result
      , itemsById = Map.fromList [(item.itemId, item) | item <- result.items <> result.outerRest]
      , primary
      , fallback
      , primaryFailures
      , style = styleGuide
      , http
      , history
      , logger = ses.logger
      , researchDir = Just research
      }

{- | 读入前几期：@<output_dir>/<日期>/@ 里的 edition.json（旧的输出目录没有时，由采集结果、
分区稿件与主编编排生成）与 collection.json。读不了的跳过。
-}
loadHistory :: Session -> Config -> Day -> IO History
loadHistory ses config today = do
  found <- forM [1 .. config.history.lookbackDays] \n -> do
    let day = addDays (negate (fromIntegral n)) today
        directory = config.outputDir </> formatTime defaultTimeLocale "%Y-%m-%d" day
    outcome <- try (loadPast directory)
    case outcome of
      Left (problem :: SomeException) -> do
        warn logger ("跳过 " <> T.pack directory <> "（" <> T.take 120 (T.pack (displayException problem)) <> "）")
        pure Nothing
      Right Nothing -> pure Nothing
      Right (Just (edition, urls)) -> pure (Just (Past{day, edition}, urls))
  let pasts = catMaybes found
  unless (null pasts) (say logger ("参考 " <> T.intercalate "、" [shortDate p.day | (p, _) <- pasts]))
  pure History{past = map fst pasts, seenUrls = Set.unions (map snd pasts), threshold = config.history.similarity}
 where
  logger = within "前几期" ses.logger
  loadPast directory = do
    let file name = directory </> name
    hasEdition <- doesFileExist (file "edition.json")
    hasCollection <- doesFileExist (file "collection.json")
    hasParts <- and <$> mapM (doesFileExist . file) ["desks.json", "editor.json"]
    collection <- if hasCollection then Just <$> readJson (file "collection.json") else pure Nothing
    edition <-
      if hasEdition
        then Just <$> readJson (file "edition.json")
        else case collection of
          Just result | hasParts -> do
            deskReports <- readJson (file "desks.json")
            editorReport <- readJson (file "editor.json")
            pure (Just (baseEdition config emptyHistory [] result deskReports editorReport))
          _ -> pure Nothing
    let urls = maybe Set.empty (\c -> Set.fromList (map (.url) (c.items <> c.outerRest))) collection
    pure ((,urls) <$> edition)

-- | 出一期日报：采集、分区编辑、主编、流水线、出版。
runEdition :: Session -> Config -> RunOptions -> IO ()
runEdition ses baseConfig runOpts = do
  let config = withModels runOpts.models baseConfig
  collected <- case runOpts.collectionFile of
    Just path -> readJson path
    Nothing -> collectNow ses config
  history <- loadHistory ses config collected.editionDay
  let (result, dropped) = if config.history.dropSeenItems then dropSeen history collected else (collected, 0)
      historyNotes =
        [ "去重：参考前几期（" <> T.intercalate "、" [shortDate p.day | p <- history.past] <> "），去掉已经采集过的条目 " <> tshow dropped <> " 条。"
        | not (null history.past)
        ]
  when (dropped > 0) (say (within "前几期" ses.logger) ("去掉已经采集过的条目 " <> tshow dropped <> " 条"))
  summarize ses result
  directory <- editionDirectory ses config result
  env <- newEnv ses config history result directory
  deskReports <- case runOpts.desksFile of
    Just path -> readJson path
    Nothing -> do
      reports <- sortOn (\r -> (deskOrder r.desk, r.part)) <$> runDesks env runOpts.onlyDesks
      writeJson (directory </> "desks.json") reports
      pure reports
  let steps = if runOpts.skipSteps then [] else if null runOpts.onlySteps then config.pipeline.steps else runOpts.onlySteps
      -- 深度报道不依赖主编的编排：按分区编辑建议的版面临时拼出一期，在主编编排的同时动笔。
      draft = baseEdition config history historyNotes result deskReports noEditor
      early = if "feature" `elem` steps then withAsync ((draft,) <$> runFeature env draft) . (. Just) else ($ Nothing)
  early \pending -> do
    editorReport <- case runOpts.editorFile of
      Just path -> readJson path
      Nothing -> do
        report <- runEditor env deskReports
        writeJson (directory </> "editor.json") report
        pure report
    let base = baseEdition config history historyNotes result deskReports editorReport
    writeJson (directory </> "edition.base.json") base
    final <- runPipeline env directory steps pending base
    publish ses config directory final
 where
  noEditor = EditorReport{layout = Nothing, model = "", problems = [], inputTokens = 0, outputTokens = 0}
  deskOrder name = length (takeWhile (\d -> d.name /= name) baseConfig.desks)

-- | 在已有的一期上单独运行流水线的步骤。
runSteps :: Session -> Config -> FilePath -> StepOptions -> IO ()
runSteps ses baseConfig directory stepOpts = do
  let config = (withModels stepOpts.stepModels baseConfig){outputOverride = Just directory}
      steps = if null stepOpts.chosenSteps then config.pipeline.steps else stepOpts.chosenSteps
  result <- readJson (directory </> "collection.json")
  start <- readJson (fromMaybe (directory </> "edition.base.json") stepOpts.input)
  history <- loadHistory ses config start.day
  env <- newEnv ses config history result directory
  final <- runPipeline env directory steps Nothing start
  publish ses config directory final

-- | 做视频：读已有的一期，准备运行环境（采集结果可以没有），交给 "Aya.Video"。
makeVideos :: Session -> Config -> FilePath -> VideoOptions -> IO Bool
makeVideos ses config directory videoOpts = do
  edition :: Edition <- readJson (directory </> "edition.json")
  hasCollection <- doesFileExist (directory </> "collection.json")
  now <- getCurrentTime
  result <-
    if hasCollection
      then readJson (directory </> "collection.json")
      else pure Collection{collectedAt = now, editionDay = edition.day, items = [], outerRest = [], stats = []}
  env <- newEnv ses config emptyHistory result directory
  runVideo env directory videoOpts

-- | 由采集结果、分区稿件与主编编排生成基础信息。主编没有交版时按建议版面直接拼版。
baseEdition :: Config -> History -> [Text] -> Collection -> [DeskReport] -> EditorReport -> Edition
baseEdition config history notes result deskReports editorReport =
  assemble config.boards (stale history) itemsById filed layout result.editionDay (colophonLines result deskReports editorReport usedFallback <> notes)
 where
  itemsById = Map.fromList [(item.itemId, item) | item <- result.items <> result.outerRest]
  filed = concatMap (.stories) deskReports
  (layout, usedFallback) = case editorReport.layout of
    Just published -> (published, False)
    Nothing -> (fallbackLayout config.boards filed, True)

-- | 重新排版：重新配图，再出版。
rerender :: Session -> Config -> FilePath -> Edition -> IO ()
rerender ses config directory edition = do
  illustrated <-
    if config.fetchImages
      then do
        http <- newHttp
        illustrate ses.logger http directory edition
      else pure edition
  publish ses config directory illustrated

-- | 出版：写出 edition.json，再输出 Markdown 与 Typst 报纸。配图已经由流水线配好。
publish :: Session -> Config -> FilePath -> Edition -> IO ()
publish ses config directory illustrated = do
  writeJson (directory </> "edition.json") illustrated
  finishedAt <- getCurrentTime
  let stamp = "出版时间：" <> T.pack (formatTime defaultTimeLocale "%Y-%m-%d %H:%M" (utcToLocalTime (hoursToTimeZone 8) finishedAt)) <> "（东八区）。"
      paper = paperOf "東亞視界" "幻想乡新闻社 出版" "射命丸文" [stamp] config.ideology.board config.ideology.page illustrated
      markdownPath = directory </> "report.md"
  TIO.writeFile markdownPath (renderMarkdown paper)
  say logger ("日报已写入 " <> T.pack markdownPath)
  typeset <- typesetPaper config.templateFile directory paper
  case typeset of
    Right pdf -> say logger ("报纸版式已写入 " <> T.pack pdf)
    Left problem -> alert logger problem
 where
  logger = within "出版" ses.logger

resolveModel :: Llm -> Text -> IO (Text, AI.Model)
resolveModel llm identifier =
  lookupModel llm identifier >>= \case
    Just model -> pure (identifier, model)
    Nothing -> fail ("找不到模型：" <> T.unpack identifier)

-- | 这一期的输出目录；日志从此也写进目录里的 run.log。
editionDirectory :: Session -> Config -> Collection -> IO FilePath
editionDirectory ses config result = do
  let directory = case config.outputOverride of
        Just chosen -> chosen
        Nothing -> config.outputDir </> formatTime defaultTimeLocale "%Y-%m-%d" result.editionDay
  createDirectoryIfMissing True directory
  logToFile ses.sink (directory </> "run.log")
  pure directory

-- | 冒烟测试：一次工具调用的往返。
smoke :: Session -> Config -> Maybe Text -> IO ()
smoke ses config identifier = do
  let chosen = fromMaybe config.llm.primaryModel identifier
  let base = config.llm
  llm <- newLlm base{primaryModel = chosen, fallbackModel = Nothing}
  (_, model) <- resolveModel llm chosen
  let clock = L.agentTool "clock" "查询某个城市的当前时间" L.anyParams \_ _ _ _ ->
        pure (LT.toolResult [AI.mkText "东京时间 08:15"])
      tool = either (error . show) id (L.compileTool clock)
      opts :: L.AgentOptions Void
      opts =
        (L.defaultOptions llm.streamFn)
          { L.initialState =
              L.emptyInitialState
                { L.initialModel = Just model
                , L.initialSystemPrompt = Just "你是简洁的助手。"
                , L.initialThinkingLevel = Just llm.thinking
                , L.initialTools = Just [tool]
                }
          }
  agent <- L.newAgentWithRequestOptions llm.requestOptions opts
  L.prompt agent (L.TextPrompt "东京现在几点？请先调用 clock 工具。" [])
  state <- L.agentState agent
  let replies = [AI.contentText "" m.assistantContent | AI.MAssistant m <- state.messages]
      called = not (null [() | AI.MToolResult _ <- state.messages])
  let logger = within "冒烟测试" ses.logger
  say logger ("模型：" <> chosen)
  say logger ("调用了工具：" <> if called then "是" else "否")
  say logger ("回答：" <> T.strip (T.concat replies))
  when (isJust state.errorMessage) (alert logger ("错误：" <> fromMaybe "" state.errorMessage))

tshow :: (Show a) => a -> Text
tshow = T.pack . show

-- | 报纸末尾的“本期说明”。
colophonLines :: Collection -> [DeskReport] -> EditorReport -> Bool -> [Text]
colophonLines result reports editorReport usedFallback =
  [ "采集：主体源 " <> count core <> " 个（失败 " <> count (failed core) <> " 个），外围源 " <> count outer <> " 个（失败 "
      <> count (failed outer) <> " 个）；时间窗内标题 " <> tshow (sum (map (.fresh) stats)) <> " 条，交给编辑 "
      <> tshow (sum (map (.kept) stats)) <> " 条（外围源按关键词预筛）。"
  , "分区编辑：" <> T.intercalate "；" [deskLabel r | r <- reports] <> "。"
  , "主编：" <> (if usedFallback then "未能交版，按分区稿件的建议版面直接拼版" else editorReport.model) <> "。"
  , "分区编辑与主编的词元用量：输入约 " <> tshow inputTotal <> "，输出约 " <> tshow outputTotal <> "。"
  ]
    <> [ "备用模型与问题记录：" <> T.intercalate "；" problems <> "。" | not (null problems) ]
    <> [ "未能抓取：" <> T.intercalate "、" [s.name <> "（" <> fromMaybe "" s.failure <> "）" | s <- stats, isJust s.failure] <> "。" | any (isJust . (.failure)) stats ]
 where
  stats = result.stats
  core = [s | s <- stats, s.ring == Core]
  outer = [s | s <- stats, s.ring == Outer]
  failed = filter (isJust . (.failure))
  count = tshow . length
  deskLabel r =
    r.desk <> (if T.null r.part then "" else "（" <> r.part <> "）") <> " " <> tshow r.headlineCount <> " 条标题，交稿 " <> tshow (length r.stories) <> " 篇，" <> r.model
  problems = nubOrd (concatMap (.problems) reports <> editorReport.problems)
  inputTotal = sum (map (.inputTokens) reports) + editorReport.inputTokens
  outputTotal = sum (map (.outputTokens) reports) + editorReport.outputTokens
  nubOrd = foldr (\x acc -> if x `elem` acc then acc else x : acc) []
