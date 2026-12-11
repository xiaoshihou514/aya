-- | 命令行：采集、出报、冒烟测试。
module Aya.Cli (runCli) where

import Aya.Agents
import Aya.Article (newReader)
import Aya.Collect (Collection (..), SourceStat (..), collect)
import Aya.Config
import Aya.Http (newHttp)
import Aya.Images (illustrate)
import Aya.Llm
import Aya.Paper
import Aya.Types (Filed (..), Item (..), Layout (..), Ring (..))
import Aya.Typst (typesetPaper)
import Control.Monad (forM, unless, when)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeFileStrict)
import Data.IORef (newIORef)
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString.Lazy qualified as BL
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time
import Data.Void (Void)
import Luwu qualified as L
import Luwu.Ai.Content qualified as LC
import Luwu.Ai.Message qualified as LM
import Luwu.Ai.Model qualified as LMo
import Luwu.Agent.Tool qualified as LT
import Options.Applicative
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO (stderr)

data Command
  = Collect
  | Run RunOptions
  | Smoke (Maybe Text)
  | Render FilePath

data RunOptions = RunOptions
  { collectionFile :: Maybe FilePath
  , desksFile :: Maybe FilePath
  , modelOverride :: Maybe Text
  , fallbackOverride :: Maybe Text
  , noFallback :: Bool
  , onlyDesks :: [Text]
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
    (fullDesc <> progDesc "射命丸文：抓取东亚与东南亚主流媒体的当日新闻，整理成中文日报《東亞視界》。")
 where
  options =
    Options
      <$> strOption (long "config" <> short 'c' <> metavar "文件" <> value "aya.json" <> showDefault <> help "配置文件")
      <*> optional (strOption (long "out" <> short 'o' <> metavar "目录" <> help "输出目录：采集结果、稿件、配图、Typst 源码与 PDF 都放在这里；默认是 out/<日期>"))
      <*> hsubparser
        ( command "collect" (info (pure Collect) (progDesc "只采集，写出 collection.json"))
            <> command "run" (info (Run <$> runOptions) (progDesc "采集并出报（可复用已有的采集结果）"))
            <> command "render" (info (Render <$> strArgument (metavar "目录")) (progDesc "用目录里已有的 collection.json、desks.json、editor.json 重新排版，不调用模型"))
            <> command "smoke" (info (Smoke <$> optional (strArgument (metavar "模型"))) (progDesc "用一次工具调用检查模型接入"))
        )
  runOptions =
    RunOptions
      <$> optional (strOption (long "collection" <> metavar "文件" <> help "复用已有的 collection.json，不再采集"))
      <*> optional (strOption (long "desks" <> metavar "文件" <> help "复用已有的 desks.json，只重跑主编（需同时给出 --collection）"))
      <*> optional (strOption (long "model" <> metavar "模型" <> help "覆盖配置里的主模型，写成“提供商:模型”"))
      <*> optional (strOption (long "fallback" <> metavar "模型" <> help "覆盖配置里的备用模型"))
      <*> switch (long "no-fallback" <> help "不使用备用模型")
      <*> many (strOption (long "desk" <> metavar "分区" <> help "只运行这些分区（可重复），用于调试"))

runCli :: IO ()
runCli = do
  opts <- execParser parser
  loaded <- loadConfig opts.configFile
  let config = loaded{outputOverride = opts.outDir}
  case opts.subcommand of
    Collect -> do
      result <- collectNow config
      summarize result
    Smoke identifier -> smoke config identifier
    Run runOpts -> runEdition config runOpts
    Render directory -> do
      let load :: (FromJSON a) => FilePath -> IO a
          load name = eitherDecodeFileStrict (directory </> name) >>= either (fail . ((name <> "：") <>)) pure
      result <- load "collection.json"
      deskReports <- load "desks.json"
      editorReport <- load "editor.json"
      publish config directory result deskReports editorReport

-- | 采集并写出到当天的目录。
collectNow :: Config -> IO Collection
collectNow config = do
  sources <- loadSources config.sourcesFile
  http <- newHttp
  now <- getCurrentTime
  result <- collect config http sources now
  directory <- editionDirectory config result
  writeJson (directory </> "collection.json") result
  TIO.hPutStrLn stderr ("采集结果已写入 " <> T.pack (directory </> "collection.json"))
  pure result

summarize :: Collection -> IO ()
summarize result = do
  let stats = result.stats
      failed = [s | s <- stats, isJust s.failure]
      silent = [s | s <- stats, isNothing s.failure, s.fresh == 0]
  TIO.putStrLn ("源 " <> tshow (length stats) <> " 个，失败 " <> tshow (length failed) <> " 个，时间窗内为空 " <> tshow (length silent) <> " 个")
  TIO.putStrLn ("交给编辑的条目 " <> tshow (length result.items) <> " 条，外围未入选 " <> tshow (length result.outerRest) <> " 条")
  let byRegion = Map.fromListWith (+) [(s.region, s.kept) | s <- stats]
  mapM_ (\(region, n) -> TIO.putStrLn ("  " <> region <> "：" <> tshow n)) (Map.toList byRegion)
  unless (null failed) do
    TIO.putStrLn "失败："
    mapM_ (\s -> TIO.putStrLn ("  " <> s.name <> "：" <> fromMaybe "" s.failure)) failed
  unless (null silent) do
    TIO.putStrLn "时间窗内为空："
    mapM_ (\s -> TIO.putStrLn ("  " <> s.name <> "（解析出 " <> tshow s.fetched <> " 条）")) silent

-- | 出一期日报。
runEdition :: Config -> RunOptions -> IO ()
runEdition baseConfig runOpts = do
  let base = baseConfig.llm
      llmConfig =
        base
          { primaryModel = fromMaybe base.primaryModel runOpts.modelOverride
          , fallbackModel = if runOpts.noFallback then Nothing else maybe base.fallbackModel Just runOpts.fallbackOverride
          }
      config = baseConfig{llm = llmConfig}
  result <- case runOpts.collectionFile of
    Just path -> eitherDecodeFileStrict path >>= either (fail . ("读取采集结果失败：" <>)) pure
    Nothing -> collectNow config
  summarize result
  llm <- newLlm config.llm
  primary <- resolveModel llm config.llm.primaryModel
  fallback <- forM config.llm.fallbackModel (resolveModel llm)
  http <- newHttp
  reader <- newReader http config.articleChars
  primaryFailures <- newIORef 0
  styleGuide <- TIO.readFile config.styleFile
  let everything = result.items <> result.outerRest
      env =
        Env
          { config
          , access = llm
          , reader
          , collection = result
          , itemsById = Map.fromList [(item.itemId, item) | item <- everything]
          , primary
          , fallback
          , primaryFailures
          , style = styleGuide
          }
  directory <- editionDirectory config result
  deskReports <- case runOpts.desksFile of
    Just path -> eitherDecodeFileStrict path >>= either (fail . ("读取分区稿件失败：" <>)) pure
    Nothing -> do
      reports <- sortOn (\r -> (deskOrder r.desk, r.part)) <$> runDesks env runOpts.onlyDesks
      writeJson (directory </> "desks.json") reports
      pure reports
  editorReport <- runEditor env deskReports
  writeJson (directory </> "editor.json") editorReport
  publish config directory result deskReports editorReport
 where
  deskOrder name = length (takeWhile (\d -> d.deskName /= name) desks)


-- | 由采集结果、分区稿件与主编编排出版：Markdown 与 Typst 报纸。
publish :: Config -> FilePath -> Collection -> [DeskReport] -> EditorReport -> IO ()
publish config directory result deskReports editorReport = do
  let itemsById = Map.fromList [(item.itemId, item) | item <- result.items <> result.outerRest]
      filed = concatMap (.stories) deskReports
      (layout, usedFallback) = case editorReport.layout of
        Just published -> (published, False)
        Nothing -> (fallbackLayout filed, True)
  finishedAt <- getCurrentTime
  let unillustrated =
        Paper
          { masthead = "東亞視界"
          , subtitle = "幻想乡新闻社 出版"
          , dateText = longDate result.editionDay
          , editor = "射命丸文"
          , commentaryTitle = layout.commentaryTitle
          , commentary = layout.commentary
          , pages = resolvePages (Map.fromList [(f.storyId, f) | f <- filed]) itemsById layout
          , colophon = colophonLines result deskReports editorReport usedFallback finishedAt
          }
      markdownPath = directory </> "report.md"
  paper <-
    if config.fetchImages
      then do
        http <- newHttp
        illustrate http directory unillustrated
      else pure unillustrated
  TIO.writeFile markdownPath (renderMarkdown paper)
  TIO.putStrLn ("日报已写入 " <> T.pack markdownPath)
  typeset <- typesetPaper config.templateFile directory paper
  case typeset of
    Right pdf -> TIO.putStrLn ("报纸版式已写入 " <> T.pack pdf)
    Left problem -> TIO.putStrLn problem

resolveModel :: Llm -> Text -> IO (Text, LMo.Model)
resolveModel llm identifier =
  lookupModel llm identifier >>= \case
    Just model -> pure (identifier, model)
    Nothing -> fail ("找不到模型：" <> T.unpack identifier)

editionDirectory :: Config -> Collection -> IO FilePath
editionDirectory config result = do
  let directory = case config.outputOverride of
        Just chosen -> chosen
        Nothing -> config.outputDir </> formatTime defaultTimeLocale "%Y-%m-%d" result.editionDay
  createDirectoryIfMissing True directory
  pure directory

-- | 冒烟测试：一次工具调用的往返。
smoke :: Config -> Maybe Text -> IO ()
smoke config identifier = do
  let chosen = fromMaybe config.llm.primaryModel identifier
  let base = config.llm
  llm <- newLlm base{primaryModel = chosen, fallbackModel = Nothing}
  (_, model) <- resolveModel llm chosen
  let clock = L.agentTool "clock" "查询某个城市的当前时间" L.anyParams \_ _ _ _ ->
        pure (LT.toolResult [LC.mkText "东京时间 08:15"])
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
  agent <- L.newAgent opts
  L.prompt agent (L.TextPrompt "东京现在几点？请先调用 clock 工具。" [])
  state <- L.agentState agent
  let replies = [LC.contentText "" m.assistantContent | LM.MAssistant m <- state.messages]
      called = not (null [() | LM.MToolResult _ <- state.messages])
  TIO.putStrLn ("模型：" <> chosen)
  TIO.putStrLn ("调用了工具：" <> if called then "是" else "否")
  TIO.putStrLn ("回答：" <> T.strip (T.concat replies))
  when (isJust state.errorMessage) (TIO.putStrLn ("错误：" <> fromMaybe "" state.errorMessage))

writeJson :: (ToJSON a) => FilePath -> a -> IO ()
writeJson path = BL.writeFile path . encodePretty

tshow :: (Show a) => a -> Text
tshow = T.pack . show

-- | 报纸末尾的“本期说明”。
colophonLines :: Collection -> [DeskReport] -> EditorReport -> Bool -> UTCTime -> [Text]
colophonLines result reports editorReport usedFallback finishedAt =
  [ "采集：主体源 " <> count core <> " 个（失败 " <> count (failed core) <> " 个），外围源 " <> count outer <> " 个（失败 "
      <> count (failed outer) <> " 个）；时间窗内标题 " <> tshow (sum (map (.fresh) stats)) <> " 条，交给编辑 "
      <> tshow (sum (map (.kept) stats)) <> " 条（外围源按关键词预筛）。"
  , "分区编辑：" <> T.intercalate "；" [deskLabel r | r <- reports] <> "。"
  , "主编：" <> (if usedFallback then "未能交版，按分区稿件的建议版面直接拼版" else editorReport.model) <> "。"
  , "词元用量：输入约 " <> tshow inputTotal <> "，输出约 " <> tshow outputTotal <> "。"
  ]
    <> [ "备用模型与问题记录：" <> T.intercalate "；" problems <> "。" | not (null problems) ]
    <> [ "未能抓取：" <> T.intercalate "、" [s.name <> "（" <> fromMaybe "" s.failure <> "）" | s <- stats, isJust s.failure] <> "。" | any (isJust . (.failure)) stats ]
    <> [ "生成时间：" <> T.pack (formatTime defaultTimeLocale "%Y-%m-%d %H:%M" (utcToLocalTime (hoursToTimeZone 8) finishedAt)) <> "（东八区）。" ]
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
