{- | 智能体的运行环境与公共部件：运行一次陆吾智能体（含催交、时限与备用模型），
工具结果与参数模式的写法，细读正文、检索条目两个公共工具，以及措辞与中文比例检查。
分区编辑、主编与流水线各步都用这里的部件。
-}
module Aya.Runtime (
  -- * 环境
  Env (..),
  Limits (..),
  agentLimits,
  withModel,
  stepReader,

  -- * 运行
  Run (..),
  StepReport (..),
  stepReport,
  withFallback,
  runAgent,
  runAgentWith,

  -- * 工具
  compiled,
  textResult,
  stopResult,
  problemsResult,
  annotated,
  stringField,
  choice,
  objectOf,
  arrayOf,
  intField,
  readTool,
  searchTool,
  headlineLine,

  -- * 检查
  wordingProblems,
  chineseProblems,
  hanCount,

  -- * 辅助
  policyLines,
  editionDate,
  tshow,
) where

import Aya.Article (Reader, newReader, newStoredReader, readArticle)
import Aya.Collect (Collection (..))
import Aya.Config (Config (..), PolicyConfig (..))
import Aya.Feed (cleanText)
import Aya.History (History)
import Aya.Http (Http)
import Aya.Llm (Llm (..))
import Aya.Log (Log, alert, say, warn, within)
import Aya.Time (formatEastAsia)
import Aya.Types
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Exception (SomeException, displayException, try)
import Control.Monad (forever, when)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Aya.Json (snakeOptions)
import Data.Aeson (FromJSON (..), Key, ToJSON (..), Value (..), genericParseJSON, genericToJSON, withObject, (.:))
import GHC.Generics (Generic)
import Data.Char (isAlphaNum, isSpace, ord)
import Data.IORef
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, UTCTime, defaultTimeLocale, diffUTCTime, formatTime, getCurrentTime)
import Data.Void (Void)
import Luwu qualified as L
import Luwu.Agent.Tool qualified as LT
import Luwu.Ai qualified as AI
import Luwu.Schema.Builders qualified as S
import System.Timeout (timeout)

--------------------------------------------------------------------------------
-- 环境
--------------------------------------------------------------------------------

data Env = Env
  { config :: Config
  , access :: Llm
  , reader :: Reader
  , collection :: Collection
  , itemsById :: Map.Map Text Item
  , primary :: (Text, AI.Model)
  , fallback :: Maybe (Text, AI.Model)
  , primaryFailures :: IORef Int
  -- ^ 本次运行里主模型不合格的次数。达到两次后，之后的运行直接用备用模型。
  , style :: Text
  -- ^ 写作规范全文。
  , http :: Http
  , history :: History
  -- ^ 前几期，用来避免雷同。
  , logger :: Log
  , researchDir :: Maybe FilePath
  -- ^ 研究目录：细读过的正文落盘在这里（@out/<日期>/research/@），报纸与视频共用。
  }

-- | 细读正文用的读取器：正文最多保留 @limit@ 个字符；有研究目录时落盘。
stepReader :: Env -> Int -> IO Reader
stepReader env limit = maybe (newReader env.http limit) (newStoredReader env.http limit) env.researchDir

-- | 一次智能体运行的限制：最多几轮模型请求，总时限几分钟。
data Limits = Limits
  { turns :: Int
  , minutes :: Int
  }

-- | 分区编辑与主编的限制。
agentLimits :: Env -> Limits
agentLimits env = Limits{turns = env.config.maxTurns, minutes = env.config.agentTimeoutMinutes}

-- | 换主模型（流水线各步可以单独指定模型）。主模型的熔断计数不变。
withModel :: Maybe (Text, AI.Model) -> Env -> Env
withModel chosen env = maybe env (\m -> env{primary = m}) chosen

-- | 一次智能体运行的结果。
data Run a = Run
  { value :: Maybe a
  , modelName :: Text
  , inputTokens :: Int
  , outputTokens :: Int
  , failure :: Maybe Text
  }

{- | 流水线一步的记录：所用模型、词元用量、问题，以及写进“本期说明”的一句话。
@details@ 是这一步特有的记录（改稿清单、检索记录等），原样写进 JSON。
-}
data StepReport = StepReport
  { step :: Text
  , model :: Text
  , summary :: Text
  , problems :: [Text]
  , inputTokens :: Int
  , outputTokens :: Int
  , details :: Value
  }
  deriving stock (Show, Generic)

instance ToJSON StepReport where
  toJSON = genericToJSON snakeOptions

instance FromJSON StepReport where
  parseJSON = genericParseJSON snakeOptions

-- | 由一次运行生成记录。
stepReport :: Text -> Text -> Run a -> [Text] -> Value -> StepReport
stepReport step summary run problems details =
  StepReport
    { step
    , model = run.modelName
    , summary
    , problems
    , inputTokens = run.inputTokens
    , outputTokens = run.outputTokens
    , details
    }

--------------------------------------------------------------------------------
-- 运行
--------------------------------------------------------------------------------

{- | 先用主模型；产出不合格时换备用模型重跑。返回采用的那次结果和全部问题记录。
同一次运行里主模型已经两次不合格时，直接用备用模型。备用模型也不合格时，取有产出的那次。
-}
withFallback :: Env -> Text -> ((Text, AI.Model) -> IO (Run a)) -> (a -> [Text]) -> IO (Run a, [Text])
withFallback env label attempt check = do
  failures <- readIORef env.primaryFailures
  case env.fallback of
    Just backup
      | failures >= 2 -> do
          warn (within label env.logger) (fst env.primary <> " 本次已 " <> tshow failures <> " 次不合格，直接使用 " <> fst backup)
          run <- attempt backup
          pure (run, map (tagWith run) (problemsOf run))
    _ -> tryPrimary
 where
  tryPrimary = do
    first <- attempt env.primary
    let firstProblems = problemsOf first
    if null firstProblems
      then pure (first, [])
      else case env.fallback of
        Nothing -> pure (first, map (tagWith first) firstProblems)
        Just backup -> do
          atomicModifyIORef' env.primaryFailures \n -> (n + 1, ())
          warn (within label env.logger) (fst env.primary <> " 的产出不合格（" <> T.intercalate "；" firstProblems <> "），改用 " <> fst backup)
          second <- attempt backup
          let secondProblems = problemsOf second
              notes = map (tagWith first) firstProblems <> map (tagWith second) secondProblems
              combined run =
                Run
                  { value = run.value
                  , modelName = run.modelName
                  , inputTokens = first.inputTokens + second.inputTokens
                  , outputTokens = first.outputTokens + second.outputTokens
                  , failure = run.failure
                  }
          pure
            if null secondProblems || isNothing first.value
              then (combined second, notes)
              else (combined first, notes)
  problemsOf run = case run.value of
    Nothing -> ["没有提交结果" <> maybe "" ("：" <>) run.failure]
    Just value -> check value
  tagWith run problem = run.modelName <> "：" <> problem

-- | 运行一次智能体：提示一次；没有提交时再催一次。整体有时限。
runAgent :: Env -> Limits -> Text -> (Text, AI.Model) -> Text -> [LT.SomeTool] -> Text -> Text -> IORef (Maybe a) -> IO (Run a)
runAgent env limits label model system tools prompt = runAgentWith env limits label model system tools prompt []

-- | 同 'runAgent'，第一次提示附上几张图（base64 的 JPEG 或 PNG）；模型要能看图。
runAgentWith :: Env -> Limits -> Text -> (Text, AI.Model) -> Text -> [LT.SomeTool] -> Text -> [AI.ImageContent] -> Text -> IORef (Maybe a) -> IO (Run a)
runAgentWith env limits label (name, model) system tools prompt images nudge slot = do
  let options :: L.AgentOptions Void
      options =
        (L.defaultOptions env.access.streamFn)
          { L.initialState =
              L.emptyInitialState
                { L.initialSystemPrompt = Just system
                , L.initialModel = Just model
                , L.initialTools = Just tools
                , L.initialThinkingLevel = Just env.access.thinking
                }
          }
  agent <- L.newAgentWithRequestOptions env.access.requestOptions options
  L.setTurnLimit agent (Just limits.turns)
  -- 交稿之后就不再请求下一轮，即使同一批里还有读正文之类的调用（陆吾交卷示例的做法）。
  L.setFinishTurn agent . Just $ \_ _ -> (L.EndTurn <$) <$> readIORef slot
  let logger = within label env.logger
  pulse <- newPulse
  _ <- L.subscribe agent (logEvent logger pulse)
  -- 每次收到 HTTP 响应头：请求还活着，看门狗重新计时；非 2xx 的响应写一行（白泽随后按重试设置重试）。
  L.setOnResponse agent . Just $ \response _ -> do
    now <- getCurrentTime
    modifyIORef' pulse.waitingSince (fmap (const now))
    when (response.status < 200 || response.status >= 300) $
      logLine logger pulse warn ("模型服务返回 HTTP " <> tshow response.status <> "，按重试设置重试")
  say logger ("开始，模型 " <> name)
  let -- 提示一次；模型中途没有响应、被看门狗中断时，接着已有的进度再提示，最多两次。
      ask text attached retries = do
        writeIORef pulse.stalled False
        L.prompt agent (L.TextPrompt text attached)
        wasStalled <- readIORef pulse.stalled
        submitted <- readIORef slot
        when (wasStalled && isNothing submitted && retries > (0 :: Int)) do
          warn logger "接着刚才的进度重试"
          ask "上一次请求长时间没有响应，已经中断。请接着刚才的进度继续完成任务，已经做过的检索与阅读不必重复。" [] (retries - 1)
  outcome <- withAsync (heartbeat logger pulse env.config.stallSeconds (L.abort agent)) \_ -> try . timeout (limits.minutes * 60 * 1_000_000) $ do
    ask prompt images 2
    submitted <- readIORef slot
    when (isNothing submitted) do
      -- 催交只再给两轮：仍不提交就算不合格，换备用模型。轮数上限按每次提示重新计数。
      L.setTurnLimit agent (Just 2)
      warn logger "没有提交，催一次"
      ask nudge [] 1
  state <- L.agentState agent
  value <- readIORef slot
  let usages = [message.usage | AI.MAssistant message <- state.messages]
      problem = case outcome of
        Left (exception :: SomeException) -> Just (T.pack (displayException exception))
        Right Nothing -> Just "超时"
        Right (Just ()) -> state.errorMessage
  case (problem, value) of
    (Just why, _) -> alert logger ("结束：" <> why)
    (Nothing, Nothing) -> alert logger "结束：没有提交"
    (Nothing, Just _) -> say logger "结束"
  pure
    Run
      { value
      , modelName = name
      , inputTokens = sum [u.input + u.cacheRead | u <- usages]
      , outputTokens = sum [u.output | u <- usages]
      , failure = problem
      }

-- | 心跳与看门狗用的状态。
data Pulse = Pulse
  { lastLine :: IORef UTCTime
  -- ^ 上次写日志的时刻。
  , chunks :: IORef Int
  -- ^ 上次心跳以来收到的流式片段数。
  , turn :: IORef Int
  , waitingSince :: IORef (Maybe UTCTime)
  -- ^ 正在等模型输出时，从什么时候起没有收到任何片段；不在等模型（执行工具、两轮之间）时为空。
  , stalled :: IORef Bool
  -- ^ 这次提示是否被看门狗中断过。
  }

newPulse :: IO Pulse
newPulse = Pulse <$> (newIORef =<< getCurrentTime) <*> newIORef 0 <*> newIORef 0 <*> newIORef Nothing <*> newIORef False

-- | 写一行，并记下时刻。
logLine :: Log -> Pulse -> (Log -> Text -> IO ()) -> Text -> IO ()
logLine logger pulse level line = do
  level logger line
  writeIORef pulse.lastLine =<< getCurrentTime

{- | 心跳与看门狗。一分钟没有新的日志时写一行，说明模型是在生成（收到了流式片段），还是没有动静。
从 @RequestStart@ 起，连续 @stall@ 秒既没有响应头也没有流式片段，就中断这次请求，由 'runAgent'
接着进度重试。白泽的请求超时只管到响应头到达为止，流式响应中途停住不会超时，只能这样发现。
-}
heartbeat :: Log -> Pulse -> Int -> IO () -> IO ()
heartbeat logger pulse stall abortRun = forever do
  threadDelay 15_000_000
  now <- getCurrentTime
  waiting <- readIORef pulse.waitingSince
  case waiting of
    Just since | stall > 0, round (diffUTCTime now since) >= stall -> do
      writeIORef pulse.waitingSince Nothing
      writeIORef pulse.stalled True
      logLine logger pulse warn ("模型 " <> tshow (round (diffUTCTime now since) :: Int) <> " 秒没有任何输出，中断这次请求")
      abortRun
    _ -> do
      last' <- readIORef pulse.lastLine
      let quiet = round (diffUTCTime now last') :: Int
      when (quiet >= 60) do
        received <- atomicModifyIORef' pulse.chunks (0,)
        round' <- readIORef pulse.turn
        logLine logger pulse say $
          "第 " <> tshow round' <> " 轮："
            <> if received > 0
              then "模型正在生成，过去 " <> tshow quiet <> " 秒收到 " <> tshow received <> " 段流式输出"
              else "已经 " <> tshow quiet <> " 秒没有收到模型的输出（可能在排队、思考或重试）"

logEvent :: Log -> Pulse -> L.AgentListener Void
logEvent logger pulse event _ = case event of
  L.TurnStart -> atomicModifyIORef' pulse.turn (\k -> (k + 1, ()))
  -- 准备好请求、真正调用模型之前：从这里开始等模型的输出。
  L.RequestStart provider modelId -> do
    n <- readIORef pulse.turn
    writeIORef pulse.waitingSince . Just =<< getCurrentTime
    logLine logger pulse say ("第 " <> tshow n <> " 轮：请求 " <> provider.providerName <> ":" <> modelId)
  L.MessageUpdate{} -> do
    atomicModifyIORef' pulse.chunks (\k -> (k + 1, ()))
    -- 收到片段：重新计时。
    now <- getCurrentTime
    modifyIORef' pulse.waitingSince (fmap (const now))
  L.MessageEnd (AI.MAssistant _) -> writeIORef pulse.waitingSince Nothing
  L.ToolExecutionStart _ tool arguments -> logLine logger pulse say ("调用 " <> tool <> "（" <> describeArguments arguments <> "）")
  L.ToolExecutionEnd _ tool result isError _
    | isError -> logLine logger pulse warn (tool <> " 出错：" <> T.take 300 (AI.contentText " " result.content))
  L.TurnEnd message _ -> do
    -- 白泽调整了思考强度（模型不支持请求的强度）时，在诊断里留了记录。
    sequence_
      [ logLine logger pulse warn ("思考强度被调整：" <> maybe "" (cleanText . tshow) d.details)
      | d <- fromMaybe [] message.diagnostics
      , d.kind == "thinking_level_adjusted"
      ]
    logLine logger pulse (if isJust message.errorMessage then warn else say) . T.concat $
      [ "一轮结束：耗时 "
      , maybe "?" (\d -> tshow (d.milliseconds `div` 1000)) message.durationMs
      , " 秒，输入 " <> tshow (message.usage.input + message.usage.cacheRead)
      , "，输出 " <> tshow message.usage.output <> " 词元"
      , maybe "" (\problem -> "，模型出错：" <> T.take 200 problem) message.errorMessage
      ]
  _ -> pure ()

{- | 工具参数写成“键=值”：文字原样（截到 60 个字），数组只写项数，对象只写字段数。
-}
describeArguments :: Value -> Text
describeArguments = \case
  Object fields -> T.intercalate "，" [Key.toText key <> "=" <> brief value | (key, value) <- KeyMap.toList fields]
  value -> brief value
 where
  brief = \case
    String text -> let cleaned = cleanText text in if T.length cleaned > 60 then T.take 60 cleaned <> "…" else cleaned
    Array values -> tshow (length values) <> " 项"
    Object fields -> tshow (KeyMap.size fields) <> " 个字段"
    Number n -> T.pack (show n)
    Bool b -> if b then "是" else "否"
    Null -> "空"

--------------------------------------------------------------------------------
-- 工具
--------------------------------------------------------------------------------

compiled :: LT.AgentTool p -> LT.SomeTool
compiled tool = either (error . ("工具的参数模式有误：" <>) . show) id (LT.compileTool tool)

textResult :: Text -> LT.ToolResult
textResult text = LT.toolResult [AI.mkText text]

-- | 交稿成功：结果带上结束提示，同一批工具都结束时循环不再请求模型。
stopResult :: Text -> LT.ToolResult
stopResult = LT.terminating . textResult

problemsResult :: [Text] -> LT.ToolResult
problemsResult problems = LT.errorToolResult ("提交没有通过检查，请改正后重新提交：\n" <> T.unlines (map ("- " <>) problems))

annotated :: Text -> S.Annotations
annotated text = S.defaultAnnotations{S.description = Just text}

stringField :: Text -> Value
stringField = S.strDesc

choice :: [Text] -> Text -> Value
choice options text = S.enumOf (map String options) (annotated text)

objectOf :: [(Key, S.Property)] -> Value
objectOf properties = S.obj properties S.defaultObjectOptions

arrayOf :: Value -> Int -> Text -> Value
arrayOf element least text =
  S.arr element S.defaultArrOptions{S.arrAnnotations = annotated text, S.minItems = Just least}

intField :: Text -> Int -> Int -> Value
intField text low high =
  S.int
    S.defaultNumberOptions
      { S.numberAnnotations = annotated text
      , S.minimum = Just (fromIntegral low)
      , S.maximum = Just (fromIntegral high)
      }

newtype ItemParams = ItemParams Text

instance FromJSON ItemParams where
  parseJSON = withObject "ItemParams" \o -> ItemParams <$> o .: "item_id"

-- | 细读一篇正文。每次运行有次数上限。
readTool :: Env -> IORef Int -> LT.AgentTool ItemParams
readTool env budget =
  L.agentTool
    "read_article"
    "读取一条新闻的正文（已去掉网页的导航等），用于核实细节。"
    (L.jsonParams (objectOf [("item_id", S.Required (stringField "条目编号"))]))
    \_ (ItemParams identifier) _ _ -> do
      remaining <- atomicModifyIORef' budget \n -> (n - 1, n)
      case Map.lookup identifier env.itemsById of
        _ | remaining <= 0 -> pure (LT.errorToolResult "细读次数已经用完。请根据已有的标题与摘要完成任务并提交。")
        Nothing -> pure (LT.errorToolResult ("没有这个条目编号：" <> identifier))
        Just item -> do
          fetched <- readArticle env.reader item.url
          pure case fetched of
            Left problem -> LT.errorToolResult ("读取失败：" <> problem <> "。请根据标题判断，或换一条读。")
            Right text -> textResult ("媒体：" <> item.sourceName <> "\n链接：" <> item.url <> "\n\n" <> text)

newtype SearchParams = SearchParams Text

instance FromJSON SearchParams where
  parseJSON = withObject "SearchParams" \o -> SearchParams <$> o .: "query"

-- | 在全部条目（包括没有进入分区的外围条目）的标题和摘要里检索。
searchTool :: Env -> LT.AgentTool SearchParams
searchTool env =
  L.agentTool
    "search_items"
    "在今天采集到的全部条目（含外国媒体）的标题和摘要中检索关键词，返回最多 15 条。关键词可以是任何语言，例如 Takaichi、高市、다카이치。"
    (L.jsonParams (objectOf [("query", S.Required (stringField "关键词，不区分大小写"))]))
    \_ (SearchParams query) _ _ -> do
      let needle = T.toLower (T.strip query)
          everything = env.collection.items <> env.collection.outerRest
          hits = take 15 [item | item <- everything, needle `T.isInfixOf` T.toLower (item.title <> " " <> item.summary)]
      pure
        if T.null needle
          then LT.errorToolResult "关键词不能为空。"
          else textResult case hits of
            [] -> "没有找到包含「" <> query <> "」的条目。"
            _ -> T.unlines (map headlineLine hits)

headlineLine :: Item -> Text
headlineLine item =
  "[" <> item.itemId <> "] " <> item.sourceName <> " | " <> time <> " | " <> item.title <> brief
 where
  time = maybe (maybe "-" (T.pack . formatTime defaultTimeLocale "%m-%d") item.day) formatEastAsia item.published
  brief
    | T.null item.summary || squash item.summary == squash item.title = ""
    | otherwise = " | " <> T.take 90 item.summary
  -- 摘要只是标题换了标点（谷歌新闻等转制源常见）时不重复。
  squash = T.filter isAlphaNum

--------------------------------------------------------------------------------
-- 检查
--------------------------------------------------------------------------------

{- | 措辞检查，对应写作规范第四节与第七节：间接引语里的“说，”、“报道说”“消息说”一类的转述、
一篇里超过两次的“据……报道”，以及常见的口语词。返回要改的句子。
-}
wordingProblems :: Text -> [Text]
wordingProblems text =
  [ "间接引语请用“表示”“指出”等，不用“说”：" <> s | s <- sentences, hasIndirectSay s ]
    <> [ "不写“报道说”“消息说”“报道称”，交代一次来源后直接写行为主体：" <> s | s <- sentences, any (`T.isInfixOf` s) ["报道说", "消息说", "报道称", "据说"] ]
    <> [ "“据……报道”出现了 " <> tshow n <> " 次，来源只需交代一次（最多两次）" | let n = length (filter citesMedia sentences), n > 2 ]
    <> [ "口语词“" <> w <> "”请改用书面语：" <> s | s <- sentences, w <- colloquial, w `T.isInfixOf` s ]
 where
  sentences = filter (not . T.null) (map T.strip (T.split (`elem` ("。；" :: String)) text))
  -- “说，”是间接引语；“说：“”是直接引语，可以保留。
  hasIndirectSay s = "说，" `T.isInfixOf` s && not ("说：" `T.isInfixOf` s)
  citesMedia s = "据" `T.isInfixOf` s && "报道" `T.isInfixOf` s
  colloquial = ["打算", "马上", "大概", "搞", "这次", "啥", "没准"]

-- | 文字里汉字太少，多半是模型没按要求用中文写。
chineseProblems :: [Text] -> [Text]
chineseProblems texts
  | total < 40 = []
  | fromIntegral han / fromIntegral total < (0.35 :: Double) = ["中文比例过低（" <> tshow (han * 100 `div` total) <> "%）"]
  | otherwise = []
 where
  joined = T.concat texts
  total = T.length (T.filter (not . isSpace) joined)
  han = hanCount joined

-- | 汉字个数，用作中文稿件的字数。
hanCount :: Text -> Int
hanCount = T.length . T.filter (\c -> ord c >= 0x4E00 && ord c <= 0x9FFF)

-- | 内容禁区，放在各编辑的系统提示词里、写作规范之前。
policyLines :: Config -> [Text]
policyLines config = case config.policy.rules of
  [] -> []
  rules -> ["", "本报的内容禁区（所有稿件、评论与改稿都必须遵守，与其他要求冲突时以此为准）："] <> ["· " <> r | r <- rules]

editionDate :: Day -> Text
editionDate = T.pack . formatTime defaultTimeLocale "%Y 年 %-m 月 %-d 日"

tshow :: (Show a) => a -> Text
tshow = T.pack . show
