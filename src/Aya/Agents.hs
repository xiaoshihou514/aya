{- | 编辑部：分区编辑与主编，都是陆吾的 'L.Agent'。

* 分区编辑读一个地区的标题，必要时细读正文，用 @submit_stories@ 提交合并好的稿件；
* 主编读各分区的稿件，可检索全部条目、细读正文，用 @publish_edition@ 提交整期日报。

提交工具校验条目编号，错误以出错的工具结果返回，模型可以改正后重交。提交成功的结果带
@terminate@，循环就此停下。主模型的产出不合格（没有提交、条数太少、不是中文）时换备用模型重跑。
-}
module Aya.Agents (
  Desk (..),
  desks,
  Env (..),
  DeskReport (..),
  EditorReport (..),
  runDesks,
  runEditor,
  fallbackEdition,
) where

import Aya.Article (Reader, readArticle)
import Aya.Collect (Collection (..))
import Aya.Config (Config (..))
import Aya.Feed (cleanText)
import Aya.Json (fieldOptions)
import Aya.Llm (Llm (..))
import Aya.Log (say)
import Aya.Time (formatEastAsia)
import Aya.Types
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.QSem
import Control.Exception (SomeException, bracket_, displayException, try)
import Control.Monad (when)
import Data.Aeson (FromJSON (..), Key, ToJSON (..), Value, genericParseJSON, genericToJSON, withObject, (.:))
import Data.Char (isSpace, ord)
import Data.IORef
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, formatTime, defaultTimeLocale)
import Data.Void (Void)
import GHC.Generics (Generic)
import Luwu qualified as L
import Luwu.Agent.Tool qualified as LT
import Luwu.Ai.Content qualified as LC
import Luwu.Ai.Message qualified as LM
import Luwu.Ai.Model qualified as LMo
import Luwu.Ai.Time qualified as LTime (Milliseconds (..))
import Luwu.Ai.Usage qualified as LU
import Luwu.Schema.Builders qualified as S
import System.Timeout (timeout)

--------------------------------------------------------------------------------
-- 分区
--------------------------------------------------------------------------------

-- | 一个分区：负责哪些地区的源，关注什么。
data Desk = Desk
  { deskName :: Text
  , regions :: [Text]
  , ring :: Ring
  , focus :: Text
  }

desks :: [Desk]
desks =
  [ Desk "中国大陆" ["中国大陆"] Core "中国大陆的政治、外交、经济、军事、科技与社会"
  , Desk "港澳台" ["港澳", "台湾"] Core "香港、澳门、台湾，以及两岸关系"
  , Desk "日本" ["日本"] Core "日本的政治、外交、经济、社会，以及日本与周边国家的关系"
  , Desk "朝鲜半岛" ["朝鲜半岛"] Core "韩国、朝鲜及半岛局势"
  , Desk "东南亚" ["东南亚"] Core "东南亚各国（越南、泰国、菲律宾、印尼、马来西亚、新加坡、缅甸、柬埔寨、老挝、文莱、东帝汶）以及东盟"
  , Desk "外部视角" [] Outer "东亚以外的媒体如何报道东亚"
  ]

deskItems :: Desk -> [Item] -> [Item]
deskItems desk = filter \item -> case desk.ring of
  Outer -> item.ring == Outer
  Core -> item.ring == Core && item.region `elem` desk.regions

--------------------------------------------------------------------------------
-- 环境与运行结果
--------------------------------------------------------------------------------

data Env = Env
  { config :: Config
  , access :: Llm
  , reader :: Reader
  , collection :: Collection
  , itemsById :: Map.Map Text Item
  , primary :: (Text, LMo.Model)
  , fallback :: Maybe (Text, LMo.Model)
  , primaryFailures :: IORef Int
  -- ^ 本次运行里主模型不合格的次数。达到两次后，之后的运行直接用备用模型。
  }

-- | 一次智能体运行的结果。
data Run a = Run
  { value :: Maybe a
  , modelName :: Text
  , inputTokens :: Int
  , outputTokens :: Int
  , failure :: Maybe Text
  }

data DeskReport = DeskReport
  { desk :: Text
  , part :: Text
  , headlineCount :: Int
  , model :: Text
  , stories :: [Story]
  , problems :: [Text]
  , inputTokens :: Int
  , outputTokens :: Int
  }
  deriving stock (Show, Generic)

instance ToJSON DeskReport where
  toJSON = genericToJSON fieldOptions

instance FromJSON DeskReport where
  parseJSON = genericParseJSON fieldOptions

data EditorReport = EditorReport
  { edition :: Maybe Edition
  , model :: Text
  , problems :: [Text]
  , inputTokens :: Int
  , outputTokens :: Int
  }
  deriving stock (Show, Generic)

instance ToJSON EditorReport where
  toJSON = genericToJSON fieldOptions

--------------------------------------------------------------------------------
-- 分区编辑
--------------------------------------------------------------------------------

-- | 运行全部分区编辑（标题太多的分区拆成几次）。
runDesks :: Env -> [Text] -> IO [DeskReport]
runDesks env selected = do
  semaphore <- newQSem env.config.deskConcurrency
  let chosen = [desk | desk <- desks, null selected || desk.deskName `elem` selected]
      jobs =
        [ (desk, label, chunk)
        | desk <- chosen
        , let items = deskItems desk env.collection.items
              chunks = chunksOf env.config.maxHeadlinesPerRun items
        , (index, chunk) <- zip [1 :: Int ..] chunks
        , let label = if length chunks == 1 then "" else T.pack (show index <> "/" <> show (length chunks))
        ]
  forConcurrently jobs \(desk, label, chunk) ->
    bracket_ (waitQSem semaphore) (signalQSem semaphore) (runDesk env desk label chunk)

runDesk :: Env -> Desk -> Text -> [Item] -> IO DeskReport
runDesk env desk part items = do
  let label = desk.deskName <> (if T.null part then "" else "（" <> part <> "）")
      known = Set.fromList (map (.itemId) items)
      check stories =
        [ "只提交了 " <> tshow (length stories) <> " 条稿件"
        | length items >= 30
        , length stories < 4
        ]
          <> chineseProblems [s.title <> s.summary | s <- stories]
      attempt model = do
        slot <- newIORef Nothing
        budget <- newIORef env.config.deskReadBudget
        let tools = [compiled (readTool env budget), compiled (submitStoriesTool known slot)]
        runAgent env label model (deskSystemPrompt env desk) tools (deskPrompt env desk items) submitNudge slot
  (run, problems) <- withFallback env label attempt check
  pure
    DeskReport
      { desk = desk.deskName
      , part
      , headlineCount = length items
      , model = run.modelName
      , stories = fromMaybe [] run.value
      , problems
      , inputTokens = run.inputTokens
      , outputTokens = run.outputTokens
      }
 where
  submitNudge = "你还没有调用 submit_stories。请现在根据已有信息调用 submit_stories 提交稿件。"

deskSystemPrompt :: Env -> Desk -> Text
deskSystemPrompt env desk =
  T.unlines $
    [ "你是《文々。新聞》东亚版的" <> desk.deskName <> "编辑，主编是射命丸文。"
    , "任务：从给出的今日新闻标题中，整理出与" <> desk.focus <> "有关的重要新闻稿件。"
    , ""
    , "规则："
    , "1. 同一事件被多家媒体报道时合并成一条稿件，sources 里列出每家媒体的条目编号，note 用一句中文写这家媒体的角度、口径或独有信息；各方说法不一时要点明分歧。"
    , "2. 只依据给出的标题、摘要和用 read_article 读到的正文写作，不得编造事实、数字或引语；拿不准的细节宁可不写。"
    , "3. title 和 summary 一律用简体中文。summary 写 2 到 4 句，交代谁做了什么、背景和影响。"
    , "4. importance 取 1 到 5：5 是影响整个地区或国际格局的大事，1 是地方小事。体育、娱乐、天气、一般社会案件除非影响重大，否则不收。"
    , "5. 标题含义不明、或事件重要但细节不足时，可用 read_article 细读正文，最多 " <> tshow env.config.deskReadBudget <> " 次。"
    , "6. 最后调用一次 submit_stories，提交 6 到 20 条稿件，按重要性从高到低排列。"
    , namingRule
    ]
      <> outerRules
 where
  outerRules = case desk.ring of
    Core -> []
    Outer ->
      [ ""
      , "外部视角的特别规则：这些标题来自东亚以外的媒体，已按关键词预筛，其中很多只是顺带提到东亚。只挑两类："
      , "（甲）东亚国家、企业或人物对外输出（外交、投资、贸易、军事、科技、文化）在其他地区引起的报道；"
      , "（乙）源头不在东亚、但会影响东亚的事件，例如美国或欧洲的对华政策、关税与制裁、地区冲突对东亚的牵连。"
      , "note 写清这家外国媒体的立场或角度。"
      ]

deskPrompt :: Env -> Desk -> [Item] -> Text
deskPrompt env desk items =
  T.unlines $
    [ "今天是 " <> editionDate env.collection.editionDay <> "（东八区）。"
    , desk.deskName <> "共有 " <> tshow (length items) <> " 条标题，格式为：[条目编号] 媒体 | 时间 | 标题 | 摘要（如有）"
    , ""
    ]
      <> map headlineLine items

headlineLine :: Item -> Text
headlineLine item =
  "[" <> item.itemId <> "] " <> item.sourceName <> " | " <> time <> " | " <> item.title <> brief
 where
  time = maybe (maybe "-" (T.pack . formatTime defaultTimeLocale "%m-%d") item.day) formatEastAsia item.published
  brief
    | T.null item.summary || item.summary == item.title = ""
    | otherwise = " | " <> T.take 90 item.summary

--------------------------------------------------------------------------------
-- 主编
--------------------------------------------------------------------------------

-- | 主编把各分区的稿件编成一期。
runEditor :: Env -> [DeskReport] -> IO EditorReport
runEditor env reports = do
  let known = Map.keysSet env.itemsById
      supplied = sum [length r.stories | r <- reports]
      check edition =
        [ "头条只有 " <> tshow (length edition.headlines) <> " 条" | length edition.headlines < 3 ]
          <> [ "各栏目合计只有 " <> tshow total <> " 条，分区稿件有 " <> tshow supplied <> " 条" | let total = sum (map (length . (.stories)) edition.sections), total < min 20 (supplied `div` 2) ]
          <> [ "缺少编者按" | T.null (T.strip edition.editorial) ]
          <> chineseProblems (edition.editorial : [s.title <> s.summary | s <- allStories edition])
      attempt model = do
        slot <- newIORef Nothing
        budget <- newIORef env.config.editorReadBudget
        let tools =
              [ compiled (readTool env budget)
              , compiled (searchTool env)
              , compiled (publishTool known slot)
              ]
        runAgent env "主编" model (editorSystemPrompt env) tools (editorPrompt env reports) publishNudge slot
  (run, problems) <- withFallback env "主编" attempt check
  pure
    EditorReport
      { edition = run.value
      , model = run.modelName
      , problems
      , inputTokens = run.inputTokens
      , outputTokens = run.outputTokens
      }
 where
  publishNudge = "你还没有调用 publish_edition。请现在调用 publish_edition 提交整期日报。"

allStories :: Edition -> [Story]
allStories edition = edition.headlines <> concatMap (.stories) edition.sections <> edition.outsideView

editorSystemPrompt :: Env -> Text
editorSystemPrompt env =
  T.unlines
    [ "你是射命丸文，幻想乡的鸦天狗记者，《文々。新聞》的主编。今天要编的是东亚版日报，读者是关心东亚和东南亚局势的中文读者。"
    , ""
    , "各分区编辑已经交来稿件，每条稿件附有条目编号。请编排一期日报，规则如下："
    , "1. headlines 选 3 到 6 条全区最重要的新闻，可以来自任何分区；被选作头条的稿件不要在分区栏目里重复出现。"
    , "2. sections 依次为：中国大陆、港澳台、日本、朝鲜半岛、东南亚。每栏 5 到 10 条，按重要性排列；分区编辑给出的重要性在 3 以上的稿件，除非与别的稿件重复，都应收入。desk 字段写栏目名。"
    , "3. outside_view 放 3 到 8 条外部视角的稿件：东亚对外输出的新闻，或源头不在东亚但影响东亚的事件。"
    , "4. 不同分区写的同一事件要合并成一条，保留各方的 sources 与 note，并在 summary 里点明各方说法的差异。"
    , "5. 可以改写标题和摘要，使其更准确简洁，但不得编造事实、数字或引语。sources 里的 item_id 必须来自分区稿件或 search_items 的结果。"
    , "6. 可以用 search_items 查找其他媒体（包括未进入分区的外国媒体）对同一事件的报道并补进 sources；必要时用 read_article 核实，最多 " <> tshow env.config.editorReadBudget <> " 次。"
    , "7. editorial 用射命丸文的口吻写 2 到 4 句编者按：语气轻快、自信，带一点天狗记者的自负，但内容必须准确，点出今天最值得关注的一两件事。"
    , "8. 全部文字用简体中文。最后调用一次 publish_edition 提交。"
    , namingRule
    ]

-- | 译名规范。
namingRule :: Text
namingRule =
  "译名按中国大陆通行的写法：朝鲜（不写北朝鲜）、韩国、首尔、平壤，日本首相、韩国总统等职务照常写；日本、韩国的人名用汉字写法，查不到汉字时保留原文。"

editorPrompt :: Env -> [DeskReport] -> Text
editorPrompt env reports =
  T.unlines $
    ("今天是 " <> editionDate env.collection.editionDay <> "（东八区）。以下是各分区交来的稿件，格式为：[重要性] 标题｜摘要｜来源：条目编号（媒体角度）")
      : concatMap section grouped
 where
  grouped = Map.toList (Map.fromListWith (flip (<>)) [(r.desk, r.stories) | r <- reports])
  section (name, stories) = "" : ("## " <> name) : map storyLine (sortOn (Down . (.importance)) stories)
  storyLine story =
    "- [" <> tshow story.importance <> "] " <> story.title <> "｜" <> story.summary <> "｜来源："
      <> T.intercalate "；" [ref.itemId <> sourceLabel ref.itemId <> "（" <> ref.note <> "）" | ref <- story.sources]
  sourceLabel identifier = maybe "" (\item -> " " <> item.sourceName) (Map.lookup identifier env.itemsById)

-- | 主编失败时，直接用各分区的稿件拼一期。
fallbackEdition :: [DeskReport] -> Edition
fallbackEdition reports =
  Edition
    { editorial = "（主编今天没能按时交稿，以下由各分区编辑的稿件直接拼版。）"
    , headlines = take 4 (sortOn (Down . (.importance)) coreStories)
    , sections =
        [ Section{desk = name, stories = sortOn (Down . (.importance)) (concat [r.stories | r <- reports, r.desk == name])}
        | Desk{deskName = name, ring = Core} <- desks
        ]
    , outsideView = concat [r.stories | r <- reports, r.desk == "外部视角"]
    }
 where
  coreStories = concat [r.stories | r <- reports, r.desk /= "外部视角"]

--------------------------------------------------------------------------------
-- 工具
--------------------------------------------------------------------------------

compiled :: LT.AgentTool p -> LT.SomeTool
compiled tool = either (error . ("工具的参数模式有误：" <>) . show) id (LT.compileTool tool)

textResult :: Text -> LT.ToolResult
textResult text = LT.toolResult [LC.mkText text]

stopResult :: Text -> LT.ToolResult
stopResult text = (textResult text){LT.terminate = True}

annotated :: Text -> S.Annotations
annotated text = S.defaultAnnotations{S.description = Just text}

stringField :: Text -> Value
stringField text = S.str S.defaultStrOptions{S.strAnnotations = annotated text}

objectOf :: [(Key, S.Property)] -> Value
objectOf properties = S.obj properties S.defaultObjectOptions

arrayOf :: Value -> Int -> Text -> Value
arrayOf element least text =
  S.arr element S.defaultArrOptions{S.arrAnnotations = annotated text, S.minItems = Just least}

sourceRefSchema :: Value
sourceRefSchema =
  objectOf
    [ ("item_id", S.Required (stringField "条目编号，例如 nhk-3"))
    , ("note", S.Required (stringField "这家媒体的报道角度、口径或独有信息，一句中文"))
    ]

storySchema :: Value
storySchema =
  objectOf
    [ ("title", S.Required (stringField "简体中文标题"))
    , ("summary", S.Required (stringField "简体中文摘要，2 到 4 句"))
    , ( "importance"
      , S.Required
          ( S.int
              S.defaultNumberOptions
                { S.numberAnnotations = annotated "重要性，1 到 5"
                , S.minimum = Just 1
                , S.maximum = Just 5
                }
          )
      )
    , ("sources", S.Required (arrayOf sourceRefSchema 1 "报道这一事件的条目"))
    ]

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

newtype StoriesParams = StoriesParams [Story]

instance FromJSON StoriesParams where
  parseJSON = withObject "StoriesParams" \o -> StoriesParams <$> o .: "stories"

-- | 分区编辑提交稿件。
submitStoriesTool :: Set.Set Text -> IORef (Maybe [Story]) -> LT.AgentTool StoriesParams
submitStoriesTool known slot =
  L.agentTool
    "submit_stories"
    "提交本分区整理好的稿件。只调用一次；条目编号有误时会返回错误，改正后重新提交。"
    (L.jsonParams (objectOf [("stories", S.Required (arrayOf storySchema 1 "稿件，按重要性从高到低"))]))
    \_ (StoriesParams stories) _ _ ->
      case unknownIds known stories of
        [] -> do
          writeIORef slot (Just stories)
          pure (stopResult ("已收到 " <> tshow (length stories) <> " 条稿件。"))
        bad -> pure (LT.errorToolResult ("以下条目编号不存在，请改正后重新提交：" <> T.intercalate "、" bad))

-- | 主编提交整期日报。
publishTool :: Set.Set Text -> IORef (Maybe Edition) -> LT.AgentTool Edition
publishTool known slot =
  L.agentTool
    "publish_edition"
    "提交整期日报。只调用一次；条目编号有误时会返回错误，改正后重新提交。"
    (L.jsonParams editionSchema)
    \_ edition _ _ ->
      case unknownIds known (allStories edition) of
        [] -> do
          writeIORef slot (Just edition)
          pure (stopResult "日报已提交。")
        bad -> pure (LT.errorToolResult ("以下条目编号不存在，请改正后重新提交：" <> T.intercalate "、" bad))
 where
  editionSchema =
    objectOf
      [ ("editorial", S.Required (stringField "射命丸文的编者按，2 到 4 句"))
      , ("headlines", S.Required (arrayOf storySchema 1 "今日头条，3 到 6 条"))
      ,
        ( "sections"
        , S.Required
            ( arrayOf
                ( objectOf
                    [ ("desk", S.Required (stringField "栏目名：中国大陆、港澳台、日本、朝鲜半岛或东南亚"))
                    , ("stories", S.Required (arrayOf storySchema 0 "本栏目的稿件"))
                    ]
                )
                1
                "分区栏目"
            )
        )
      , ("outside_view", S.Required (arrayOf storySchema 0 "外部视角，3 到 8 条"))
      ]

unknownIds :: Set.Set Text -> [Story] -> [Text]
unknownIds known stories = Set.toList (Set.fromList [ref.itemId | story <- stories, ref <- story.sources, not (Set.member ref.itemId known)])

--------------------------------------------------------------------------------
-- 运行智能体
--------------------------------------------------------------------------------

{- | 先用主模型；产出不合格时换备用模型重跑。返回采用的那次结果和全部问题记录。
备用模型也不合格时，取两次里有产出的那次。
-}
withFallback :: Env -> Text -> ((Text, LMo.Model) -> IO (Run a)) -> (a -> [Text]) -> IO (Run a, [Text])
withFallback env label attempt check = do
  failures <- readIORef env.primaryFailures
  case env.fallback of
    Just backup
      | failures >= 2 -> do
          say ("[" <> label <> "] " <> fst env.primary <> " 本次已 " <> tshow failures <> " 次不合格，直接使用 " <> fst backup)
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
            say ("[" <> label <> "] " <> fst env.primary <> " 的产出不合格（" <> T.intercalate "；" firstProblems <> "），改用 " <> fst backup)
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
runAgent :: Env -> Text -> (Text, LMo.Model) -> Text -> [LT.SomeTool] -> Text -> Text -> IORef (Maybe a) -> IO (Run a)
runAgent env label (name, model) system tools prompt nudge slot = do
  let options :: L.AgentOptions Void
      options =
        (L.defaultOptions env.access.streamFn)
          { L.initialState =
              L.emptyInitialState
                { L.initialSystemPrompt = Just system
                , L.initialModel = Just model
                , L.initialTools = Just tools
                }
          }
  agent <- L.newAgent options
  turns <- newIORef (0 :: Int)
  L.setFinishTurn agent . Just $ \_ _ -> do
    count <- atomicModifyIORef' turns \n -> (n + 1, n + 1)
    pure (if count >= env.config.maxTurns then Just L.EndTurn else Nothing)
  _ <- L.subscribe agent (logEvent label)
  say ("[" <> label <> "] 开始，模型 " <> name)
  outcome <- try . timeout (env.config.agentTimeoutMinutes * 60 * 1_000_000) $ do
    L.prompt agent (L.TextPrompt prompt [])
    submitted <- readIORef slot
    when (isNothing submitted) do
      -- 催交只再给两轮：仍不提交就算不合格，换备用模型。
      writeIORef turns (env.config.maxTurns - 2)
      say ("[" <> label <> "] 没有提交，催一次")
      L.prompt agent (L.TextPrompt nudge [])
  state <- L.agentState agent
  value <- readIORef slot
  let usages = [message.usage | LM.MAssistant message <- state.messages]
      failure = case outcome of
        Left (exception :: SomeException) -> Just (T.pack (displayException exception))
        Right Nothing -> Just "超时"
        Right (Just ()) -> state.errorMessage
  say ("[" <> label <> "] 结束" <> maybe "" ("：" <>) failure)
  pure
    Run
      { value
      , modelName = name
      , inputTokens = sum [u.input + u.cacheRead | u <- usages]
      , outputTokens = sum [u.output | u <- usages]
      , failure
      }

logEvent :: Text -> L.AgentListener Void
logEvent label event _ = case event of
  L.ToolExecutionStart _ tool arguments -> say ("[" <> label <> "] 调用 " <> tool <> " " <> T.take 80 (cleanText (tshow arguments)))
  L.ToolExecutionEnd _ tool result isError _
    | isError -> say ("[" <> label <> "] " <> tool <> " 出错：" <> T.take 160 (LC.contentText " " result.content))
  L.TurnEnd message _ ->
    say . T.concat $
      [ "[" <> label <> "] 一轮结束：耗时 "
      , maybe "?" (\d -> tshow (d.milliseconds `div` 1000)) message.durationMs
      , " 秒，输入 " <> tshow (message.usage.input + message.usage.cacheRead)
      , "，输出 " <> tshow message.usage.output <> " 词元"
      , maybe "" (\problem -> "，模型出错：" <> T.take 200 problem) message.errorMessage
      ]
  _ -> pure ()

--------------------------------------------------------------------------------
-- 辅助
--------------------------------------------------------------------------------

-- | 文字里汉字太少，多半是模型没按要求用中文写。
chineseProblems :: [Text] -> [Text]
chineseProblems texts
  | total < 40 = []
  | fromIntegral han / fromIntegral total < (0.35 :: Double) = ["中文比例过低（" <> tshow (han * 100 `div` total) <> "%）"]
  | otherwise = []
 where
  joined = T.concat texts
  total = T.length (T.filter (not . isSpace) joined)
  han = T.length (T.filter (\c -> ord c >= 0x4E00 && ord c <= 0x9FFF) joined)

editionDate :: Day -> Text
editionDate = T.pack . formatTime defaultTimeLocale "%Y 年 %-m 月 %-d 日"

chunksOf :: Int -> [a] -> [[a]]
chunksOf size items
  | null items = []
  | length items <= size = [items]
  | otherwise =
      -- 均分，避免最后一块只有几条。
      let pieces = (length items + size - 1) `div` size
          each = (length items + pieces - 1) `div` pieces
       in go each items
 where
  go _ [] = []
  go n xs = let (h, t) = splitAt n xs in h : go n t

tshow :: (Show a) => a -> Text
tshow = T.pack . show
