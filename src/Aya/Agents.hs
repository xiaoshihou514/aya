{- | 编辑部：分区编辑与主编，都是陆吾的 'L.Agent'。

* 分区编辑按地区采写：读本地区的标题，必要时细读正文，按消息体裁写成稿件，用 @submit_stories@ 交稿；
* 主编按版面编排：读各分区的稿件，选定头条，把稿件安排到要闻、时政外交、经济科技、安全社会、
  国际视野各版，合并跨分区的同一事件，写一篇署名评论，用 @publish_edition@ 交版。

写作规范（@prompts/写作规范.md@）在运行时读入，放进两类编辑的系统提示词。提交工具校验结构与编号，
不合格时以出错的工具结果返回，模型改正后重交；提交成功的结果带 @terminate@，循环就此停下。
主模型的产出不合格（没有提交、篇数太少、不是中文）时换备用模型重跑。
-}
module Aya.Agents (
  Desk (..),
  desks,
  Env (..),
  DeskReport (..),
  EditorReport (..),
  runDesks,
  runEditor,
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
import Data.Aeson (FromJSON (..), Key, ToJSON (..), Value (..), genericParseJSON, genericToJSON, withObject, (.:))
import Data.Char (isSpace, ord)
import Data.IORef
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, defaultTimeLocale, formatTime)
import Data.Void (Void)
import GHC.Generics (Generic)
import Luwu qualified as L
import Luwu.Agent.Tool qualified as LT
import Luwu.Ai.Content qualified as LC
import Luwu.Ai.Message qualified as LM
import Luwu.Ai.Model qualified as LMo
import Luwu.Ai.Time qualified as LTime (Milliseconds (..))
import Luwu.Ai.Usage qualified as LU (Usage (..))
import Luwu.Schema.Builders qualified as S
import System.Timeout (timeout)

--------------------------------------------------------------------------------
-- 分区
--------------------------------------------------------------------------------

-- | 一个分区：负责哪些地区的源，关注什么。@code@ 用作稿件编号的前缀。
data Desk = Desk
  { deskName :: Text
  , code :: Text
  , regions :: [Text]
  , ring :: Ring
  , focus :: Text
  }

desks :: [Desk]
desks =
  [ Desk "中国大陆" "CN" ["中国大陆"] Core "中国大陆的政治、外交、经济、军事、科技与社会"
  , Desk "中国港澳台" "HT" ["中国香港", "中国台湾"] Core "中国香港、中国澳门、中国台湾，以及两岸关系"
  , Desk "日本" "JP" ["日本"] Core "日本的政治、外交、经济、社会，以及日本与周边国家的关系"
  , Desk "朝鲜半岛" "KR" ["朝鲜半岛"] Core "韩国、朝鲜及半岛局势"
  , Desk "东南亚" "SEA" ["东南亚"] Core "东南亚各国（越南、泰国、菲律宾、印尼、马来西亚、新加坡、缅甸、柬埔寨、老挝、文莱、东帝汶）以及东盟"
  , Desk "外部视角" "EXT" [] Outer "东亚以外的媒体如何报道东亚"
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
  , style :: Text
  -- ^ 写作规范全文。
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
  , stories :: [Filed]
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
  { layout :: Maybe Layout
  , model :: Text
  , problems :: [Text]
  , inputTokens :: Int
  , outputTokens :: Int
  }
  deriving stock (Show, Generic)

instance ToJSON EditorReport where
  toJSON = genericToJSON fieldOptions

instance FromJSON EditorReport where
  parseJSON = genericParseJSON fieldOptions

--------------------------------------------------------------------------------
-- 分区编辑
--------------------------------------------------------------------------------

-- | 运行全部分区编辑（标题太多的分区拆成几次）。
runDesks :: Env -> [Text] -> IO [DeskReport]
runDesks env selected = do
  semaphore <- newQSem env.config.deskConcurrency
  let chosen = [desk | desk <- desks, null selected || desk.deskName `elem` selected]
      jobs =
        [ (desk, index, length chunks, chunk)
        | desk <- chosen
        , let chunks = chunksOf env.config.maxHeadlinesPerRun (deskItems desk env.collection.items)
        , (index, chunk) <- zip [1 :: Int ..] chunks
        ]
  forConcurrently jobs \(desk, index, total, chunk) ->
    bracket_ (waitQSem semaphore) (signalQSem semaphore) (runDesk env desk index total chunk)

runDesk :: Env -> Desk -> Int -> Int -> [Item] -> IO DeskReport
runDesk env desk index total items = do
  let part = if total == 1 then "" else tshow index <> "/" <> tshow total
      prefix = desk.code <> (if total == 1 then "" else tshow index)
      label = desk.deskName <> (if T.null part then "" else "（" <> part <> "）")
      known = Set.fromList (map (.itemId) items)
      names = Map.fromList [(item.itemId, item.sourceName) | item <- items]
      check stories =
        [ "只交了 " <> tshow (length stories) <> " 篇稿件"
        | length items >= 30
        , length stories < 5
        ]
          <> chineseProblems [s.headline <> s.lead | s <- stories]
      attempt model = do
        slot <- newIORef Nothing
        budget <- newIORef env.config.deskReadBudget
        let tools = [compiled (readTool env budget), compiled (submitStoriesTool desk known names slot)]
        runAgent env label model (deskSystemPrompt env desk) tools (deskPrompt env desk items) submitNudge slot
  (run, problems) <- withFallback env label attempt check
  pure
    DeskReport
      { desk = desk.deskName
      , part
      , headlineCount = length items
      , model = run.modelName
      , stories = zipWith (\n s -> Filed{storyId = prefix <> "-" <> tshow n, desk = desk.deskName, story = s}) [1 :: Int ..] (fromMaybe [] run.value)
      , problems
      , inputTokens = run.inputTokens
      , outputTokens = run.outputTokens
      }
 where
  submitNudge = "你还没有调用 submit_stories。请现在根据已有信息写好稿件，调用 submit_stories 交稿。"

deskBoards :: Desk -> [Text]
deskBoards desk = case desk.ring of
  Outer -> ["国际视野"]
  Core -> [name | (name, _) <- drop 1 boards, name /= "国际视野"]

deskSystemPrompt :: Env -> Desk -> Text
deskSystemPrompt env desk =
  T.unlines $
    [ "你是幻想乡新闻社《東亞視界》的" <> desk.deskName <> "编辑，主编是射命丸文。"
    , "任务：从给出的今日新闻标题中，选出与" <> desk.focus <> "有关、有新闻价值的事件，按消息体裁写成稿件。"
    , ""
    , "做法："
    , "1. 判断新闻价值：重要性（影响范围与程度）、时效性、显著性（涉及的国家、机构、人物）。体育、娱乐、天气、一般社会案件，除非影响重大，否则不选。"
    , "2. 一个事件写一篇稿件。几家媒体报道同一事件时写成综合消息，sources 里列出每家媒体的条目编号，note 按写作规范第四节第 7 条写这家媒体的侧重或独有信息。"
    , "3. 重要的事件写成消息（kind 为“消息”），主体 1 到 3 段；次要但值得一提的写成简讯（kind 为“简讯”），只写导语，不写主体和背景。"
    , "4. importance 取 1 到 5，按对整个东亚的影响打分，而不是按在本分区里的相对位置：5 只给影响整个东亚或牵动大国关系的事（例如大国首脑会晤、地区性军事危机、重大贸易与制裁措施），一个分区一般最多一两篇；4 是对一国全局有重大影响的事；3 是值得报道的一般要闻；2、1 是次要新闻。"
    , "5. board 填建议的版面：" <> T.intercalate "、" (deskBoards desk) <> "。region 填涉及的国家或地区，例如“日本”“韩国”“朝鲜”“中国香港”“中国台湾”。"
    , "6. 标题含义不明、或事件重要但细节不足时，用 read_article 细读正文，最多 " <> tshow env.config.deskReadBudget <> " 次，可以一次同时读几篇。读够了就交稿。"
    , "7. 措辞按写作规范第四节与第七节：消息来源只交代一次，间接引语用“表示”“指出”等，不用“说”，不写“报道说”“消息说”，不用口语。交稿时程序会检查这些措辞，不合格的句子会被退回。"
    , "8. 最后调用一次 submit_stories，交 6 到 15 篇稿件，按重要性从高到低排列。"
    ]
      <> outerRules
      <> ["", env.style]
 where
  outerRules = case desk.ring of
    Core -> []
    Outer ->
      [ ""
      , "外部视角的特别规则：这些标题来自东亚以外的媒体，已按关键词预筛，其中很多只是顺带提到东亚。只选两类："
      , "（甲）东亚国家、企业或人物对外输出（外交、投资、贸易、军事、科技、文化）在其他地区引起的报道；"
      , "（乙）源头不在东亚、但会影响东亚的事件，例如美国或欧洲的对华政策、关税与制裁、地区冲突对东亚的牵连。"
      , "这类稿件的电头写外国媒体所在地或事件发生地；note 写清这家外国媒体的立场或角度。"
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

-- | 主编按版面编排全部分区稿件，并写评论。
runEditor :: Env -> [DeskReport] -> IO EditorReport
runEditor env reports = do
  let filed = concatMap (.stories) reports
      filedMap = Map.fromList [(f.storyId, f) | f <- filed]
      important = length [() | f <- filed, f.story.importance >= 3]
      check layout =
        [ "只编排了 " <> tshow placed <> " 篇，重要性 3 以上的稿件有 " <> tshow important <> " 篇"
        | let placed = sum [length p.stories | p <- layout.pages]
        , placed < min 40 ((important * 3 + 4) `div` 5)
        ]
          <> [ "评论太短（" <> tshow len <> " 字）" | let len = T.length (T.concat layout.commentary), len < 600 ]
          <> chineseProblems (layout.commentaryTitle : layout.commentary)
      attempt model = do
        slot <- newIORef Nothing
        budget <- newIORef env.config.editorReadBudget
        let tools =
              [ compiled (viewStoryTool filedMap)
              , compiled (searchTool env)
              , compiled (readTool env budget)
              , compiled (publishTool (Map.keysSet env.itemsById) filedMap slot)
              ]
        runAgent env "主编" model (editorSystemPrompt env) tools (editorPrompt env reports) publishNudge slot
  (run, problems) <- withFallback env "主编" attempt check
  pure
    EditorReport
      { layout = run.value
      , model = run.modelName
      , problems
      , inputTokens = run.inputTokens
      , outputTokens = run.outputTokens
      }
 where
  publishNudge = "你还没有调用 publish_edition。请现在调用 publish_edition 交版。"

editorSystemPrompt :: Env -> Text
editorSystemPrompt env =
  T.unlines $
    [ "你是射命丸文，幻想乡新闻社《東亞視界》的主编。今天要编当日的报纸，读者是关心东亚和东南亚局势的中文读者。"
    , "各分区编辑已经按地区交来稿件，稿件编号形如 JP-3。你的工作是按版面编排，而不是按地区编排。"
    , ""
    , "本报的版面："
    ]
      <> ["- " <> name <> "：" <> duty | (name, duty) <- boards]
      <> [ ""
         , "编排规则："
         , "1. 要闻版：第一篇是全报头条（role 为“头条”），再放 3 到 5 篇重要新闻。全报只有一篇头条。各分区的重要性是各自打的分，不能跨分区直接比较；头条要比较各事件对整个东亚的影响：牵动大国关系、地区安全格局或多国经济的事件优先于一国内部的人事与程序，即使后者在本国很重要。"
         , "2. 其余各版按分工编排，不按地区；同一版里来自不同地区的稿件按重要性排列，第一篇是本版头条，role 也写“头条”。每版 4 到 12 篇，其中次要的用 role“简讯”。"
         , "3. 国际视野版放外部视角的稿件。上了要闻版的稿件不再在其他版重复。"
         , "4. 不同分区写的同一事件要合并：refs 列出全部稿件编号，把最完整的一篇放在最前面。最好写出合并后的主题、导语、主体，综合各方的说法；不写时，排版用第一篇的正文并合并全部来源。"
         , "5. 重要性在 4 以上的稿件必须全部用上（可以合并）；重要性 3 以上的至少用七成；其余视版面安排为简讯或舍弃。"
         , "6. 标题、电头、导语、主体不合规范时可以改写，给出改写后的字段；不改的字段省略。要看稿件全文用 view_story。"
         , "7. 需要补充其他媒体（包括没有进入分区的外国媒体）的报道时，用 search_items 查找，放进 extra_sources；必要时用 read_article 核实，最多 " <> tshow env.config.editorReadBudget <> " 次。"
         , "8. 评论：栏目名“东亚时评”，由你署名，按写作规范第八节写，700 到 1000 字，分 4 到 6 段。以职业评论员的身份写作：引论以本期新闻为由头亮明论点，本论每段一个分论点并用本期稿件的事实论证，结论回扣论点、提出明确判断。用语庄重，不用比喻式俏皮话和口语，不用人设口吻。commentary_title 是表达论点的判断句。合并改写的稿件同样遵守措辞要求。"
         , "9. 最后调用一次 publish_edition 交版。"
         , ""
         , env.style
         ]

editorPrompt :: Env -> [DeskReport] -> Text
editorPrompt env reports =
  T.unlines $
    [ "今天是 " <> editionDate env.collection.editionDay <> "（东八区）。"
    , "各分区共交来 " <> tshow (length filed) <> " 篇稿件，其中重要性 4 以上 " <> tshow (count 4) <> " 篇，3 以上 " <> tshow (count 3) <> " 篇。"
    , "按建议版面统计：" <> T.intercalate "，" [name <> " " <> tshow n <> " 篇" | (name, n) <- Map.toList byBoard] <> "。"
    , "稿件格式为：[稿件编号] 重要性｜建议版面｜体裁｜地区｜主题｜导语｜来源"
    ]
      <> concatMap section grouped
 where
  filed = concatMap (.stories) reports
  count least = length [() | f <- filed, f.story.importance >= least]
  byBoard = Map.fromListWith (+) [(f.story.board, 1 :: Int) | f <- filed]
  grouped = Map.toList (Map.fromListWith (flip (<>)) [(r.desk, r.stories) | r <- reports])
  section (name, deskFiled) = "" : ("## " <> name) : map line (sortOn (\f -> Down f.story.importance) deskFiled)
  line f =
    let s = f.story
     in "[" <> f.storyId <> "] " <> tshow s.importance <> "｜" <> s.board <> "｜" <> s.kind <> "｜" <> s.region <> "｜" <> s.headline <> "｜" <> T.take 120 s.lead <> "｜"
          <> T.intercalate "、" [maybe ref.itemId (.sourceName) (Map.lookup ref.itemId env.itemsById) | ref <- s.sources]

--------------------------------------------------------------------------------
-- 工具
--------------------------------------------------------------------------------

compiled :: LT.AgentTool p -> LT.SomeTool
compiled tool = either (error . ("工具的参数模式有误：" <>) . show) id (LT.compileTool tool)

textResult :: Text -> LT.ToolResult
textResult text = LT.toolResult [LC.mkText text]

stopResult :: Text -> LT.ToolResult
stopResult text = (textResult text){LT.terminate = True}

problemsResult :: [Text] -> LT.ToolResult
problemsResult problems = LT.errorToolResult ("提交没有通过检查，请改正后重新提交：\n" <> T.unlines (map ("- " <>) problems))

annotated :: Text -> S.Annotations
annotated text = S.defaultAnnotations{S.description = Just text}

stringField :: Text -> Value
stringField text = S.str S.defaultStrOptions{S.strAnnotations = annotated text}

choice :: [Text] -> Text -> Value
choice options text = S.oneOf (map String options) (annotated text)

objectOf :: [(Key, S.Property)] -> Value
objectOf properties = S.obj properties S.defaultObjectOptions

arrayOf :: Value -> Int -> Text -> Value
arrayOf element least text =
  S.arr element S.defaultArrOptions{S.arrAnnotations = annotated text, S.minItems = Just least}

sourceRefSchema :: Value
sourceRefSchema =
  objectOf
    [ ("item_id", S.Required (stringField "条目编号，例如 nhk-3"))
    , ("note", S.Required (stringField "这家媒体的报道角度、口径或独有信息，一句话"))
    ]

storySchema :: [Text] -> Value
storySchema allowedBoards =
  objectOf
    [ ("kicker", S.Optional (stringField "引题，可省略"))
    , ("headline", S.Required (stringField "主题，实题，一般不超过 18 个字"))
    , ("subheadline", S.Optional (stringField "副题，可省略"))
    , ("dateline", S.Required (stringField "电头里的地点和日期，例如“东京12月10日”"))
    , ("lead", S.Required (stringField "导语，一到两句话"))
    , ("body", S.Optional (arrayOf (stringField "一段") 0 "主体各段；消息写 1 到 3 段，简讯省略"))
    , ("background", S.Optional (stringField "背景，一段，可省略"))
    , ("kind", S.Required (choice ["消息", "简讯"] "体裁"))
    , ("board", S.Required (choice allowedBoards "建议的版面"))
    , ("region", S.Required (stringField "涉及的国家或地区"))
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

newtype StoryParams = StoryParams Text

instance FromJSON StoryParams where
  parseJSON = withObject "StoryParams" \o -> StoryParams <$> o .: "story_id"

-- | 主编查看一篇分区稿件的全文。
viewStoryTool :: Map.Map Text Filed -> LT.AgentTool StoryParams
viewStoryTool filedMap =
  L.agentTool
    "view_story"
    "查看一篇分区稿件的全文：标题、电头、导语、主体、背景与各方来源。"
    (L.jsonParams (objectOf [("story_id", S.Required (stringField "稿件编号，例如 JP-3"))]))
    \_ (StoryParams identifier) _ _ ->
      pure case Map.lookup identifier filedMap of
        Nothing -> LT.errorToolResult ("没有这个稿件编号：" <> identifier)
        Just f ->
          let s = f.story
           in textResult . T.unlines $
                [ "稿件 " <> f.storyId <> "（" <> f.desk <> "，" <> s.kind <> "，重要性 " <> tshow s.importance <> "，建议版面 " <> s.board <> "）"
                , "引题：" <> fromMaybe "（无）" s.kicker
                , "主题：" <> s.headline
                , "副题：" <> fromMaybe "（无）" s.subheadline
                , "电头：" <> s.dateline
                , "导语：" <> s.lead
                ]
                  <> ["主体：" <> p | p <- s.body]
                  <> ["背景：" <> b | Just b <- [s.background]]
                  <> ["来源：" <> ref.itemId <> "（" <> ref.note <> "）" | ref <- s.sources]

newtype StoriesParams = StoriesParams [Story]

instance FromJSON StoriesParams where
  parseJSON = withObject "StoriesParams" \o -> StoriesParams <$> o .: "stories"

-- | 分区编辑交稿。
submitStoriesTool :: Desk -> Set.Set Text -> Map.Map Text Text -> IORef (Maybe [Story]) -> LT.AgentTool StoriesParams
submitStoriesTool desk known names slot =
  L.agentTool
    "submit_stories"
    "提交本分区写好的稿件。只调用一次；没有通过检查时会返回问题清单，改正后重新提交。"
    (L.jsonParams (objectOf [("stories", S.Required (arrayOf (storySchema (deskBoards desk)) 1 "稿件，按重要性从高到低"))]))
    \_ (StoriesParams stories) _ _ ->
      case concatMap (storyProblems known names) (zip [1 :: Int ..] stories) of
        [] -> do
          writeIORef slot (Just stories)
          pure (stopResult ("已收到 " <> tshow (length stories) <> " 篇稿件。"))
        problems -> pure (problemsResult problems)

-- | 一篇稿件的问题：编号不存在、消息没有主体、标题太长、措辞不合规范。
storyProblems :: Set.Set Text -> Map.Map Text Text -> (Int, Story) -> [Text]
storyProblems known names (index, s) =
  [ at <> "条目编号不存在：" <> ref.itemId | ref <- s.sources, not (Set.member ref.itemId known) ]
    <> [ at <> "体裁是消息，但没有主体" | s.kind == "消息", null (filter (not . T.null . T.strip) s.body) ]
    <> [ at <> "主题有 " <> tshow (T.length s.headline) <> " 个字，太长" | T.length s.headline > 30 ]
    <> [ at <> "缺少电头" | T.null (T.strip s.dateline) ]
    <> map (at <>) (wordingProblems (T.intercalate "。" (s.lead : s.body <> maybe [] pure s.background)))
    <> [ at <> "note 不必重复媒体名，也不以“报道”开头，请写这家媒体的侧重：" <> ref.note
       | ref <- s.sources
       , let media = Map.findWithDefault "\0" ref.itemId names
       , media `T.isPrefixOf` ref.note || "报道" `T.isPrefixOf` ref.note
       ]
 where
  at = "第 " <> tshow index <> " 篇（" <> s.headline <> "）："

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

-- | 主编交版。
publishTool :: Set.Set Text -> Map.Map Text Filed -> IORef (Maybe Layout) -> LT.AgentTool Layout
publishTool items filedMap slot =
  L.agentTool
    "publish_edition"
    "提交整期编排与评论。只调用一次；没有通过检查时会返回问题清单，改正后重新提交。"
    (L.jsonParams layoutSchema)
    \_ submitted _ _ -> do
      let (layout, fixes) = normalizeLayout filedMap submitted
      case layoutProblems items filedMap layout of
        [] -> do
          writeIORef slot (Just layout)
          pure (stopResult ("已交版。" <> (if null fixes then "" else "程序自动作了以下调整：\n" <> T.unlines (map ("- " <>) fixes))))
        problems -> pure (problemsResult problems)
 where
  placementSchema =
    objectOf
      [ ("refs", S.Required (arrayOf (stringField "稿件编号") 1 "引用的分区稿件编号；列出几篇表示合并"))
      , ("role", S.Required (choice ["头条", "消息", "简讯"] "在版面上的角色"))
      , ("kicker", S.Optional (stringField "改写后的引题"))
      , ("headline", S.Optional (stringField "改写后的主题；合并时必填"))
      , ("subheadline", S.Optional (stringField "改写后的副题"))
      , ("dateline", S.Optional (stringField "改写后的电头"))
      , ("lead", S.Optional (stringField "改写后的导语；合并时必填"))
      , ("body", S.Optional (arrayOf (stringField "一段") 0 "改写后的主体各段；合并时必填"))
      , ("background", S.Optional (stringField "改写后的背景"))
      , ("extra_sources", S.Optional (arrayOf sourceRefSchema 0 "补充的报道，条目编号来自 search_items"))
      ]
  layoutSchema =
    objectOf
      [ ("commentary_title", S.Required (stringField "评论的标题"))
      , ("commentary", S.Required (arrayOf (stringField "一段") 3 "评论的各段"))
      ,
        ( "pages"
        , S.Required
            ( arrayOf
                ( objectOf
                    [ ("board", S.Required (choice (map fst boards) "版面"))
                    , ("stories", S.Required (arrayOf placementSchema 1 "本版的稿件，按版面上的先后排列"))
                    ]
                )
                2
                "各版面，按版次排列"
            )
        )
      ]

-- | 整期编排里必须由主编改正的问题。机械性的问题由 'normalizeLayout' 自动处理。
layoutProblems :: Set.Set Text -> Map.Map Text Filed -> Layout -> [Text]
layoutProblems items filedMap layout =
  [ "稿件编号不存在：" <> r | r <- concatMap (.refs) placements, not (Map.member r filedMap) ]
    <> [ "补充来源的条目编号不存在：" <> ref.itemId | p <- placements, ref <- fromMaybe [] p.extraSources, not (Set.member ref.itemId items) ]
    <> [ "缺少要闻版" | null front ]
    <> [ "要闻版的第一篇应是全报头条（role 为“头条”）" | page <- take 1 front, not (startsWithLead page) ]
    <> [ "版面 " <> b <> " 出现了不止一次" | (b, n) <- Map.toList (Map.fromListWith (+) [(page.board, 1 :: Int) | page <- layout.pages]), n > 1 ]
    <> [ "评论请以职业评论员的身份写作，不用“" <> w <> "”" | w <- ["天狗", "诸位", "各位", "本记者", "射命丸", "主编"], any (w `T.isInfixOf`) (layout.commentaryTitle : layout.commentary) ]
    <> map ("评论：" <>) (wordingProblems (T.intercalate "。" layout.commentary))
    <> concat [map (("改写的稿件（" <> T.intercalate "、" p.refs <> "）：") <>) (wordingProblems (T.intercalate "。" (maybe [] pure p.lead <> fromMaybe [] p.body))) | p <- placements]
 where
  placements = concatMap (.stories) layout.pages
  front = [page | page <- layout.pages, page.board == "要闻"]
  startsWithLead page = case page.stories of
    first : _ -> first.role == "头条"
    [] -> False

{- | 自动处理编排里的机械性问题，返回调整后的编排与调整说明：

* 同一篇稿件安排了几次，只保留第一次；
* 各版只有第一篇可以是“头条”（本版头条），其余的“头条”改为“消息”；
* 重要性 4 以上却没有安排的稿件，补进它建议的版面；
* 重要性 3 以上的稿件用了不到七成时，按重要性补成简讯。

合并稿件没有写出合并后的正文时，排版直接用第一篇引用稿件的正文，并合并全部来源。
-}
normalizeLayout :: Map.Map Text Filed -> Layout -> (Layout, [Text])
normalizeLayout filedMap layout =
  (layout{pages = appended}, map ("去掉重复安排的稿件 " <>) duplicates <> demotions <> map describe additions)
 where
  (deduped, duplicates) = dedupePages Set.empty layout.pages
  dedupePages _ [] = ([], [])
  dedupePages seen (page : rest) =
    let (kept, seen', dropped) = foldl step ([], seen, []) page.stories
        step (acc, known, gone) placement =
          let fresh = filter (\r -> not (Set.member r known)) placement.refs
              repeated = filter (`Set.member` known) placement.refs
           in if null fresh
                then (acc, known, gone <> repeated)
                else (acc <> [placement{refs = fresh}], foldr Set.insert known fresh, gone <> repeated)
        (pages', more) = dedupePages seen' rest
     in (Page{board = page.board, stories = demote kept} : pages', dropped <> more)
  demote placements = zipWith (\i pl -> if i > (0 :: Int) && pl.role == "头条" then pl{role = "消息"} else pl) [0 ..] placements
  demotions =
    [ "版面 " <> page.board <> " 里第一篇之外的“头条”改为“消息”"
    | page <- layout.pages
    , any ((== "头条") . (.role)) (drop 1 page.stories)
    ]
  placed = Set.fromList (concatMap (.refs) (concatMap (.stories) deduped))
  unplaced = sortOn (\f -> Down f.story.importance) [f | f <- Map.elems filedMap, not (Set.member f.storyId placed)]
  important = [f | f <- Map.elems filedMap, f.story.importance >= 3]
  required = (length important * 7 + 9) `div` 10
  usedImportant = length [() | f <- important, Set.member f.storyId placed]
  mustAdd = [f | f <- unplaced, f.story.importance >= 4]
  topUp = take (max 0 (required - usedImportant - length mustAdd)) [f | f <- unplaced, f.story.importance == 3]
  additions = [(f, "消息") | f <- mustAdd] <> [(f, "简讯") | f <- topUp]
  describe (f, role) = "把 " <> f.storyId <> "（" <> f.story.headline <> "）作为" <> role <> "补进" <> targetBoard f
  targetBoard f = if f.story.board `elem` map fst boards && f.story.board /= "要闻" then f.story.board else "时政外交"
  appended = foldl addTo (ensureBoards deduped) additions
  ensureBoards pages = pages <> [Page{board = name, stories = []} | (name, _) <- boards, name `notElem` map (.board) pages, any ((== name) . targetBoard . fst) additions]
  addTo pages (f, role) =
    [ if page.board == targetBoard f then Page{board = page.board, stories = page.stories <> [simplePlacement f role]} else page
    | page <- pages
    ]
  simplePlacement f role =
    Placement
      { refs = [f.storyId]
      , role
      , kicker = Nothing
      , headline = Nothing
      , subheadline = Nothing
      , dateline = Nothing
      , lead = Nothing
      , body = Nothing
      , background = Nothing
      , extraSources = Nothing
      }

--------------------------------------------------------------------------------
-- 运行智能体
--------------------------------------------------------------------------------

{- | 先用主模型；产出不合格时换备用模型重跑。返回采用的那次结果和全部问题记录。
同一次运行里主模型已经两次不合格时，直接用备用模型。备用模型也不合格时，取有产出的那次。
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
                , L.initialThinkingLevel = Just env.access.thinking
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
    | isError -> say ("[" <> label <> "] " <> tool <> " 出错：" <> T.take 300 (LC.contentText " " result.content))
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
