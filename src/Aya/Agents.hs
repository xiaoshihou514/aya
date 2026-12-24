{- | 编辑部：分区编辑与主编，都是陆吾的 'L.Agent'。

* 分区编辑按地区采写：读本地区的标题，必要时细读正文，按消息体裁写成稿件，用 @submit_stories@ 交稿；
* 主编按版面编排：读各分区的稿件，选定头条，按各版的分工与选稿标准安排稿件，合并跨分区的同一事件，
  用 @publish_edition@ 交版。

分区、版面与选稿标准来自配置（@[[desks]]@、@[[boards]]@、@news_value@），写作规范
（@prompts/写作规范.md@）在运行时读入。提交工具校验结构与编号，不合格时以出错的工具结果返回，
模型改正后重交；提交成功的结果带 @terminate@，循环就此停下。
主模型的产出不合格（没有提交、篇数太少、不是中文）时换备用模型重跑。
-}
module Aya.Agents (
  DeskReport (..),
  EditorReport (..),
  runDesks,
  runEditor,
  stale,
) where

import Aya.Collect (Collection (..), mentionsKeywords)
import Aya.Config (Config (..), frontBoard)
import Aya.History
import Aya.Json (fieldOptions)
import Aya.Runtime
import Aya.Types
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.QSem
import Control.Exception (bracket_)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), genericParseJSON, genericToJSON, withObject, (.:))
import Data.IORef
import Data.List (partition, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Luwu qualified as L
import Luwu.Agent.Tool qualified as LT
import Luwu.Schema.Builders qualified as S

--------------------------------------------------------------------------------
-- 分区与版面
--------------------------------------------------------------------------------

{- | 交给分区的条目。外围分区收全部外围条目；主体分区收本分区地区的主体源，再加上其他地区
主体源里标题提到本分区 @keywords@ 的条目（排在后面，提示词里单列）。
-}
deskItems :: Desk -> [Item] -> [Item]
deskItems desk items = case desk.ring of
  Outer -> [item | item <- items, item.ring == Outer]
  Core -> own <> borrowed
 where
  core = [item | item <- items, item.ring == Core]
  own = filter (homeItem desk) core
  borrowed = [item | item <- core, not (homeItem desk item), mentionsKeywords (fromMaybe [] desk.keywords) item.title]

-- | 条目来自本分区地区的源。
homeItem :: Desk -> Item -> Bool
homeItem desk item = item.region `elem` desk.regions

-- | 分区可以建议的版面：外围分区只建议外围版面，主体分区建议要闻版以外的其余版面。
deskBoards :: Config -> Desk -> [Board]
deskBoards config desk = case [b | b <- rest, b.outer == (desk.ring == Outer)] of
  [] -> rest
  allowed -> allowed
 where
  rest = drop 1 config.boards

-- | 一个版面的分工与选稿标准，写进提示词。
boardLines :: Bool -> Board -> [Text]
boardLines withCounts b =
  ("- " <> b.name <> "：" <> b.duty <> (if withCounts then "（" <> tshow b.minStories <> " 到 " <> tshow b.maxStories <> " 篇）" else ""))
    : ["  · " <> c | c <- b.criteria]

-- | 疑似旧闻：与前几期的稿件字面上很像，又没有写明续报的新进展。
stale :: History -> Filed -> Bool
stale history f = isNothing f.story.followUp && isJust (resemble history f.story.headline f.story.lead)

-- | 稿件的旧闻标记，写给主编看。
freshness :: History -> Story -> Text
freshness history s = case (s.followUp, resemble history s.headline s.lead) of
  (Just new, _) -> "〔续报：" <> new <> "〕"
  (Nothing, Just (day, old)) -> "〔疑似旧闻：" <> shortDate day <> "《" <> old <> "》〕"
  _ -> ""

--------------------------------------------------------------------------------
-- 运行结果
--------------------------------------------------------------------------------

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

-- | 运行全部分区编辑（标题太多的分区拆成几次），结果按配置里分区的先后排列。
runDesks :: Env -> [Text] -> IO [DeskReport]
runDesks env selected = do
  semaphore <- newQSem env.config.deskConcurrency
  let chosen = [desk | desk <- env.config.desks, null selected || desk.name `elem` selected]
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
      label = desk.name <> (if T.null part then "" else "（" <> part <> "）")
      known = Set.fromList (map (.itemId) items)
      names = Map.fromList [(item.itemId, item.sourceName) | item <- items]
      allowed = map (.name) (deskBoards env.config desk)
      check stories =
        [ "只交了 " <> tshow (length stories) <> " 篇稿件"
        | length items >= 30
        , length stories < 5
        ]
          <> chineseProblems [s.headline <> s.lead | s <- stories]
      attempt model = do
        slot <- newIORef Nothing
        budget <- newIORef env.config.deskReadBudget
        let tools = [compiled (readTool env budget), compiled (submitStoriesTool allowed known names slot)]
        runAgent env (agentLimits env) label model (deskSystemPrompt env desk) tools (deskPrompt env desk items) submitNudge slot
  (run, problems) <- withFallback env label attempt check
  pure
    DeskReport
      { desk = desk.name
      , part
      , headlineCount = length items
      , model = run.modelName
      , stories = zipWith (\n s -> Filed{storyId = prefix <> "-" <> tshow n, desk = desk.name, story = s}) [1 :: Int ..] (fromMaybe [] run.value)
      , problems
      , inputTokens = run.inputTokens
      , outputTokens = run.outputTokens
      }
 where
  submitNudge = "你还没有调用 submit_stories。请现在根据已有信息写好稿件，调用 submit_stories 交稿。"

deskSystemPrompt :: Env -> Desk -> Text
deskSystemPrompt env desk =
  T.unlines $
    [ "你是幻想乡新闻社《東亞視界》的" <> desk.name <> "编辑，主编是射命丸文。"
    , "任务：从给出的今日新闻标题中，选出与" <> desk.focus <> "有关、有新闻价值的事件，按消息体裁写成稿件。"
    , ""
    , "做法："
    , "1. 判断新闻价值："
    ]
      <> ["   · " <> c | c <- env.config.newsValue]
      <> [ "2. 一个事件写一篇稿件。几家媒体报道同一事件时写成综合消息，sources 里列出每家媒体的条目编号，note 按写作规范第四节第 7 条写这家媒体的侧重或独有信息。"
         , "3. 重要的事件写成消息（kind 为“消息”），主体 1 到 3 段；次要但值得一提的写成简讯（kind 为“简讯”），只写导语，不写主体和背景。"
         , "4. importance 取 1 到 5，按下面的标尺打分，而不是按在本分区里的相对位置："
         ]
      <> ["   · " <> c | c <- env.config.importanceScale]
      <> [ "5. board 填建议的版面，按下面各版的分工与选稿标准判断；不符合任何一版标准的事件不写。region 填涉及的国家或地区，例如“日本”“韩国”“朝鲜”“中国香港”“中国台湾”。"
         ]
      <> concatMap (boardLines False) (deskBoards env.config desk)
      <> [ "6. 标题含义不明、或事件重要但细节不足时，用 read_article 细读正文，最多 " <> tshow env.config.deskReadBudget <> " 次，可以一次同时读几篇。读够了就交稿。"
         , "7. 措辞按写作规范第四节与第七节：消息来源只交代一次，间接引语用“表示”“指出”等，不用“说”，不写“报道说”“消息说”，不用口语。交稿时程序会检查这些措辞，不合格的句子会被退回。"
         , "8. 最后调用一次 submit_stories，交 6 到 15 篇稿件，按重要性从高到低排列。"
         ]
      <> [ "9. 不要与前几期雷同：标题列表之后附有本报前几期已经登过的稿件。同一事件没有实质性新进展的，不写；有新进展的写成续报：标题与导语突出新进展，旧的事实只在背景里一句带过，follow_up 用一句话写明新进展，importance 按新进展本身打分。持续中的灾害与事故，伤亡数字的变化、救援与安置、问责与赔偿都算实质性新进展，要接着报。宁可多写前几期没有报道过的事件。"
         | not (null env.history.past)
         ]
      <> deskRules
      <> policyLines env.config
      <> ["", env.style]
 where
  deskRules = case desk.rules of
    Just rules | not (null rules) -> ["", desk.name <> "的特别规则："] <> rules
    _ -> []

deskPrompt :: Env -> Desk -> [Item] -> Text
deskPrompt env desk items =
  T.unlines $
    [ "今天是 " <> editionDate env.collection.editionDay <> "（东八区）。"
    , desk.name <> "共有 " <> tshow (length items) <> " 条标题，格式为：[条目编号] 媒体 | 时间 | 标题 | 摘要（如有）"
    , ""
    ]
      <> map headlineLine own
      <> borrowedSection
      <> pastSection env
 where
  (own, borrowed) = partition (\item -> desk.ring == Outer || homeItem desk item) items
  borrowedSection
    | null borrowed = []
    | otherwise =
        [ ""
        , "## 其他地区媒体提到" <> desk.name <> "的标题（" <> tshow (length borrowed) <> " 条）"
        , "这些标题来自其他地区的媒体，按关键词挑出，有的只是顺带提到。只写事件主体在本分区的；本分区媒体也报道了的同一事件写成综合消息，把这里的条目一并列进 sources。以别国为主体的事件（例如别国对" <> desk.name <> "的表态）由那个地区的分区负责，不写。"
        ]
          <> map headlineLine borrowed

-- | 前几期已经登过的稿件，附在提示词末尾。
pastSection :: Env -> [Text]
pastSection env = case pastHeadlines env.history of
  [] -> []
  lines' -> ["", "## 本报前几期已经登过的稿件（格式：日期｜版面｜角色｜主题｜导语）"] <> lines'

--------------------------------------------------------------------------------
-- 主编
--------------------------------------------------------------------------------

-- | 主编按版面编排全部分区稿件。
runEditor :: Env -> [DeskReport] -> IO EditorReport
runEditor env reports = do
  let filed = concatMap (.stories) reports
      filedMap = Map.fromList [(f.storyId, f) | f <- filed]
      important = length [() | f <- filed, f.story.importance >= 3, not (stale env.history f)]
      check layout =
        [ "只编排了 " <> tshow placed <> " 篇，重要性 3 以上的稿件有 " <> tshow important <> " 篇"
        | let placed = sum [length p.stories | p <- layout.pages]
        , placed < min 40 ((important * 3 + 4) `div` 5)
        ]
          <> chineseProblems [fromMaybe "" p.headline <> fromMaybe "" p.lead | page <- layout.pages, p <- page.stories]
      attempt model = do
        slot <- newIORef Nothing
        budget <- newIORef env.config.editorReadBudget
        let tools =
              [ compiled (viewStoryTool filedMap)
              , compiled (searchTool env)
              , compiled (readTool env budget)
              , compiled (publishTool env.config (stale env.history) (Map.keysSet env.itemsById) filedMap slot)
              ]
        runAgent env (agentLimits env) "主编" model (editorSystemPrompt env) tools (editorPrompt env reports) publishNudge slot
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
    [ "你是射命丸文，幻想乡新闻社《東亞視界》的主编。今天要编当日的报纸，读者是关心东北亚、东南亚与中亚局势的中文读者。"
    , "各分区编辑已经按地区交来稿件，稿件编号形如 JP-3。你的工作是按版面编排，而不是按地区编排。"
    , ""
    , "本报的版面、分工与选稿标准（括号里是每版编排的篇数，含简讯）："
    ]
      <> concatMap (boardLines True) env.config.boards
      <> [ ""
         , "编排规则："
         , "1. " <> front <> "版：第一篇是全报头条（role 为“头条”），其余按选稿标准挑选。全报只有一篇头条。各分区的重要性是各自打的分，不能跨分区直接比较；头条比较各事件的实际影响，先看对人的影响（伤亡、受灾、生计受影响的人数），再看对地区格局的改变：造成重大伤亡的灾害与事故、牵动大国关系或多国经济的实质性变化，优先于例行的会见、握手、致电与表态，也优先于一国内部的人事与程序。"
         , "2. 其余各版按分工与选稿标准编排，不按地区；同一版里来自不同地区的稿件按重要性排列，第一篇是本版头条，role 也写“头条”。伤亡重大的灾害与事故排在本版前列，不排在例行表态之后。次要的稿件用 role“简讯”。不符合某版选稿标准的稿件不要硬塞进去。"
         , "3. " <> outerNote <> "上了" <> front <> "版的稿件不再在其他版重复。"
         , "4. 不同分区写的同一事件要合并：refs 列出全部稿件编号，把最完整的一篇放在最前面。最好写出合并后的主题、导语、主体，综合各方的说法；不写时，排版用第一篇的正文并合并全部来源。"
         , "5. 重要性在 4 以上的稿件必须全部用上（可以合并）；重要性 3 以上的至少用七成；其余视版面安排为简讯或舍弃。"
         , "6. 标题、电头、导语、主体不合规范时可以改写，给出改写后的字段；不改的字段省略。要看稿件全文用 view_story。合并改写的稿件同样遵守措辞要求。"
         , "7. 需要补充其他媒体（包括没有进入分区的外国媒体）的报道时，用 search_items 查找，放进 extra_sources；必要时用 read_article 核实，最多 " <> tshow env.config.editorReadBudget <> " 次。"
         , "8. 不要与前几期雷同：提示词末尾附有本报前几期已经登过的稿件。标有〔疑似旧闻〕的稿件，看全文确认有实质性新进展才用（灾害与事故的伤亡、救援与问责进展属于实质性新进展），否则舍弃；标有〔续报〕的稿件可以用，标题与导语要突出新进展。全报头条和各版头条优先用前几期没有报道过的事件；前一期的头条事件，除非有重大新进展，不再作头条。"
         , "9. 评论、编者按与深度报道由编辑部另行负责，你只管编排。最后调用一次 publish_edition 交版。"
         , ""
         ]
      <> policyLines env.config
      <> [env.style]
 where
  front = frontBoard env.config
  outerBoards = [b.name | b <- env.config.boards, b.outer]
  outerNote
    | null outerBoards = ""
    | otherwise = T.intercalate "、" outerBoards <> "版放外部视角的稿件。"

editorPrompt :: Env -> [DeskReport] -> Text
editorPrompt env reports =
  T.unlines $
    [ "今天是 " <> editionDate env.collection.editionDay <> "（东八区）。"
    , "各分区共交来 " <> tshow (length filed) <> " 篇稿件，其中重要性 4 以上 " <> tshow (count 4) <> " 篇，3 以上 " <> tshow (count 3) <> " 篇。"
    , "按建议版面统计：" <> T.intercalate "，" [name <> " " <> tshow n <> " 篇" | (name, n) <- Map.toList byBoard] <> "。"
    , "稿件格式为：[稿件编号] 重要性｜建议版面｜体裁｜地区｜主题｜导语｜来源，末尾可能有〔续报〕或〔疑似旧闻〕的标记"
    ]
      <> concatMap section grouped
      <> pastSection env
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
          <> freshness env.history s

--------------------------------------------------------------------------------
-- 工具
--------------------------------------------------------------------------------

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
    , ("importance", S.Required (intField "重要性，1 到 5" 1 5))
    , ("sources", S.Required (arrayOf sourceRefSchema 1 "报道这一事件的条目"))
    , ("follow_up", S.Optional (stringField "续报才写：相对本报前几期报道的新进展，一句话"))
    ]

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
submitStoriesTool :: [Text] -> Set.Set Text -> Map.Map Text Text -> IORef (Maybe [Story]) -> LT.AgentTool StoriesParams
submitStoriesTool allowed known names slot =
  L.agentTool
    "submit_stories"
    "提交本分区写好的稿件。只调用一次；没有通过检查时会返回问题清单，改正后重新提交。"
    (L.jsonParams (objectOf [("stories", S.Required (arrayOf (storySchema allowed) 1 "稿件，按重要性从高到低"))]))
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

-- | 主编交版。
publishTool :: Config -> (Filed -> Bool) -> Set.Set Text -> Map.Map Text Filed -> IORef (Maybe Layout) -> LT.AgentTool Layout
publishTool config isStale items filedMap slot =
  L.agentTool
    "publish_edition"
    "提交整期编排。只调用一次；没有通过检查时会返回问题清单，改正后重新提交。"
    (L.jsonParams layoutSchema)
    \_ submitted _ _ -> do
      let (layout, fixes) = normalizeLayout config isStale filedMap submitted{commentaryTitle = Nothing, commentary = Nothing}
      case layoutProblems config items filedMap layout of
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
      [
        ( "pages"
        , S.Required
            ( arrayOf
                ( objectOf
                    [ ("board", S.Required (choice (map (.name) config.boards) "版面"))
                    , ("stories", S.Required (arrayOf placementSchema 1 "本版的稿件，按版面上的先后排列"))
                    ]
                )
                2
                "各版面，按版次排列"
            )
        )
      ]

-- | 整期编排里必须由主编改正的问题。机械性的问题由 'normalizeLayout' 自动处理。
layoutProblems :: Config -> Set.Set Text -> Map.Map Text Filed -> Layout -> [Text]
layoutProblems config items filedMap layout =
  [ "稿件编号不存在：" <> r | r <- concatMap (.refs) placements, not (Map.member r filedMap) ]
    <> [ "补充来源的条目编号不存在：" <> ref.itemId | p <- placements, ref <- fromMaybe [] p.extraSources, not (Set.member ref.itemId items) ]
    <> [ "缺少" <> frontName <> "版" | null front ]
    <> [ frontName <> "版的第一篇应是全报头条（role 为“头条”）" | page <- take 1 front, not (startsWithLead page) ]
    <> [ "版面 " <> b <> " 出现了不止一次" | (b, n) <- Map.toList (Map.fromListWith (+) [(page.board, 1 :: Int) | page <- layout.pages]), n > 1 ]
    <> concat [map (("改写的稿件（" <> T.intercalate "、" p.refs <> "）：") <>) (wordingProblems (T.intercalate "。" (maybe [] pure p.lead <> fromMaybe [] p.body))) | p <- placements]
 where
  placements = concatMap (.stories) layout.pages
  frontName = frontBoard config
  front = [page | page <- layout.pages, page.board == frontName]
  startsWithLead page = case page.stories of
    first : _ -> first.role == "头条"
    [] -> False

{- | 自动处理编排里的机械性问题，返回调整后的编排与调整说明：

* 同一篇稿件安排了几次，只保留第一次；
* 各版只有第一篇可以是“头条”（本版头条），其余的“头条”改为“消息”；
* 重要性 4 以上却没有安排的稿件，补进它建议的版面；
* 重要性 3 以上的稿件用了不到七成时，按重要性补成简讯。

疑似旧闻不在自动补稿之列，也不计入七成的基数。

合并稿件没有写出合并后的正文时，排版直接用第一篇引用稿件的正文，并合并全部来源。
-}
normalizeLayout :: Config -> (Filed -> Bool) -> Map.Map Text Filed -> Layout -> (Layout, [Text])
normalizeLayout config isStale filedMap layout =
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
  unplaced = sortOn (\f -> Down f.story.importance) [f | f <- Map.elems filedMap, not (Set.member f.storyId placed), not (isStale f)]
  important = [f | f <- Map.elems filedMap, f.story.importance >= 3, not (isStale f)]
  required = (length important * 7 + 9) `div` 10
  usedImportant = length [() | f <- important, Set.member f.storyId placed]
  mustAdd = [f | f <- unplaced, f.story.importance >= 4]
  topUp = take (max 0 (required - usedImportant - length mustAdd)) [f | f <- unplaced, f.story.importance == 3]
  additions = [(f, "消息") | f <- mustAdd] <> [(f, "简讯") | f <- topUp]
  describe (f, role) = "把 " <> f.storyId <> "（" <> f.story.headline <> "）作为" <> role <> "补进" <> targetBoard f
  names = map (.name) config.boards
  -- 建议版面不存在或是要闻版时，补进第一个主体版面。
  spare = case [b.name | b <- drop 1 config.boards, not b.outer] of
    first : _ -> first
    [] -> frontBoard config
  targetBoard f = if f.story.board `elem` drop 1 names then f.story.board else spare
  appended = foldl addTo (ensureBoards deduped) additions
  ensureBoards pages = pages <> [Page{board = name, stories = []} | name <- names, name `notElem` map (.board) pages, any ((== name) . targetBoard . fst) additions]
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
-- 辅助
--------------------------------------------------------------------------------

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
