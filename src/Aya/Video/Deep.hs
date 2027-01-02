{- | 深度报告（需求 J3、A4～A8）：约二十分钟，把当期的深度报道做成一部解释性的专题片。

1. 材料表（A4）：深度报道本身（F1）、它引用与细读过的网页（研究目录里的全文，M01…）、
   相关稿件（A05…）。没有全文的引用列为“未读”，智能体可以细读后补进材料表。
2. 总编导（A5）定提纲：片名、冷开场、4～6 个部分（标题、问题、类型、要点、材料、秒数、画面、
   到维基共享资源找照片的检索词）。观众多是中国大陆的观众，对别国的政体、政党、选举制度与近现代史
   未必了解，提纲至少要有一个“背景”部分，合计不少于各部分时长的四分之一。
   总编导定提纲的同时，程序从材料的原文网页找图；提纲定了以后再按检索词从维基共享资源找照片，
   做成图库按部分分好（E2）。
3. 章节撰稿（A6）并行写各部分的镜头：逐句配音带出处，画面用图片、数字卡、图表、大事记、
   引语与各方说法。程序逐句查播音稿与句中数字，并按真真的质量提示退回（日期数字卡、太短的大事记、
   长时间不动的文字卡等）；每部分至少两个照片或图表画面，“背景”部分要有大事记（E1）。
   数字对不上原文的句子记为存疑，交给核查。
4. 统稿（A7）写冷开场（字幕条写钩子句）、各部分的章节导语与结尾（每句带要点，上画面），
   删去重复，改顺衔接，不加新数字。
5. 核查（A8）逐句对照原文段落（程序从材料里检索出最相关的几段）：保留、删去或改写。
-}
module Aya.Video.Deep (makeDeep) where

import Aya.Article (Reader, readArticle, storeText, storedText)
import Aya.Collect (Collection (..))
import Aya.Config (Config (..), DeepConfig (..), VideoConfig (..))
import Aya.Edition
import Aya.Runtime
import Aya.Log (say, warn)
import Aya.Search (hostOf, readWikipedia, wikipediaPage)
import Aya.Steps.Common (articleIndex, articleText)
import Aya.Steps.Research (Research (..), excluded, newResearch, searchTools)
import Aya.Types (Item (..))
import Aya.Video.Footage (Want (..), gatherClips)
import Aya.Video.Shots
import Aya.Video.Spoken (markProblems, passageProblems, patternProblems, questionProblems)
import Control.Concurrent.Async (concurrently, forConcurrently, mapConcurrently, wait, withAsync)
import Control.Monad (forM, forM_, mfilter)
import Data.Aeson
import Data.Char (isDigit, isSpace)
import Data.IORef
import Data.List (nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Luwu qualified as L
import Luwu.Agent.Tool qualified as LT
import Luwu.Schema.Builders qualified as S

--------------------------------------------------------------------------------
-- 材料
--------------------------------------------------------------------------------

data Material = Material
  { materialId :: Text
  , media :: Text
  , title :: Text
  , url :: Maybe Text
  , note :: Text
  }

instance ToJSON Material where
  toJSON m = object ["id" .= m.materialId, "media" .= m.media, "title" .= m.title, "url" .= m.url, "note" .= m.note]

-- | 材料表：材料（按编号先后）、地址到编号、还没有全文的引用。全文在工作台的 @sources@ 里。
data Desk = Desk
  { studio :: Studio
  , materials :: IORef [Material]
  , byUrl :: IORef (Map.Map Text Text)
  , unread :: [Citation]
  , reader :: Reader
  , next :: IORef Int
  }

-- | 登记一份材料，返回编号；地址已登记过的返回原来的编号。
register :: Desk -> Text -> Text -> Maybe Text -> Text -> Text -> IO Text
register desk media title address note text = do
  known <- maybe (pure Nothing) (\u -> Map.lookup u <$> readIORef desk.byUrl) address
  case known of
    Just key -> pure key
    Nothing -> do
      n <- atomicModifyIORef' desk.next \k -> (k + 1, k + 1)
      let key = "M" <> (if n < 10 then "0" else "") <> tshow n
      modifyIORef' desk.materials (<> [Material{materialId = key, media, title, url = address, note}])
      forM_ address \u -> modifyIORef' desk.byUrl (Map.insert u key)
      addSources desk.studio (Map.singleton key text)
      pure key

-- | 按名称登记（本报的稿件与深度报道用自己的编号）。
registerAs :: Desk -> Text -> Text -> Text -> Text -> IO ()
registerAs desk key media title text = do
  modifyIORef' desk.materials (<> [Material{materialId = key, media, title, url = Nothing, note = ""}])
  addSources desk.studio (Map.singleton key text)

{- | 建材料表：深度报道全文（F1）、相关稿件、深度报道的引用与细读过的网页（研究目录里有全文的）。
@trail@ 是深度报道细读过的地址。
-}
newDesk :: Env -> Studio -> Reader -> Edition -> Feature -> [Text] -> IO Desk
newDesk env studio reader edition feature trail = do
  materials <- newIORef []
  byUrl <- newIORef Map.empty
  next <- newIORef 0
  let index = articleIndex edition
      items = Map.fromList [(i.itemId, i) | i <- env.collection.items <> env.collection.outerRest]
      stored address = maybe (pure Nothing) (`storedText` address) env.researchDir
  texts <- forM feature.sources \c -> do
    text <- stored c.url
    let fromItem = do
          key <- c.itemId
          item <- Map.lookup key items
          if T.length item.summary >= 120 then Just ("标题：" <> item.title <> "\n\n" <> item.summary) else Nothing
    pure (c, maybe fromItem Just text)
  let desk0 = Desk{studio, materials, byUrl, unread = [c | (c, Nothing) <- texts], reader, next}
  registerAs desk0 "F1" "本报深度报道" feature.headline (featureText feature)
  forM_ feature.related \key -> forM_ (Map.lookup key index) \(board, a) ->
    registerAs desk0 key "本报稿件" a.headline (articleText board a)
  forM_ [(c, t) | (c, Just t) <- texts] \(c, t) ->
    register desk0 c.media c.title (Just c.url) c.note t
  forM_ (nub trail) \address -> do
    already <- Map.member address <$> readIORef byUrl
    text <- if already then pure Nothing else stored address
    forM_ text \t -> register desk0 (if isJust (wikipediaPage address) then "维基百科" else hostOf address) (titleOf t) (Just address) "深度报道细读过" t
  pure desk0
 where
  titleOf t = maybe "" (T.take 60 . T.strip) (T.stripPrefix "标题：" (fromMaybe "" (listToMaybe (T.lines t))))

featureText :: Feature -> Text
featureText f =
  T.unlines $
    ["标题：" <> f.headline, "提要：" <> f.summary, ""]
      <> concat [["## " <> c.heading] <> c.paragraphs <> [""] | c <- f.chapters]
      <> ["大事记："]
      <> [m.date <> "：" <> m.event | m <- f.timeline]

materialTable :: Desk -> IO [Text]
materialTable desk = do
  ms <- readIORef desk.materials
  texts <- readIORef desk.studio.sources
  pure $
    [ "[" <> m.materialId <> "] " <> m.media <> "｜" <> clip 50 m.title <> "｜" <> tshow (maybe 0 T.length (Map.lookup m.materialId texts)) <> " 字" <> (if T.null m.note then "" else "｜" <> clip 60 m.note)
    | m <- ms
    ]
      <> concat
        [ "" : "尚未读到全文的引用（要用时先 read_page，读到后才有材料编号）：" : ["· " <> c.media <> "｜" <> clip 50 c.title <> "｜" <> c.url | c <- desk.unread]
        | not (null desk.unread)
        ]

--------------------------------------------------------------------------------
-- 入口
--------------------------------------------------------------------------------

-- | 做深度报告的分镜。本期没有深度报道时不做。@trail@ 是深度报道细读过的地址。
makeDeep :: Env -> Studio -> Reader -> Edition -> [Text] -> IO Made
makeDeep env studio reader edition trail = case edition.features of
  [] -> pure Made{board = Nothing, reports = [], notes = ["深度报告：本期没有深度报道，不做。"], extras = []}
  feature : _ -> do
    desk <- newDesk env studio reader edition feature trail
    initial <- readIORef desk.materials
    -- 总编导定提纲的同时，从材料的原文网页找图；提纲里新读的材料与维基共享资源随后再找。
    (outline, outlineReport, gallery) <- withAsync (harvestMaterials desk initial) \early -> do
      (outline, outlineReport) <- runOutline env desk feature
      now <- readIORef desk.materials
      ((later, commons), footage) <-
        concurrently
          ( concurrently
              (harvestMaterials desk [m | m <- now, m.materialId `notElem` map (.materialId) initial])
              (harvestCommons env desk outline)
          )
          (harvestFootage env desk feature outline now)
      fromMaterials <- (`Map.union` later) <$> wait early
      byUrl <- readIORef desk.byUrl
      let assigned = assignGallery edition feature outline byUrl fromMaterials commons
      -- 撰稿之前先看图：不能播的不给撰稿，能播的写上图里是什么。
      keep <- screened studio (["img-F1" | isJust feature.image] <> map fst (concat (Map.elems assigned.byPart) <> assigned.spare))
      pure (outline, outlineReport, Gallery{byPart = Map.map (mapMaybe keep) assigned.byPart, spare = mapMaybe keep assigned.spare, commons = assigned.commons, clips = footage})
    say studio.logger ("深度报告图库：实拍 " <> tshow (sum (map length (Map.elems gallery.clips))) <> " 段，照片 " <> tshow (sum (map length (Map.elems gallery.byPart)) + length gallery.spare) <> " 张（" <> T.intercalate "，" ["第 " <> tshow k <> " 部分 " <> tshow (length xs) | (k, xs) <- Map.toList gallery.byPart] <> "，备用 " <> tshow (length gallery.spare) <> "）" <> (if gallery.commons > 0 then "，其中维基共享资源 " <> tshow gallery.commons <> " 张" else ""))
    parts <- forConcurrently (zip [1 ..] outline.parts) \(k, plan) -> runPart env desk feature outline gallery k plan
    let written = [(k, plan, scenes) | ((scenes, _, _), (k, plan)) <- zip parts (zip [1 :: Int ..] outline.parts)]
        doubts = concat [d | (_, d, _) <- parts]
    (edit, editReport) <- runEdit env desk feature outline gallery written
    let edited = applyEdit (stepChars cfg) outline.filmTitle edit written
    (verdicts, checkReports) <-
      if cfg.factCheck then runFactCheck env desk edited doubts else pure ([], [])
    let checked = applyVerdicts verdicts edited
    materials <- readIORef desk.materials
    let changed = length [v | v <- verdicts, v.verdict /= "keep"]
        credits =
          -- 片尾说明的行数有限（真真另加配音、音乐、图片、实拍、卫星影像的署名），这里合成三行以内。
          [ "参考资料 " <> tshow (length materials) <> " 份（各方公开报道与本报深度报道）" <> (if cfg.factCheck then "；核查 " <> tshow (length verdicts) <> " 句，删改 " <> tshow changed <> " 句" else "")
          , modelCredit ([outlineReport] <> [r | (_, _, r) <- parts] <> [editReport])
              <> (if gallery.commons > 0 then "；部分照片来自维基共享资源，按各自的许可使用" else "")
          ]
        board = withCredits credits (assemble env (T.pack (show studio.day)) outline checked materials)
    let reports = [outlineReport] <> [r | (_, _, r) <- parts] <> [editReport] <> checkReports
    pure
      Made
        { board = Just board
        , reports
        , notes =
            [ "深度报告：" <> tshow (length outline.parts) <> " 个部分，材料 " <> tshow (length materials) <> " 份；核查 " <> tshow (length verdicts) <> " 句，删改 " <> tshow changed <> " 句。"
            ]
        , extras =
            [ ("outline.json", toJSON outline)
            , ("materials.json", toJSON materials)
            , ("gallery.json", object ["parts" .= Map.mapKeys tshow gallery.byPart, "spare" .= gallery.spare, "clips" .= Map.mapKeys tshow (Map.map (map clipLine) gallery.clips)])
            , ("doubts.json", toJSON [object ["scene" .= d.sceneId, "text" .= d.text, "reason" .= d.reason] | d <- doubts])
            , ("fact-check.json", toJSON verdicts)
            ]
        }
 where
  cfg = env.config.video.deep

-- | 跑一个智能体：在主模型与备用模型之间按 'withFallback' 切换。
agent :: Env -> Text -> Text -> Text -> Text -> (IORef (Maybe a) -> IO [LT.SomeTool]) -> IO (Run a, [Text])
agent env label system prompt nudge makeTools = withFallback env label attempt (const [])
 where
  cfg = env.config.video.deep
  attempt model = do
    slot <- newIORef Nothing
    tools <- makeTools slot
    runAgent env Limits{turns = cfg.maxTurns, minutes = cfg.timeoutMinutes} label model system tools prompt nudge slot

--------------------------------------------------------------------------------
-- 提纲
--------------------------------------------------------------------------------

data PartPlan = PartPlan
  { title :: Text
  , question :: Text
  , kind :: Text
  , brief :: Text
  , sources :: [Text]
  , seconds :: Double
  , visuals :: [Text]
  , imageQueries :: [Text]
  -- ^ 到维基共享资源找照片的检索词。
  , advances :: Text
  -- ^ 这一部分在主线上推进了什么。
  , points :: [Text]
  -- ^ 这一部分只讲的两三个要点。
  , handOff :: Text
  -- ^ 下一部分（最后一部分：结尾）从哪件事接着讲。只给撰稿看，不念出来。
  }

instance FromJSON PartPlan where
  parseJSON = withObject "PartPlan" \o ->
    PartPlan
      <$> o .: "title"
      <*> o .: "question"
      <*> o .: "kind"
      <*> o .: "brief"
      <*> o .: "materials"
      <*> o .: "seconds"
      <*> o .:? "visuals" .!= []
      <*> o .:? "image_queries" .!= []
      <*> o .:? "advances" .!= ""
      <*> o .:? "points" .!= []
      <*> o .:? "hand_off" .!= ""

instance ToJSON PartPlan where
  toJSON p = object ["title" .= p.title, "question" .= p.question, "kind" .= p.kind, "advances" .= p.advances, "points" .= p.points, "hand_off" .= p.handOff, "brief" .= p.brief, "materials" .= p.sources, "seconds" .= p.seconds, "visuals" .= p.visuals, "image_queries" .= p.imageQueries]

{- | 全片的主线：只回答一个问题，看完记住一句结论，一条具体的线索从冷开场贯穿到结尾。
-}
data Spine = Spine
  { question :: Text
  , answer :: Text
  , thread :: Text
  }

instance FromJSON Spine where
  parseJSON = withObject "Spine" \o -> Spine <$> o .: "question" <*> o .: "answer" <*> o .: "thread"

instance ToJSON Spine where
  toJSON s = object ["question" .= s.question, "answer" .= s.answer, "thread" .= s.thread]

data Outline = Outline
  { filmTitle :: Text
  , spine :: Spine
  , coldOpen :: Text
  , parts :: [PartPlan]
  , ending :: Text
  }

instance FromJSON Outline where
  parseJSON = withObject "Outline" \o ->
    Outline <$> o .: "title" <*> o .:? "spine" .!= Spine "" "" "" <*> o .: "cold_open" <*> o .: "parts" <*> o .: "ending"

instance ToJSON Outline where
  toJSON o = object ["title" .= o.filmTitle, "spine" .= o.spine, "cold_open" .= o.coldOpen, "parts" .= o.parts, "ending" .= o.ending]

partKinds :: [Text]
partKinds = ["由头", "背景", "各方", "影响", "前景", "其他"]

visualKinds :: [Text]
visualKinds = ["footage", "tv", "story", "montage", "collage", "satellite", "map", "person", "diagram", "compare", "source-card", "keyword", "figures", "chart", "timeline", "quote", "voices", "anchor"]

-- | 算作“照片或图表画面”的模板（每部分至少两三个）。
pictureKinds :: [Text]
pictureKinds = ["story", "chart", "footage", "tv", "montage", "collage", "satellite", "map"]

-- | 配音里每分钟最多几个数字（连续的阿拉伯数字算一个，日期、年份也算）；“背景”部分讲历史，宽一些。
numbersPerMinute, backgroundNumbersPerMinute :: Double
numbersPerMinute = 4.5
backgroundNumbersPerMinute = 6

-- | 写进提示词的数：整数不带小数点。
number :: Double -> Text
number x = if x == fromIntegral (round x :: Int) then tshow (round x :: Int) else tshow x

-- | 句中的数字，每段连续的阿拉伯数字（含小数点）算一个，重复的也算。
digitRuns :: Text -> [Text]
digitRuns t = filter (T.any isDigit) (T.split (\c -> not (isDigit c || c == '.')) t)

{- | 排稿时按多少秒算。排稿用的是真真按字数估的时长，真配音出来只有它的九成半上下
（2026 年底四期深度报告与简报都在 0.94 到 0.95 之间），所以计划要多排一点，成片才落在目标附近。
-}
plannedSeconds :: DeepConfig -> Double
plannedSeconds cfg = cfg.targetMinutes * 60 / 0.945

-- | 一步的配音最多几个字：按每秒约 3.7 字留点余量，估计的秒数超过 12 秒文字卡就算静止。
stepChars :: DeepConfig -> Int
stepChars cfg = floor (cfg.maxSceneSeconds * 3.7)

-- | 片头、冷开场、章节卡、资料卡与片尾大约占的秒数。
fixedSeconds :: Int -> Double
fixedSeconds parts = 8 + 25 + 6 * fromIntegral parts + 30 + 8 + 8

runOutline :: Env -> Desk -> Feature -> IO (Outline, StepReport)
runOutline env desk feature = do
  table <- materialTable desk
  research <- newResearch cfg.outlineSearchBudget cfg.outlineReadBudget
  (run, problems) <-
    agent env "深度·总编导" (outlineSystem env) (outlinePrompt feature table) "你还没有调用 submit_outline。请现在定好提纲，调用 submit_outline 交稿。" \slot ->
      pure ([viewMaterialTool desk, readPageTool env desk research] <> searchTools env research <> [compiled (outlineTool env desk slot)])
  outline <- maybe (fallbackOutline env desk feature) pure run.value
  let summary = case run.value of
        Just o -> "深度报告总编导：《" <> o.filmTitle <> "》，" <> tshow (length o.parts) <> " 个部分，" <> run.modelName <> "。"
        Nothing -> "深度报告总编导：未能交稿，按深度报道的各节排提纲。"
  pure (outline, stepReport "video.deep.outline" summary run problems (toJSON outline))
 where
  cfg = env.config.video.deep

outlineSystem :: Env -> Text
outlineSystem env =
  T.unlines $
    [ "你是幻想乡新闻社《東亞視界》视频部的总编导。今天要把本期深度报道做成一部约 " <> tshow (round cfg.targetMinutes :: Int) <> " 分钟的解释性专题片《" <> cfg.program <> "》。你定提纲，各部分由章节撰稿另写，统稿与核查在后面。"
    , ""
    , "全片结构：片头 → 冷开场（约 25 秒，用一个最抓人的事实或场景开场）→ 4 到 6 个部分（每部分前有章节卡，写部分标题与一个问题）→ 结尾（约 30 秒）→ 资料卡 → 片尾。"
    , ""
    , "我们学的是几位做国际观察与历史讲述的视频作者。他们的片子好看，靠的是这几样，提纲要替撰稿安排好："
    , "· 开头直接进入一件具体的事：哪一天、在哪里、谁做了什么（例如“1946年3月6日，在越南的第三大城市海防，一群越南人正在街上庆祝中国军队打赢了法国人”）。事情本身有意思就够了，不设悬念，不抛问题。"
    , "· 讲一个观众陌生的国家或地区，先花半分钟给一个能想象的样子：在哪里、多大、多少人、靠什么过日子，用观众熟悉的东西作比（比较的数字要在材料里），再进入历史与今天。"
    , "· 历史像讲故事：从一个转折点讲起，有人物、有选择、有后果，一步步讲到今天为什么会这样；年份交给画面。"
    , "· 各部分顺着一件事的前因后果往下讲，前一部分停在哪里，后一部分就从哪里接着讲，不靠设问来衔接。"
    , ""
    , "先定主线，再排各部分。观众反映以前的片子信息太多、没有主线、各部分各讲各的，串不起来，看着累也无聊。这一次："
    , "· spine.question：全片只回答一个问题（不超过 30 字），观众能用一句话复述。例如“日本为什么把核潜艇写进了文件”，而不是“日本安保政策的方方面面”。这是给撰稿定方向用的，配音里不用念出来。"
    , "· spine.answer：看完全片，观众应当记住的一句话结论（不超过 60 字）。"
    , "· spine.thread：贯穿全片的一条具体线索（不超过 40 字）：一句原话、文件里的一行字、一个人、一个地方或一个数字。冷开场把它摆出来，各部分在关键处回扣它，结尾落回它。"
    , "· 每个部分都是回答这个问题的一步：advances 写这一部分推进了什么（不超过 40 字）；hand_off 用一句陈述写下一部分从哪件事接着讲（不超过 30 字），最后一部分写结尾落在哪里。各部分连起来读，应当是一个从头讲到尾的故事，而不是几篇并列的短文。片名、部分标题与 question 会上画面，不许用“某某了，某某却……”“……，为什么某某还（却）……”“要……，先把……弄清楚”这几种句式，question 写成平常的短句或短问句，例如“地图是谁画的”。"
    , "· 少而透：每部分只讲 2 到 3 个要点（points，每条不超过 30 字）。一个要点讲清楚来龙去脉、配一个具体的例子、场景或人物，比罗列五个事实好。和主线无关的事实，即使材料里有、即使有新闻价值，也不讲。"
    , "· 数字与人名要节制：每部分要观众记住的数字不超过 3 个，新出场的人物不超过 3 个；年代多的背景交给大事记画面，配音只讲转折点。"
    , ""
    , "观众：多是中国大陆的观众，关心东北亚、东南亚与中亚，但对别国的政体、政党、选举制度、近现代史与社会结构未必了解。比如讲马来西亚的政局，观众可能不知道马来西亚有哪些主要政党、各自代表谁、选举怎样进行、执政联盟怎样分合。所以："
    , "· 至少要有一个 kind 为“背景”的部分，专门讲历史沿革与制度背景（政体与选举制度、主要政党或势力的来历与主张、关键人物的履历、问题是怎样一步步形成的、过去几十年的转折），“背景”部分合计不少于各部分总时长的四分之一；"
    , "· 背景要服务于主线：只讲理解全片问题必需的那几步，讲到今天这件事为什么会发生、各方为什么这样做为止，不写成百科全书；"
    , "· 其他部分第一次提到的政党、机构、制度、人物，也要交代一两句。"
    , ""
    , "各部分的类型（kind）：由头（新闻本身与它为什么重要）、背景（历史沿革与制度背景）、各方（各方立场与利益）、影响（对本地区、对中国、对普通人的影响）、前景、其他。顺序按回答主线问题的逻辑排，不必套用固定顺序；类型相近的合并成一部分。"
    , ""
    , "提纲的要求："
    , "1. title 是片名，不超过 24 字；每部分的 title 不超过 14 字，question 是这一部分回答的问题，不超过 30 字。"
    , "2. 每部分的 brief 不超过 200 字：写这几个要点怎么讲、用哪个例子、用哪些材料，避免各部分重复；不要写成事实清单。"
    , "3. 每部分至少指定两份材料（materials 写材料编号）。材料不够时先用 search_news、search_wikipedia 检索、用 read_page 细读，读到的网页会登记为新材料；尤其是背景部分，可以多读维基百科的相关条目（政党、选举、历史事件、人物）。"
    , "4. 画面（visuals）：电视靠画面说话，画面以照片与实拍为主（story、footage、montage、collage、satellite），文字卡只是退路，每个部分至少要有两个照片或图表画面。至少一个部分有大事记（collage 剪报拼贴或 timeline），“背景”部分一定要有；至少一个部分有图表或数字卡（chart、figures，要有可靠的数据）；有分量的原话用 quote，各方说法用 voices。地图 map 与关系图 diagram 是点缀，不能挤掉照片：全片写了 map 的部分不超过 3 个，写了 diagram 的不超过 2 个，只给非看图不能明白的地方；同一片地区的地图不要在几个部分里重复。"
    , "   image_queries：每部分写 2 到 3 个到维基共享资源（Wikimedia Commons）找照片的检索词，用英文或当地文字，写具体的地方、设施、人物或场景（例如“Toktogul Dam”“Bishkek thermal power plant”“Shavkat Mirziyoyev”），不要写抽象的概念；除了主体，也写一两个地点与场景（街道、河流、港口、市场、旧照片，例如“Mae Sai border bridge”“Shan State village”），给背景与过渡句配画面；讲历史的部分可以检索历史照片（例如“Burma 1947 Panglong Conference”）。程序按它找照片分给这一部分。不要找地图。不要检索中国的机构、会议与官员（例如“中国外交部记者会”）：维基共享资源上同名的照片多是台湾当局的，中方的画面用本报配图与材料网页里的图。"
    , "5. 各部分秒数合计约 " <> tshow (round (plannedSeconds cfg - fixedSeconds 5) :: Int) <> " 秒（全片 " <> tshow (round (plannedSeconds cfg) :: Int) <> " 秒，减去片头、冷开场、章节卡、结尾等约 " <> tshow (round (fixedSeconds 5) :: Int) <> " 秒），每部分 120 到 300 秒。时间多花在把要点讲透上，不要拿更多事实去填；配图少、只能靠大事记与图表撑画面的部分（常常是“背景”）不要超过 240 秒，宁可拆成两部分。"
    , "6. cold_open 写冷开场讲哪一件具体的事、怎样带出线索（thread）；ending 写结尾怎样回答全片的问题（spine.answer）、落回线索（不加新事实）。"
    , "最后调用一次 submit_outline 交稿；没有通过检查时按问题清单改正后重交。"
    ]
      <> policyLines env.config
 where
  cfg = env.config.video.deep

outlinePrompt :: Feature -> [Text] -> Text
outlinePrompt feature table =
  T.unlines $
    ["本期深度报道（材料 F1）：", "", featureText feature, "", "材料表（[编号] 来源｜标题｜字数｜说明）：", ""] <> table

outlineTool :: Env -> Desk -> IORef (Maybe Outline) -> LT.AgentTool Outline
outlineTool env desk slot =
  L.agentTool
    "submit_outline"
    "提交深度报告的提纲。没有通过检查时会返回问题清单，改正后重新提交。"
    (L.jsonParams schema)
    \_ outline _ _ -> do
      texts <- readIORef desk.studio.sources
      case outlineProblems env texts outline of
        [] -> do
          writeIORef slot (Just outline)
          pure (stopResult "已收到提纲。")
        problems -> pure (problemsResult problems)
 where
  schema =
    objectOf
      [ ("title", S.Required (stringField "片名，不超过 24 字"))
      , ( "spine"
        , S.Required
            ( objectOf
                [ ("question", S.Required (stringField "全片只回答的一个问题，不超过 30 字"))
                , ("answer", S.Required (stringField "看完全片观众应当记住的一句话结论，不超过 60 字"))
                , ("thread", S.Required (stringField "贯穿全片的一条具体线索：一句原话、一行字、一个人、一个地方或一个数字，不超过 40 字"))
                ]
            )
        )
      , ("cold_open", S.Required (stringField "冷开场讲哪一件具体的事、怎样带出线索"))
      , ( "parts"
        , S.Required
            ( arrayOf
                ( objectOf
                    [ ("title", S.Required (stringField "部分标题，不超过 14 字"))
                    , ("question", S.Required (stringField "这一部分回答的问题，不超过 30 字"))
                    , ("kind", S.Required (choice partKinds "类型"))
                    , ("advances", S.Required (stringField "这一部分在主线上推进了什么，不超过 40 字"))
                    , ("points", S.Required (arrayOf (stringField "一个要点，不超过 30 字") 2 "只讲的 2 到 3 个要点"))
                    , ("hand_off", S.Required (stringField "用一句陈述写下一部分从哪件事接着讲（最后一部分写结尾落在哪里），不超过 30 字"))
                    , ("brief", S.Required (stringField "这几个要点怎么讲、用哪个例子、用哪些材料，不超过 200 字"))
                    , ("materials", S.Required (arrayOf (stringField "材料编号") 2 "用到的材料"))
                    , ("seconds", S.Required (S.num S.defaultNumberOptions{S.numberAnnotations = annotated "秒数"}))
                    , ("visuals", S.Optional (arrayOf (choice visualKinds "画面模板") 0 "打算用的画面"))
                    , ("image_queries", S.Optional (arrayOf (stringField "检索词，英文或当地文字，写具体的地方、设施、人物或场景") 0 "到维基共享资源找照片的检索词，2 到 3 个（主体一个，地点、场景或历史照片一两个）"))
                    ]
                )
                4
                "各部分，按先后，4 到 6 个"
            )
        )
      , ("ending", S.Required (stringField "结尾怎样回答全片的问题、落回线索"))
      ]

outlineProblems :: Env -> Map.Map Text Text -> Outline -> [Text]
outlineProblems env texts o =
  [ "片名有 " <> tshow (T.length o.filmTitle) <> " 字，不超过 24 字" | T.length o.filmTitle > 24 ]
    <> [ "要有 4 到 6 个部分" | n < 4 || n > 6 ]
    <> [ "上画面的" <> p | t <- o.filmTitle : concat [[x.title, x.question] | x <- o.parts], p <- patternProblems t ]
    <> [ "spine 的 " <> field <> " 不能空" | (field, v) <- [("question", o.spine.question), ("answer", o.spine.answer), ("thread", o.spine.thread)], T.null (T.strip v) ]
    <> [ "spine.question 有 " <> tshow (T.length o.spine.question) <> " 字，不超过 30 字：全片只回答一个问题" | T.length o.spine.question > 30 ]
    <> [ "spine.answer 有 " <> tshow (T.length o.spine.answer) <> " 字，不超过 60 字" | T.length o.spine.answer > 60 ]
    <> [ "spine.thread 有 " <> tshow (T.length o.spine.thread) <> " 字，不超过 40 字" | T.length o.spine.thread > 40 ]
    <> concat
      [ [ "第 " <> tshow k <> " 部分的标题“" <> p.title <> "”超过 14 字" | T.length p.title > 14 ]
          <> [ "第 " <> tshow k <> " 部分的问题超过 30 字" | T.length p.question > 30 ]
          <> [ "第 " <> tshow k <> " 部分的材料 " <> m <> " 不在材料表里（未读的引用要先 read_page）" | m <- p.sources, not (Map.member m texts) ]
          <> [ "第 " <> tshow k <> " 部分至少要两份材料" | length (nub p.sources) < 2 ]
          <> [ "第 " <> tshow k <> " 部分 " <> tshow (round p.seconds :: Int) <> " 秒，应在 120 到 300 秒之间" | p.seconds < 120 || p.seconds > 300 ]
          <> [ "第 " <> tshow k <> " 部分要有 2 到 3 个要点（points），现在 " <> tshow (length p.points) <> " 个：只讲最要紧的" | length p.points < 2 || length p.points > 3 ]
          <> [ "第 " <> tshow k <> " 部分的要点“" <> clip 20 pt <> "”超过 30 字" | pt <- p.points, T.length pt > 30 ]
          <> [ "第 " <> tshow k <> " 部分要写 advances（在主线上推进了什么）" | T.null (T.strip p.advances) ]
          <> [ "第 " <> tshow k <> " 部分要写 hand_off（下一部分从哪件事接着讲）" | T.null (T.strip p.handOff) ]
          <> [ "第 " <> tshow k <> " 部分的 brief 有 " <> tshow (T.length p.brief) <> " 字，不超过 200 字：写要点怎么讲，不要罗列事实" | T.length p.brief > 240 ]
      | (k, p) <- zip [1 :: Int ..] o.parts
      ]
    <> [ "至少要有一个“背景”部分，专讲历史沿革与制度背景" | null background ]
    <> [ "“背景”部分合计 " <> tshow (round backgroundSeconds :: Int) <> " 秒，不到各部分总时长的四分之一（" <> tshow (round (total / 4) :: Int) <> " 秒）" | not (null background), backgroundSeconds < total / 4 ]
    <> [ "至少一个部分要有大事记（visuals 里写 collage 或 timeline）" | not (any (`elem` allVisuals) ["timeline", "collage"]) ]
    <> [ "“背景”部分“" <> p.title <> "”要有大事记（visuals 里写 collage 或 timeline）" | p <- background, not (any (`elem` p.visuals) ["timeline", "collage"]) ]
    <> [ "第 " <> tshow k <> " 部分要写 2 到 3 个 image_queries（到维基共享资源找照片的检索词：主体一个，地点、场景或历史照片一两个）" | cfg.commonsImages > 0, (k, p) <- zip [1 :: Int ..] o.parts, length (filter (not . T.null . T.strip) p.imageQueries) < 2 ]
    <> [ "写了 " <> t <> " 的部分有 " <> tshow used <> " 个，全片不超过 " <> tshow most <> " 个：只留最需要的，别的部分用照片" | (t, most) <- [("map", 3), ("diagram", 2 :: Int)], let used = length (filter ((t `elem`) . (.visuals)) o.parts), used > most ]
    <> [ "至少一个部分要有图表或数字卡（chart 或 figures）" | not (any (`elem` allVisuals) ["chart", "figures"]) ]
    <> [ "各部分共 " <> tshow (round total :: Int) <> " 秒，应在 " <> tshow (round low :: Int) <> " 到 " <> tshow (round high :: Int) <> " 秒之间" | n >= 4, total < low || total > high ]
 where
  cfg = env.config.video.deep
  n = length o.parts
  total = sum (map (.seconds) o.parts)
  budget = plannedSeconds cfg - fixedSeconds n
  low = budget - 0.05 * plannedSeconds cfg
  high = budget + 0.05 * plannedSeconds cfg
  background = [p | p <- o.parts, p.kind == "背景"]
  backgroundSeconds = sum (map (.seconds) background)
  allVisuals = concatMap (.visuals) o.parts

-- | 提纲的退路：深度报道的各节就是各部分，秒数按字数分配；第二节当作背景。
fallbackOutline :: Env -> Desk -> Feature -> IO Outline
fallbackOutline env desk feature = do
  ms <- readIORef desk.materials
  let chapters = take 6 feature.chapters
      weights = [fromIntegral (max 200 (sum (map T.length c.paragraphs))) | c <- chapters]
      budget = plannedSeconds env.config.video.deep - fixedSeconds (length chapters)
      seconds = [max 120 (min 360 (budget * w / sum weights)) | w <- weights]
      others = take 3 [m.materialId | m <- ms, m.materialId /= "F1"]
      kindOf k
        | k == 1 = "由头"
        | k == 2 = "背景"
        | k == length chapters = "前景"
        | otherwise = "各方"
  pure
    Outline
      { filmTitle = clip 24 feature.headline
      , spine = Spine{question = clip 30 feature.headline, answer = clip 60 (headOr feature.headline (sentencesOf feature.summary)), thread = clip 40 feature.headline}
      , coldOpen = "用提要的第一句开场"
      , parts =
          [ PartPlan
              { title = clip 14 c.heading
              , question = clip 30 c.heading
              , kind = kindOf k
              , brief = "按深度报道“" <> c.heading <> "”一节讲"
              , sources = "F1" : others
              , seconds = s
              , visuals = ["timeline" | k == 2, length feature.timeline >= 2]
              , imageQueries = []
              , advances = clip 40 c.heading
              , points = [clip 30 c.heading]
              , handOff = ""
              }
          | (k, c, s) <- zip3 [1 :: Int ..] chapters seconds
          ]
      , ending = "回到议题的前景"
      }

--------------------------------------------------------------------------------
-- 图库（E2）
--------------------------------------------------------------------------------

-- | 图库：分给各部分的图（编号，给撰稿看的一行说明）、没分出去的备用图（冷开场与结尾可用）。
data Gallery = Gallery
  { byPart :: Map.Map Int [(Text, Text)]
  , spare :: [(Text, Text)]
  , commons :: Int
  -- ^ 其中来自维基共享资源的张数。
  , clips :: Map.Map Int [Clip]
  -- ^ 分给各部分的实拍。
  }

-- | 从材料的原文网页找图（每份最多 3 张）。只留这次新登记的，转载的同一张图不重复。
harvestMaterials :: Desk -> [Material] -> IO (Map.Map Text [Found])
harvestMaterials desk ms =
  Map.fromList <$> forConcurrently [(m, u) | m <- ms, Just u <- [m.url]] \(m, u) -> do
    -- 材料的日期不知道，不给 date：正文里的图按地址里的日期与网页地址的日期比。
    outcome <- findImages desk.studio (object ["url" .= u, "media" .= fitText 16 m.media, "max" .= (3 :: Int)])
    pure (m.materialId, either (const []) (\(found, _) -> [f | f <- found, f.fresh]) outcome)

{- | 按提纲的检索词从维基共享资源找照片：每部分最多三个检索词，每个取 @commons_images@ 张，
署名写作者与许可。
-}
harvestCommons :: Env -> Desk -> Outline -> IO (Map.Map Int [Found])
harvestCommons env desk outline
  | cfg.commonsImages <= 0 = pure Map.empty
  | otherwise =
      Map.fromList <$> forConcurrently (zip [1 :: Int ..] outline.parts) \(k, plan) -> do
        found <- forM (take 3 (nub [q | q <- map T.strip plan.imageQueries, not (T.null q)])) \query -> do
          hits <- commonsPhotos env.http desk.studio cfg.commonsImages query
          case hits of
            Left why -> do
              warn desk.studio.logger ("维基共享资源检索“" <> query <> "”没有做成：" <> why)
              pure []
            Right fs -> pure fs
        pure (k, concat found)
 where
  cfg = env.config.video.deep

{- | 从材料的原文网页找实拍：先找各部分用到的材料，每份最多一段，全片最多 @footage_clips@ 段。
每段分给用到这份材料的部分（几个部分都用时给实拍少的），没人用的给实拍最少的部分。没分到新闻视频的部分，
按提纲的检索词到维基共享资源找一段资料画面。
-}
harvestFootage :: Env -> Desk -> Feature -> Outline -> [Material] -> IO (Map.Map Int [Clip])
harvestFootage env desk feature outline ms
  | cfg.footageClips <= 0 = pure Map.empty
  | otherwise = do
      let used = nub (concatMap (.sources) outline.parts)
          ordered = [m | key <- used, m <- ms, m.materialId == key] <> [m | m <- ms, m.materialId `notElem` used]
          candidates = take (2 * cfg.footageClips) [(m, u) | m <- ordered, Just u <- [m.url]]
      found <- forConcurrently candidates \(m, u) -> do
        got <- gatherClips env.http desk.studio Want{label = m.materialId, pages = [(u, m.media)], titles = [], context = feature.headline <> "（" <> m.media <> "：" <> clip 60 m.title <> "）", limit = 1, broll = []}
        pure [(m.materialId, c) | c <- got]
      let picked = take cfg.footageClips (concat found)
          n = max 1 (length outline.parts)
          partsUsing key = [k | (k, p) <- zip [1 :: Int ..] outline.parts, key `elem` p.sources]
          place assigned (key, c) =
            let options = case partsUsing key of
                  [] -> [1 .. n]
                  ks -> ks
                k = snd (minimum [(length (Map.findWithDefault [] j assigned), j) | j <- options])
             in Map.insertWith (flip (<>)) k [c] assigned
          fromMaterials = foldl place Map.empty picked
      -- 没分到新闻视频的部分，按它的检索词到维基共享资源找一段资料画面（地点、场景在前）。
      broll <- forConcurrently [(k, p) | (k, p) <- zip [1 :: Int ..] outline.parts, null (Map.findWithDefault [] k fromMaterials), not (null p.imageQueries)] \(k, p) -> do
        got <- gatherClips env.http desk.studio Want{label = "第 " <> tshow k <> " 部分", pages = [], titles = [], context = feature.headline <> "（这一部分讲“" <> p.title <> "”：" <> clip 80 p.brief <> "）", limit = 1, broll = drop 1 p.imageQueries <> take 1 p.imageQueries}
        pure (k, got)
      pure (Map.unionWith (<>) fromMaterials (Map.fromList [(k, cs) | (k, cs) <- broll, not (null cs)]))
 where
  cfg = env.config.video.deep

{- | 把图分给各部分，每张只给一个部分（全片同一张图最多用两次，60 秒内不重复）：
维基共享资源的照片给检索它的部分；材料网页的图给用到这份材料的部分（几个部分都用时轮流分）；
没人用的材料的图先补给图少的部分，补到每部分 3 张，剩下的备用。本报的配图（相关稿件）只在它的
原文网页没有找到图时才放进来，免得同一张图换个编号出现两次。深度报道的配图留给冷开场。
-}
assignGallery :: Edition -> Feature -> Outline -> Map.Map Text Text -> Map.Map Text [Found] -> Map.Map Int [Found] -> Gallery
assignGallery edition feature outline byUrl fromMaterials fromCommons =
  Gallery{byPart = Map.map (map entry) final, spare = map entry leftover, commons = sum (map length (Map.elems fromCommons)), clips = Map.empty}
 where
  n = max 1 (length outline.parts)
  partsUsing m = [k | (k, p) <- zip [1 :: Int ..] outline.parts, m `elem` p.sources]
  direct =
    Map.fromListWith (flip (<>)) $
      [(k, fs) | (k, fs) <- Map.toList fromCommons]
        <> [ (ks !! (i `mod` length ks), [f])
           | (m, fs) <- Map.toList materials
           , let ks = partsUsing m
           , not (null ks)
           , (i, f) <- zip [0 :: Int ..] fs
           ]
  unused = [f | (m, fs) <- Map.toList materials, null (partsUsing m), f <- fs]
  -- 深度报道的配图（img-F1，留给开场）多半就取自材料网页：同一来源、长宽比相同的，算同一张，不进图库。
  materials = Map.map (filter (not . sameAsFeature)) fromMaterials
  sameAsFeature f = case feature.image of
    Just pic
      | pic.credit == f.credit
      , pic.height > 0
      , f.height > 0 ->
          abs (fromIntegral pic.width / fromIntegral pic.height - fromIntegral f.width / fromIntegral f.height :: Double) < 0.02
    _ -> False
  index = articleIndex edition
  harvested = Map.keysSet (Map.filter (not . null) fromMaterials)
  paper =
    [ Found{key = "img-" <> key, url = "", credit = pic.credit, width = pic.width, height = pic.height, caption = a.headline, small = pic.width < 800, fresh = True}
    | key <- feature.related
    , Just (_, a) <- [Map.lookup key index]
    , Just pic <- [a.image]
    , not (any (\c -> maybe False (`Set.member` harvested) (Map.lookup c.url byUrl)) a.sources)
    ]
  -- 没分出去的图依次补给图最少的部分（不到 3 张的），剩下的备用。
  (final, leftover) = foldl fill (Map.unionWith (<>) direct (Map.fromList [(k, []) | k <- [1 .. n]]), []) (paper <> unused)
  fill (assigned, rest) f =
    case sortOn (length . snd) (Map.toList assigned) of
      (k, fs) : _ | length fs < 3 -> (Map.insert k (fs <> [f]) assigned, rest)
      _ -> (assigned, rest <> [f])
  entry f = (f.key, foundLine f)

--------------------------------------------------------------------------------
-- 章节撰稿
--------------------------------------------------------------------------------

newtype PartInput = PartInput [ShotInput]

instance FromJSON PartInput where
  parseJSON = withObject "PartInput" \o -> PartInput <$> o .: "shots"

-- | 写一个部分。返回画面、存疑的句子与记录。
runPart :: Env -> Desk -> Feature -> Outline -> Gallery -> Int -> PartPlan -> IO ([Scene], [Doubt], StepReport)
runPart env desk feature outline gallery k plan = do
  research <- newResearch cfg.searchBudget cfg.readBudget
  imageBudget <- newIORef cfg.imageBudget
  chartBudget <- newIORef cfg.chartBudget
  mapBudget <- newIORef 1
  previewBudget <- newIORef cfg.previewBudget
  texts <- readIORef desk.studio.sources
  ms <- readIORef desk.materials
  let label = "深度·第" <> tshow k <> "部分"
      mine = Map.findWithDefault [] k gallery.byPart
      others = Set.fromList ([key | (j, xs) <- Map.toList gallery.byPart, j /= k, (key, _) <- xs] <> map fst gallery.spare <> ["img-F1" | isJust feature.image])
      clipsHere = Map.findWithDefault [] k gallery.clips
      prompt = partPrompt env feature outline ms texts mine clipsHere k plan
  (run, problems) <-
    agent env label (partSystem env desk.studio) prompt "你还没有调用 submit_part。请现在写好这一部分，调用 submit_part 交稿。" \slot ->
      pure
        ( [viewMaterialTool desk, readPageTool env desk research]
            <> searchTools env research
            <> [ findImagesTool desk.studio imageBudget
               , makeChartTool desk.studio chartBudget
               , makeMapTool desk.studio mapBudget
               , previewTool desk.studio previewBudget
               , locateTool desk.studio
               , checkSpeechTool desk.studio "narrator"
               , compiled (partTool env desk (length mine + length clipsHere) others (Set.fromList (map (.key) clipsHere)) k plan slot)
               ]
        )
  trail <- reverse <$> readIORef research.trail
  case run.value of
    Just (scenes, doubts) ->
      pure (scenes, doubts, stepReport ("video.deep.part" <> tshow k) (label <> "：" <> tshow (length scenes) <> " 个画面，存疑 " <> tshow (length doubts) <> " 句，" <> run.modelName <> "。") run problems (object ["trail" .= trail]))
    Nothing -> do
      let scenes = fallbackPart feature k plan
      pure (scenes, [], stepReport ("video.deep.part" <> tshow k) (label <> "：未能交稿，改为朗读深度报道的相应一节。") run problems (object ["trail" .= trail]))
 where
  cfg = env.config.video.deep

partSystem :: Env -> Studio -> Text
partSystem env studio =
  T.unlines $
    [ "你是幻想乡新闻社《東亞視界》视频部的撰稿，为解释性专题片《" <> cfg.program <> "》写其中一个部分的解说词并设计画面。解说的角色是 narrator；直接引语交给 quote 角色读。"
    , ""
    , "观众多是中国大陆的观众，对别国的政体、政党、选举制度与近现代史未必了解。不能假定观众已经知道：第一次提到的政党、机构、制度、人物，用一两句话交代是什么（例如这个党代表谁、什么时候成立、现在是执政还是在野）。如果这一部分是“背景”，就把历史沿革与制度背景讲透，一直讲到今天这件事为什么会发生。"
    , ""
    , "主线：全片只回答一个问题（见下面的“全片的问题”），你写的这一部分是回答它的一步。观众反映以前的片子信息太多、没有主线、串不起来，看着累也无聊。所以："
    , "· 只讲分给你的 2 到 3 个要点。每个要点讲清楚是什么、为什么、意味着什么，配一个具体的例子、场景或人物；材料里与主线无关的内容，再有新闻价值也不写。宁可少讲，讲透。"
    , "· 时间花在解释与例子上，不要用更多的事实去填满时长。"
    , "· 数字要节制：一句话最多一个数字，配音里的数字（日期、年份也算）每分钟不超过 " <> number numbersPerMinute <> " 个（“背景”部分 " <> number backgroundNumbersPerMinute <> " 个），程序会数；关键数字交给数字卡、图表，大事记的年份交给画面。人名、机构名只留必需的，第一次出现时交代是谁。"
    , "· 这一部分讲到最后一件事就停，不总结，不抛问题，不预告下一部分。“接下去”一栏只是让你知道下一部分从哪里讲起，好在合适的地方收住，不要念出来。章节开头的承上启下由统稿写，你从第一个要点直接讲起。"
    , ""
    , "写法："
    , "1. 按后面附的播音稿规范写，尤其是第一节“讲法”：像一个懂行的人把这段事从头讲给朋友听，不写成论文，也不写成通稿。按时间或因果顺着讲，说清楚谁想要什么、于是做了什么、别人怎么应对、后来怎样，用“因为”“所以”“但是”“后来”“当时”把事情连成完整的长句，一句话一般 25 到 45 个字；关键数字配一个材料里的参照。几乎不用问句（一个部分最多 1 个），不自问自答，不写悬念、点题、比喻和警句。冒号、破折号与规范里列出的禁用句式一处都不许有，程序会退回。口语，可以用“我们”“咱们”。篇幅按分配的秒数写，大约每秒 4 个字，误差不超过 12%。"
    , "2. 事实只能来自材料：数字、日期、人名、引语与原文一致，不编造，拿不准的不写。材料不够时可以检索、细读，读到的网页会登记为新材料。"
    , "3. 每句配音的 refs 写支持这句话的材料编号；含数字、日期、人名、引语的句子必须写。程序会逐句核对句中的数字，核对不上的交给核查，核查不通过的句子会被删掉。"
    , "4. 镜头：画面以真实的画面为主。我们学的那几位作者，屏幕上几乎一直是实拍、照片、老照片与资料片，几秒一换，文字只在字幕里；文字卡（anchor、figures、quote、voices、timeline）是没有画面时的退路。程序会查：照片与实拍画面至少占这一部分的一半（图库的图不够时按每张图约 7 秒算）。照片用 story：title 是屏幕标题（不超过 14 字，写这个画面的要点，不要写部分标题），image 写图片编号，分 2 到 3 步、每步换一张不同的图（第 2、3 步的图写进 images）。只用分给这一部分的图（见下面的图库），或用 find_images 从材料网页另找的图；标着“小图”的尽量不用。图库里的资料照片（人物、建筑、城市、河流、矿区）可以配背景、地点与过渡的句子，但不要拿它当成当天的现场来讲。没有专门画面的过渡句用 keyword 压在前一个照片上，不要停在主持卡上念。连续的文字画面不超过 70 秒，开头 30 秒内、结尾最后 40 秒内要有照片（前后都接着章节卡）。"
    , "   关键数字用 figures 数字卡或 chart 图表（make_chart 当场核对出处，通过的才有编号）：figures 的 value 只写数量（金额、比例、电量、人数等，连同单位），不写日期、年份，也不写不含数字的文字。讲年代用大事记：图库里有老照片、历史照片时优先用 collage（剪报拼贴，每条写年份与说明，逐张贴上，比文字的时间线好看），没有时用 timeline（至少 3 条）；“背景”部分一定要有其中一种。有分量的原话用 quote 引语卡；各方说法对照用 voices（至少两方）；文字要点用 anchor 文字卡（section 写本部分标题，text 写要点）。数字卡、引语卡、大事记与各方说法的 evidence 从材料里逐字摘出含这个事实的一段，对不上原文的会被退回；外语原话译成中文时写 translated: true。"
    , "   实拍：列着“分给这一部分的实拍”的，在讲到相关事件时用 footage（全屏实拍）：cuts 列 1 到 4 个镜头，每个写 clip（片段编号）与 shot（镜头编号），只选列出的镜头，全景、中景、近景依次接，每个镜头放 2.5 到 5 秒（看列出的起止时间）；一步一个镜头，配音按步分开。低清片段只能用 tv（小电视）。不是当天这件事的画面不要用来讲当天的事。"
    , "   活照片与空间：story 的横幅照片有前景、背景层次时写 motion: parallax（景深视差，人像特写不用），或写 data.detail 推到照片里的一个框；同一事件的 3 到 4 张照片用 montage 快速连切；讲历史时用 collage（剪报拼贴，代替部分大事记文字卡，每条写年份与说明，evidence 逐字摘自材料）；交代地点用 satellite（卫星影像从地区推到地点，place 先用 locate 查，查不到的换附近的城市）。"
    , "   地图、人物与关系：讲几个国家的位置、一条河流经哪里、几座城的相对位置时，用 make_map 做地图（view 选视野，highlight 给相关国家着色，pins 按讲到的次序写要标的地点），再用 map 画面，一步标出一个地点，讲到它时再出现。第一次讲到一位关键人物时可以用 person 人物卡（image 写图库里他的照片，没有就不写；name 姓名，identity 身份，points 二到四条、逐条出现、一步一条），一个部分最多一张。谁控制谁、货与钱怎么流、几方的关系用 diagram 关系图（layout 选流程、谱系或环形，nodes 三到八个，edges 写箭头与线上的字；按 focus 分步，讲到谁圈出谁）。两三方并排比（两国做法、改革前后）用 compare，一行比一件事，每行 evidence 逐字摘自材料。map 与 diagram 只有“打算用的画面”里列了才能用；这四种每种一个部分最多一张，不算照片画面，不能挤掉照片。"
    , "   原文卡：有分量的原话、关键数字的出处、条约与法律条文，用 source-card 代替引语卡与主持卡：paragraphs 从材料原文里逐字摘一两段（不翻译、不改写，合计不超过 200 字或 120 个词），highlight 是其中要划出的那一句（逐字），title 照抄原文标题（超过 60 字的只抄前半句），media 写媒体或机构名，lang 写原文语言（ja、ko、en、ru、zh……），points 写一到三条中文要点（逐条出现，配音分步对应），各句 refs 写这份材料的编号。过渡句可以用 keyword（关键词叠在前一个画面上，停 2 到 4 秒），只能紧接在 story、footage、montage、satellite 后面。"
    , "5. 画面节奏：每个画面每一步的配音不超过 " <> tshow (round cfg.maxSceneSeconds :: Int) <> " 秒，也就是同一步的几句合计不超过约 " <> tshow (stepChars cfg) <> " 字。不要为了这个上限把话写碎：一句长话在逗号处分成两行，前一行以逗号结尾，后一行的 step 加 1（换下一张图），两行都写 refs，念出来仍是一句；一句话要在同一个镜头里说完。再长就分步（story 换图，timeline、figures、chart、voices 逐项出现）或拆成几个镜头。文字卡的每一步同样不超过这个长度，否则画面长时间不动：anchor 与 quote 只有一步，话多就拆成两张要点不同的卡，或改用照片、数字卡。同一张图全片最多用两次，60 秒内不能重复。画面要有变化，不要连续用同一个模板超过三次。"
    , "6. 字幕与画面上不写链接；称谓与措辞按写作规范。只写这一部分，不写全片的开场白与结束语，不重复其他部分的内容。"
    , "7. 拿不准的句子先用 check_speech 查；版式拿不准时用 preview_scene 看文字是否放得下。最后调用一次 submit_part 交稿；没有通过检查时按问题清单逐条改正后重交。"
    , ""
    , "画面模板目录（data 的字段以它为准）："
    , catalogFor studio.catalog visualKinds
    ]
      <> policyLines env.config
      <> ["", studio.guide, "", env.style]
 where
  cfg = env.config.video.deep

partPrompt :: Env -> Feature -> Outline -> [Material] -> Map.Map Text Text -> [(Text, Text)] -> [Clip] -> Int -> PartPlan -> Text
partPrompt env feature outline ms texts images clips k plan =
  T.unlines $
    [ "片名：《" <> outline.filmTitle <> "》。"
    , "全片的问题：" <> outline.spine.question
    , "全片的结论（看完要让观众记住）：" <> outline.spine.answer
    , "贯穿全片的线索：" <> outline.spine.thread
    , ""
    , "全片各部分（每部分是回答全片问题的一步）："
    ]
      <> [ (if j == k then "▶ " else "  ") <> tshow j <> ". " <> p.title <> "（" <> p.kind <> "，约 " <> tshow (round p.seconds :: Int) <> " 秒）：" <> p.question <> " —— 推进：" <> p.advances
         | (j, p) <- zip [1 :: Int ..] outline.parts
         ]
      <> [ ""
         , "你写第 " <> tshow k <> " 部分“" <> plan.title <> "”（" <> plan.kind <> "），约 " <> tshow (round plan.seconds :: Int) <> " 秒、" <> tshow (round (plan.seconds * 4) :: Int) <> " 字。要回答的问题：" <> plan.question
         , "上一部分讲到哪里（章节导语会接上）：" <> (if k == 1 then "（第一部分，接冷开场：" <> outline.coldOpen <> "）" else maybe "" (.handOff) (lookup (k - 1) (zip [1 ..] outline.parts)))
         , "这一部分在主线上推进的一步：" <> plan.advances
         , "只讲这几个要点：" <> T.intercalate "；" plan.points
         , "接下去（下一部分从这里讲起，不要念出来）：" <> plan.handOff
         , "怎么讲：" <> plan.brief
         , "打算用的画面：" <> (if null plan.visuals then "自定" else T.intercalate "、" plan.visuals)
         , ""
         , "图库里分给这一部分的图（大图在前；别的部分的图不要用）：" <> (if null images then "没有。用 find_images 从材料的原文网页里找" <> (if env.config.video.deep.imageBudget > 0 then "" else "（这次不能找图，用图表、数字卡、大事记）") <> "。" else "")
         ]
      <> ["- " <> line | (_, line) <- images]
      <> concat [["", "分给这一部分的实拍（cuts 写 clip 与 shot，只选列出的镜头；低清的只能用 tv）："] <> ["- " <> clipLine c | c <- clips] | not (null clips)]
      <> [ ""
         , "材料表（refs 写编号；全文用 view_material 看）："
         ]
      <> ["[" <> m.materialId <> "] " <> m.media <> "｜" <> clip 50 m.title <> maybe "" ("｜" <>) m.url | m <- ms]
      <> ["", "指定给这一部分的材料："]
      <> concat
        [ ["", "### [" <> key <> "]", T.take (if key == "F1" then 12000 else 7000) text]
        | key <- nub ("F1" : plan.sources)
        , Just text <- [Map.lookup key texts]
        ]
      <> concat [["", "本期深度报道的配图（img-F1）留给开场，这一部分不用。"] | isJust feature.image]

{- | 交稿的检查：播音稿、出处、画面与质量提示（见 'checkScenes'），时长，以及画面的配比（E1）：
至少两个照片或图表画面（三分钟以上的部分三个；图库里分给这一部分的图不够时按张数算），
“背景”部分要有大事记，
不用分给别的部分的图；有图可用时，连续的文字画面中间不超过 70 秒，开头不超过 30 秒、结尾不超过 40 秒
（前后接着章节卡，也是文字画面；全片的目标是 90 秒）。
-}
partTool :: Env -> Desk -> Int -> Set.Set Text -> Set.Set Text -> Int -> PartPlan -> IORef (Maybe ([Scene], [Doubt])) -> LT.AgentTool PartInput
partTool env desk available others ownClips k plan slot =
  L.agentTool
    "submit_part"
    "提交这一部分的镜头。没有通过检查时会返回问题清单，改正后重新提交。"
    (L.jsonParams (objectOf [("shots", S.Required (arrayOf (shotSchema visualKinds ["narrator", "quote"] True) 1 "镜头，按先后"))]))
    \_ (PartInput shots0) _ _ -> do
      known <- readIORef desk.studio.clips
      texts <- readIORef desk.studio.sources
      let fixed = [(shot{shotData = d}, ps) | shot <- shots0, let (d, ps) = fillCuts known ownClips shot.shotTemplate shot.shotData]
          shots = map fst fixed
          scenes = zipWith (\j shot -> cite (shotScene "narrator" [] ("p" <> tshow k <> "-" <> tshow j) shot)) [1 :: Int ..] shots
          -- 原文卡摘录的材料补进出处（只在画面各句没写出处时找全部材料）。
          cite sc = citeOriginals [(key, t) | key <- citable sc, Just t <- [Map.lookup key texts]] sc
          citable sc = case [r | r <- nub (concatMap (.refs) sc.sentences), r /= "F1"] of
            [] -> [key | key <- Map.keys texts, key /= "F1"]
            refs -> refs
          -- 原文卡只能摘录材料的原文：画面各句 refs 写的材料，没写时任何一份材料都行。
          cardProblems = concat [sourceCardProblems (cardTexts texts sc) sc | sc <- scenes]
          unsourced = ["“" <> clip 24 l.text <> "”含数字，要在 refs 里写出处" | s <- scenes, l <- s.sentences, T.any isDigit l.text, null l.refs]
      checked <- checkScenes desk.studio (pacingLimit cfg.maxSceneSeconds) False scenes
      let got = sceneSeconds checked scenes
          visuals = length (filter ((`elem` pictureKinds) . (.template)) scenes)
          -- 三分钟以上的部分要三个，短的两个；图库里的图不够时按张数（加上做了的图表）算。
          wanted = min (if plan.seconds >= 180 then 3 else 2) (available + length (filter ((== "chart") . (.template)) scenes))
          borrowed = nub [t | sc <- scenes, t <- payloadStrings sc.payload, Set.member t others]
          -- 配音里的数字（引语不算）：每分钟不超过几个。
          spokenNumbers = sum [length (digitRuns l.text) | s <- scenes, l <- s.sentences, l.voice /= "quote"]
          numberLimit = (if plan.kind == "背景" then backgroundNumbersPerMinute else numbersPerMinute) * got / 60
          cards = length (filter ((== "source-card") . (.template)) scenes)
          -- 真实画面的秒数：至少占一半，但图不够时按每张图约 7 秒、每段实拍约 14 秒算，不强求。
          pictured = sum [Map.findWithDefault 0 sc.sceneId checked.seconds | sc <- scenes, sc.template `elem` ["story", "footage", "tv", "montage", "collage", "satellite", "keyword"]]
          pictureFloor = min (0.5 * got) (7 * fromIntegral (available + 2 * Set.size ownClips))
          problems =
            concatMap snd fixed
              <> cardProblems
              <> ["这一部分用了 " <> tshow cards <> " 张 source-card（原文卡），最多两张：只留最有分量的原话、条文或数字出处" | cards > 2]
              <> [ "这一部分用了 " <> tshow used <> " 张 " <> t <> "，最多 " <> tshow most <> " 张" <> (if most == 0 then "（提纲没有把它分给这一部分）" else "") <> "：换成照片画面，或把要点并进一张"
                 | t <- ["map", "diagram", "compare", "person"]
                 , let used = length (filter ((== t) . (.template)) scenes)
                       most = if t `elem` ["map", "diagram"] && not (null plan.visuals) && t `notElem` plan.visuals then 0 else 1 :: Int
                 , used > most
                 ]
              <> unsourced
              <> passageProblems "这一部分的配音" [[l.text | l <- s.sentences, l.voice /= "quote"] | s <- scenes]
              <> questionProblems "这一部分的配音" 1 [l.text | s <- scenes, l <- s.sentences, l.voice /= "quote"]
              <> checked.problems
              <> [ "这一部分约 " <> tshow (round got :: Int) <> " 秒，分配的是 " <> tshow (round plan.seconds :: Int) <> " 秒，" <> (if got > plan.seconds then "请删减" else "请补充")
                 | abs (got - plan.seconds) > 0.12 * plan.seconds
                 ]
              <> [ "这一部分只有 " <> tshow visuals <> " 个照片或图表画面（footage、tv、story、montage、collage、satellite、map、chart），至少要 " <> tshow wanted <> " 个：用图库里分给这一部分的图（每步换一张），或做一张图表"
                 | visuals < wanted
                 ]
              <> [ "“背景”部分要有大事记（有老照片时用 collage 剪报拼贴，没有时用 timeline，至少 3 条），交代来龙去脉" | plan.kind == "背景", not (any ((`elem` ["timeline", "collage"]) . (.template)) scenes) ]
              <> [ "图 " <> T.intercalate "、" borrowed <> " 分给了别的部分或留给开场，换用分给这一部分的图" | not (null borrowed) ]
              <> [ "配音里有 " <> tshow spokenNumbers <> " 个数字（日期、年份也算），这一部分约 " <> tshow (round got :: Int) <> " 秒，不超过 " <> tshow (floor numberLimit :: Int) <> " 个：只留观众要记住的，其余删掉或改成“近一半”“几十年来”这样的说法，日期能省就省；时长用解释与例子补"
                 | fromIntegral spokenNumbers > numberLimit
                 ]
              <> (if available > 0 then textRunProblems 70 checked.seconds scenes <> edgeProblems checked.seconds scenes else [])
              <> [ "照片与实拍画面（story、footage、montage、collage、satellite、keyword）只有约 " <> tshow (round pictured :: Int) <> " 秒，按图库里的 " <> tshow available <> " 张图" <> (if Set.null ownClips then "" else "和 " <> tshow (Set.size ownClips) <> " 段实拍") <> "，至少要约 " <> tshow (round pictureFloor :: Int) <> " 秒：把文字卡讲的内容配上照片（每步换图），过渡句用 keyword 压在照片上，文字卡只留非用不可的"
                 | pictured < pictureFloor - 5
                 ]
      case problems of
        [] -> do
          writeIORef slot (Just (scenes, checked.doubts))
          pure (stopResult ("已收到第 " <> tshow k <> " 部分，约 " <> tshow (round got :: Int) <> " 秒。" <> (if null checked.doubts then "" else "有 " <> tshow (length checked.doubts) <> " 句的数字与原文对不上，交给核查。")))
        _ -> pure (problemsResult problems)
 where
  cfg = env.config.video.deep
  cardTexts texts sc = case nub (concatMap (.refs) sc.sentences) of
    [] -> [t | (key, t) <- Map.toList texts, key /= "F1"]
    refs -> [t | r <- refs, r /= "F1", Just t <- [Map.lookup r texts]]
  -- 开头、结尾的文字画面：前后是章节卡，连起来就长了。
  edgeProblems seconds scenes =
    let runs = textRuns seconds scenes
        startsText = case scenes of
          first : _ -> not (visualScene first)
          [] -> False
        endsText = case reverse scenes of
          final : _ -> not (visualScene final)
          [] -> False
     in [ "这一部分开头连续约 " <> tshow (round x :: Int) <> " 秒都是文字画面（前面是章节卡，不超过 30 秒）：开头尽快上照片或图表"
        | startsText
        , (x, _, _) : _ <- [runs]
        , x > 30
        ]
          <> [ "这一部分结尾连续约 " <> tshow (round x :: Int) <> " 秒都是文字画面（后面是下一部分的章节卡，不超过 40 秒）：结尾放一个照片或图表画面"
             | endsText
             , (x, _, _) : _ <- [reverse runs]
             , x > 40
             ]

-- | 一部分没能交稿时：朗读深度报道里相应的一节，按秒数截取，每张文字卡约 44 字（一步不超过 12 秒）。
fallbackPart :: Feature -> Int -> PartPlan -> [Scene]
fallbackPart feature k plan =
  [ scene ("p" <> tshow k <> "-" <> tshow j) "anchor" (object ["section" .= fitText 10 plan.title, "text" .= fitText 60 (headOr plan.question group)]) [Line{voice = "narrator", text = t, step = 1, refs = ["F1"], pause = Nothing} | t <- group]
  | (j, group) <- zip [1 :: Int ..] (groupBy 44 picked)
  ]
 where
  chapter = case drop (k - 1) feature.chapters of
    c : _ -> c.paragraphs
    [] -> [feature.summary]
  sentences = concatMap sentencesOf chapter
  picked = takeChars (round (plan.seconds * 4)) sentences
  takeChars _ [] = []
  takeChars n (s : rest)
    | n <= 0 = []
    | otherwise = s : takeChars (n - T.length s) rest

--------------------------------------------------------------------------------
-- 统稿
--------------------------------------------------------------------------------

data Edit = Edit
  { coldOpen :: [LineInput]
  , hook :: Maybe Text
  -- ^ 冷开场字幕条上的钩子句。
  , coldImages :: [Text]
  , chapterLines :: [(Int, [Text])]
  , endingLines :: [LineInput]
  , endingImages :: [Text]
  -- ^ 结尾开头几句配的图（回到片中的画面）。
  , deletes :: [Text]
  , rewrites :: [(Text, Int, Text)]
  }

instance FromJSON Edit where
  parseJSON = withObject "Edit" \o -> do
    chapters <- o .:? "chapters" .!= []
    rewrites <- o .:? "rewrites" .!= []
    single <- o .:? "cold_open_image"
    several <- o .:? "cold_open_images" .!= []
    Edit
      <$> o .: "cold_open"
      <*> o .:? "hook"
      <*> pure (nub (maybe [] pure single <> several))
      <*> mapM (withObject "chapter" \c -> (,) <$> c .: "part" <*> c .: "lines") chapters
      <*> o .: "ending"
      <*> o .:? "ending_images" .!= []
      <*> o .:? "delete" .!= []
      <*> mapM (withObject "rewrite" \r -> (,,) <$> r .: "scene" <*> r .: "line" <*> r .: "text") rewrites

-- | 统稿交来的东西，转成画面以后。
data Edited = Edited
  { opening :: [Scene]
  -- ^ 冷开场。
  , chapterCards :: [Scene]
  , bodies :: [(Int, PartPlan, [Scene])]
  , closing :: [Scene]
  }

runEdit :: Env -> Desk -> Feature -> Outline -> Gallery -> [(Int, PartPlan, [Scene])] -> IO (Edit, StepReport)
runEdit env desk feature outline gallery written = do
  barred <- readIORef desk.studio.banned
  let fallback = fallbackEdit feature outline
      -- 冷开场与结尾可用的图：没用过的，加上各部分只用过一次的（同一张图全片最多用两次）。
      uses = Map.fromListWith (+) [(t, 1 :: Int) | (_, _, scenes) <- written, sc <- scenes, t <- payloadStrings sc.payload, "img-" `T.isPrefixOf` t || "web-" `T.isPrefixOf` t]
      described = Map.fromList (concat (Map.elems gallery.byPart) <> gallery.spare)
      openers =
        ["img-F1：本期深度报道的配图" | isJust feature.image, Map.notMember "img-F1" uses, Set.notMember "img-F1" barred]
          <> [d | (k, d) <- gallery.spare, Map.notMember k uses]
          <> [Map.findWithDefault k k described <> "（片中用过一次，冷开场与结尾合起来只能再用一次）" | (k, 1) <- Map.toList uses]
  (run, problems) <-
    agent env "深度·统稿" (editSystem env desk.studio) (editPrompt outline openers written) "你还没有调用 submit_edit。请现在调用 submit_edit 交稿。" \slot ->
      pure [viewMaterialTool desk, checkSpeechTool desk.studio "narrator", compiled (editTool env desk outline written slot)]
  let summary = case run.value of
        Just e -> "深度报告统稿：删去 " <> tshow (length e.deletes) <> " 个画面，改写 " <> tshow (length e.rewrites) <> " 句，" <> run.modelName <> "。"
        Nothing -> "深度报告统稿：未能交稿，冷开场与结尾取自深度报道的提要。"
  pure (fromMaybe fallback run.value, stepReport "video.deep.edit" summary run problems Null)

editSystem :: Env -> Studio -> Text
editSystem env studio =
  T.unlines $
    [ "你是幻想乡新闻社《東亞視界》视频部的统稿编辑。专题片《" <> cfg.program <> "》的各部分已经由几位撰稿分头写好，你把它们统成一部片子。解说的角色是 narrator。"
    , ""
    , "这部片子只回答一个问题，有一条贯穿全片的线索（见下面的“全片的问题”“线索”）。观众反映以前的片子信息太多、没有主线、各部分串不起来。你的任务是把各部分串成一条主线：观众任何时候都知道片子在回答什么、现在走到了哪一步。"
    , ""
    , "要做的："
    , "1. cold_open：冷开场，2 到 6 句、约 25 秒，直接讲一件具体的事（哪一天、在哪里、谁做了什么），带出线索，最后一句平平常常地说这部片子要讲什么（例如“这条边界是怎么划乱的，得从1907年讲起。”）。不设悬念，不用问句，不用“谁也没想到”；也不要用“今天我们来聊”“本期节目”开头。hook 是冷开场字幕条上的一句话（不超过 14 字，写具体的事实，例如“电表一过三千瓦就断电”），不要写“开篇”。cold_open_images 写 1 到 3 张图（只从下面列出的可用的图里选），冷开场按句分步，每步换一张。"
    , "2. chapters：每个部分开头的章节导语，1 到 2 句、合计不超过 " <> tshow (stepChars cfg) <> " 字：一句陈述，说接下来讲哪件事，像讲故事的人换一段时顺口说的话（例如“这套地图是1907年前后画的，当时泰国还叫暹罗。”）。不用问句，不总结上一部分，也不照读章节卡上的标题与问题。"
    , "3. ending：结尾，3 到 6 句、约 30 秒：用平常的话把结论说出来（见下面），讲清楚事情现在停在哪里、下一件定下来的事是什么，说完就收；不用问句，不写对仗的句子和警句，不展望，不呼吁，不加新的事实与数字，不把各部分逐一复述一遍。每句另写 point：这句的要点（不超过 20 字），结尾的画面上逐张显示，每张不同。ending_images 写 1 到 2 张图，结尾开头的几句配这几张照片（例如回到冷开场的画面），免得片尾全是文字卡；要选与上次出现相隔一分钟以上的图。"
    , "4. delete：各部分之间重复的画面，以及离主线太远、删了不影响回答全片问题的枝节画面（写画面编号）；重复的删掉后面的那个，背景交代重复的保留第一次。"
    , "5. rewrites：改顺衔接，改掉前后矛盾的说法，把读起来像书面总结、设问、警句的地方改成平常的叙述，补上第一次出现时缺的交代（例如政党、机构是什么）、把堆砌的数字改成观众听得懂的说法。写画面编号、第几句（从 1 数）与改后的整句；改写不能加入原句没有的数字。"
    , "冷开场与结尾的句子同样写 refs（材料编号）。全片时长目标 " <> tshow (round (plannedSeconds cfg) :: Int) <> " 秒，误差不超过 7%：太长就多删重复，太短就少删。"
    , "按后面附的播音稿规范写，尤其是第一节“讲法”。冒号、破折号与规范里列出的禁用句式一处都不许有。一步放不下的长句在逗号处分成两条，前一条以逗号结尾。最后调用一次 submit_edit 交稿；没有通过检查时改正后重交。"
    ]
      <> policyLines env.config
      <> ["", studio.guide, "", env.style]
 where
  cfg = env.config.video.deep

editPrompt :: Outline -> [Text] -> [(Int, PartPlan, [Scene])] -> Text
editPrompt outline openers written =
  T.unlines $
    [ "片名：《" <> outline.filmTitle <> "》"
    , "全片的问题：" <> outline.spine.question
    , "全片的结论：" <> outline.spine.answer
    , "线索：" <> outline.spine.thread
    , "冷开场的设想：" <> outline.coldOpen
    , "结尾的设想：" <> outline.ending
    , ""
    ]
      <> (if null openers then [] else "冷开场与结尾可用的图（同一张图全片最多用两次，片中已用两次的不能再用）：" : map ("- " <>) openers <> [""])
      <> concat
        [ ["## 第 " <> tshow k <> " 部分：" <> plan.title <> "（" <> plan.kind <> "）——" <> plan.question, "推进：" <> plan.advances <> "；接下去：" <> plan.handOff] <> concatMap sceneLines scenes <> [""]
        | (k, plan, scenes) <- written
        ]
 where
  sceneLines s =
    ("[" <> s.sceneId <> "] " <> s.template <> imageNote s)
      : ["  " <> tshow j <> ". " <> l.text <> refNote l | (j, l) <- zip [1 :: Int ..] s.sentences]
  refNote l = if null l.refs then "" else "（" <> T.intercalate "、" l.refs <> "）"
  imageNote s = case [t | t <- payloadStrings s.payload, "img-" `T.isPrefixOf` t || "web-" `T.isPrefixOf` t] of
    [] -> ""
    imgs -> "，图 " <> T.intercalate "、" (nub imgs)

editTool :: Env -> Desk -> Outline -> [(Int, PartPlan, [Scene])] -> IORef (Maybe Edit) -> LT.AgentTool Edit
editTool env desk outline written slot =
  L.agentTool
    "submit_edit"
    "提交统稿：冷开场、章节导语、结尾、删去与改写。没有通过检查时会返回问题清单，改正后重新提交。"
    (L.jsonParams schema)
    \_ edit _ _ -> do
      verdict <- judge edit
      case verdict of
        Right total -> accept edit total ""
        Left problems -> do
          -- 只是改写过的画面通不过（改长了一步、改丢了句子）时，这几个画面保留原句再查一次，免得在一两句上反复退回。
          let culprits = nub [sid | (sid, _, _) <- edit.rewrites, any (mentions sid) problems]
              kept = Edit{coldOpen = edit.coldOpen, hook = edit.hook, coldImages = edit.coldImages, chapterLines = edit.chapterLines, endingLines = edit.endingLines, endingImages = edit.endingImages, deletes = edit.deletes, rewrites = [r | r@(sid, _, _) <- edit.rewrites, sid `notElem` culprits]}
          if not (null culprits) && all (\p -> any (`mentions` p) culprits) problems
            then
              judge kept >>= \case
                Right total -> accept kept total ("改写 " <> T.intercalate "、" culprits <> " 后没有通过检查，这几个画面保留原句。")
                Left _ -> pure (problemsResult problems)
            else pure (problemsResult problems)
 where
  mentions sid p = any (`T.isInfixOf` p) ["“" <> sid <> "”", "画面 " <> sid <> " "]
  accept edit total note = do
    writeIORef slot (Just edit)
    pure (stopResult ("已收到统稿，全片约 " <> tshow (round total :: Int) <> " 秒。" <> note))
  judge edit = do
        known <- readIORef desk.studio.assets
        let edited = applyEdit (stepChars cfg) outline.filmTitle edit written
            newScenes = edited.opening <> edited.chapterCards <> edited.closing <> [s | (_, _, scenes) <- edited.bodies, s <- scenes, s.sceneId `elem` [sid | (sid, _, _) <- edit.rewrites]]
            sceneIds = [s.sceneId | (_, _, scenes) <- written, s <- scenes]
            originalLine sid j = listToMaybe [l | (_, _, scenes) <- written, s <- scenes, s.sceneId == sid, (i, l) <- zip [1 ..] s.sentences, i == j]
            structural =
              [ "没有这个画面编号：" <> sid | sid <- edit.deletes <> [sid | (sid, _, _) <- edit.rewrites], sid `notElem` sceneIds ]
                <> [ "画面 " <> sid <> " 没有第 " <> tshow j <> " 句" | (sid, j, _) <- edit.rewrites, sid `elem` sceneIds, null (originalLine sid j) ]
                <> [ "画面 " <> sid <> " 改写的“" <> clip 24 t <> "”加入了原句没有的数字：" <> T.intercalate "、" extra
                   | (sid, j, t) <- edit.rewrites
                   , Just l <- [originalLine sid j]
                   , let extra = [d | d <- numbersIn t, d `notElem` numbersIn l.text]
                   , not (null extra)
                   ]
                <> questionProblems "冷开场" 0 (map (.lineText) edit.coldOpen)
                <> questionProblems "章节导语" 0 (concatMap snd edit.chapterLines)
                <> questionProblems "结尾" 0 (map (.lineText) edit.endingLines)
                <> [ "画面 " <> sid <> " 改写的“" <> clip 24 t <> "”成了问句：直接说出来" | (sid, j, t) <- edit.rewrites, T.any (== '？') t, Just l <- [originalLine sid j], not (T.any (== '？') l.text) ]
                <> [ "hook " <> p | Just h <- [edit.hook], p <- patternProblems h ]
                <> [ "冷开场要 2 到 6 句" | length edit.coldOpen < 2 || length edit.coldOpen > 6 ]
                <> [ "结尾要 3 到 6 句" | length edit.endingLines < 3 || length edit.endingLines > 6 ]
                <> [ "结尾不加新数字：“" <> clip 24 l.lineText <> "”" | l <- edit.endingLines, T.any isDigit l.lineText, null l.lineRefs ]
                <> [ "cold_open_images 里的 " <> i <> " 不是已知的图片编号" | i <- edit.coldImages, not (Map.member i known) ]
                <> [ "cold_open_images 最多 3 张" | length edit.coldImages > 3 ]
                <> [ "ending_images 里的 " <> i <> " 不是已知的图片编号" | i <- edit.endingImages, not (Map.member i known) ]
                <> [ "ending_images 最多 2 张" | length edit.endingImages > 2 ]
                <> [ "hook 有 " <> tshow (T.length h) <> " 字，不超过 14 字" | Just h <- [T.strip <$> edit.hook], T.length h > 14 ]
                <> [ "hook 不要写“开篇”，写一句抓人的钩子" | Just h <- [T.strip <$> edit.hook], h `elem` ["开篇", "冷开场", "开场"] ]
                <> [ "结尾第 " <> tshow j <> " 句的 point 有 " <> tshow (T.length pt) <> " 字，不超过 20 字" | (j, l) <- zip [1 :: Int ..] edit.endingLines, Just pt <- [l.linePoint], T.length pt > 20 ]
                <> [ "第 " <> tshow k <> " 部分不存在" | (k, _) <- edit.chapterLines, k < 1 || k > length outline.parts ]
                <> [ "第 " <> tshow k <> " 部分的章节导语有 " <> tshow n <> " 字，不超过 " <> tshow (stepChars cfg) <> " 字（章节卡只有一步，长了画面就不动）" | (k, ls) <- edit.chapterLines, let n = sum (map T.length ls), n > stepChars cfg ]
        if not (null structural)
          then pure (Left structural)
          else do
            checked <- checkScenes desk.studio (pacingLimit cfg.maxSceneSeconds) False newScenes
            -- 全片时长取 zz 对整部分镜的估计（含停顿与最短时长）；估计不了时按字数粗算。
            ms <- readIORef desk.materials
            let board = withAssets known (assemble env (T.pack (show desk.studio.day)) outline edited ms)
            whole <- validateBoard desk.studio board
            let partSeconds = sum [estimate l.text | (_, _, scenes) <- edited.bodies, s <- scenes, s.sceneId `notElem` map (.sceneId) newScenes, l <- s.sentences]
                total = fromMaybe (partSeconds + sceneSeconds checked newScenes + 16) whole.estimated
                target = plannedSeconds cfg
                -- 与先后有关的质量提示（重复用图、同一模板连用）：只交了新画面时前后不是成片里的样子（几张章节卡
                -- 连在一起，冷开场与结尾隔着整部片子），按整部分镜的提示算。
                partial = [hintLine h | h <- checked.returnedLint, h.code `elem` positionalHints]
                templates = Map.fromList [(s.sceneId, s.template) | s <- board.scenes]
                positional = nub [hintLine h | h <- whole.hints, h.code `elem` positionalHints, h.sceneId `elem` map (.sceneId) newScenes, returnedHint templates h]
                -- 同一张图全片最多用两次：冷开场与结尾选了片中已经用过的图时，只有整部分镜看得出来。
                overused = [p <> "：冷开场与结尾换一张，只从列出的可用的图里选" | p <- whole.problems, "最多用两次" `T.isInfixOf` p]
                problems =
                  filter (`notElem` partial) checked.problems
                    <> overused
                    <> positional
                    <> [ "全片约 " <> tshow (round total :: Int) <> " 秒，目标 " <> tshow (round target :: Int) <> " 秒，误差超过 7%：" <> (if total > target then "多删重复的画面" else "少删一些")
                       | abs (total - target) > 0.07 * target
                       ]
            pure (if null problems then Right total else Left problems)
  cfg = env.config.video.deep
  line text = objectOf [("text", S.Required (stringField text)), ("refs", S.Optional (arrayOf (stringField "材料编号") 0 "出处"))]
  endingLine = objectOf [("text", S.Required (stringField "一句")), ("point", S.Required (stringField "这句的要点，不超过 20 字，上画面")), ("refs", S.Optional (arrayOf (stringField "材料编号") 0 "出处"))]
  schema =
    objectOf
      [ ("cold_open", S.Required (arrayOf (line "一句") 2 "冷开场，2 到 6 句"))
      , ("hook", S.Required (stringField "冷开场字幕条上的钩子句，不超过 14 字"))
      , ("cold_open_images", S.Optional (arrayOf (stringField "图片编号") 0 "冷开场的图，1 到 3 张，按句分步换图"))
      , ("chapters", S.Required (arrayOf (objectOf [("part", S.Required (intField "第几部分" 1 6)), ("lines", S.Required (arrayOf (stringField "一句") 1 ("章节导语，1 到 2 句，合计不超过 " <> tshow (stepChars cfg) <> " 字")))]) 1 "各部分的章节导语"))
      , ("ending", S.Required (arrayOf endingLine 3 "结尾，3 到 6 句，每句带要点"))
      , ("ending_images", S.Optional (arrayOf (stringField "图片编号") 0 "结尾开头几句配的图，1 到 2 张"))
      , ("delete", S.Optional (arrayOf (stringField "画面编号") 0 "删去的画面"))
      , ("rewrites", S.Optional (arrayOf (objectOf [("scene", S.Required (stringField "画面编号")), ("line", S.Required (intField "第几句" 1 20)), ("text", S.Required (stringField "改后的整句"))]) 0 "改写"))
      ]
  estimate t = fromIntegral (T.length t) / 3.6

-- | 统稿的退路：冷开场读提要的前两句，结尾读提要的最后一句，章节导语读问题。
fallbackEdit :: Feature -> Outline -> Edit
fallbackEdit feature outline =
  Edit
    { coldOpen = [LineInput{lineText = s, lineVoice = Nothing, lineStep = Nothing, lineRefs = ["F1"], linePoint = Nothing} | s <- take 2 summary]
    , hook = Nothing
    , coldImages = ["img-F1" | isJust feature.image]
    , chapterLines = [(k, ["接下来说" <> p.title <> "。"]) | (k, p) <- zip [1 ..] outline.parts]
    , endingLines = [LineInput{lineText = s, lineVoice = Nothing, lineStep = Nothing, lineRefs = ["F1"], linePoint = Nothing} | s <- lastN 2 summary]
    , endingImages = []
    , deletes = []
    , rewrites = []
    }
 where
  summary = sentencesOf feature.summary
  lastN n xs = drop (length xs - n) xs

{- | 统稿用到成片上：冷开场、章节卡（带导语）、删去与改写、结尾。@chars@ 是一步的字数上限。

冷开场与结尾都按字数分组。有图时前几组是一个照片画面，每组一步、每步一张图（有几张图就配几组，
最多 3 组；图不轮回，免得一分钟内重复），冷开场的字幕条写钩子句，结尾的写第一句的要点；
其余每组一张文字卡，画面上是这几句的要点，各张不同。冷开场没有图时第一张文字卡写钩子句。
-}
applyEdit :: Int -> Text -> Edit -> [(Int, PartPlan, [Scene])] -> Edited
applyEdit chars filmTitle edit written =
  Edited
    { opening =
        [scene "cold" "story" (storyData (take (length coldShown) edit.coldImages) hookText) (steppedLines coldShown) | not (null coldShown)]
          <> [ scene ("cold" <> suffix k) "anchor" (object ["section" .= ("开篇" :: Text), "text" .= (if k == 1 then fitText 60 hookText else pointsOf group)]) (map lineOf group)
             | (k, group) <- zip [(if null coldShown then 1 else 2) :: Int ..] coldRest
             ]
    , chapterCards =
        [ scene ("ch" <> tshow k) "chapter" (object ["number" .= k, "total" .= length written, "title" .= plan.title, "question" .= plan.question]) [narrated t | t <- fromMaybe ["接下来说" <> plan.title <> "。"] (lookup k edit.chapterLines)]
        | (k, plan, _) <- written
        ]
    , bodies =
        [ (k, plan, [rewrite s | s <- scenes, s.sceneId `notElem` edit.deletes])
        | (k, plan, scenes) <- written
        ]
    , closing =
        [ scene "ending" "story" (storyData (take (length pictured) edit.endingImages) (fitText 14 (pointsOf (take 1 (concat pictured))))) (steppedLines pictured)
        | not (null pictured)
        ]
          <> [ scene ("ending" <> suffix k) "anchor" (object ["section" .= ("结语" :: Text), "text" .= pointsOf group]) (map lineOf group)
             | (k, group) <- zip [(if null pictured then 1 else 2) :: Int ..] plain
             ]
    }
 where
  -- 冷开场与结尾按字数分成几个画面，第一个画面的编号不带后缀，章节从它开始。
  suffix k = if k == 1 then "" else "-" <> tshow k
  hookText = maybe (fitText 14 filmTitle) (fitText 14 . T.strip) (mfilter (not . T.null . T.strip) edit.hook)
  (coldShown, coldRest) = splitAt (min 3 (length edit.coldImages)) (inputsInto chars edit.coldOpen)
  (pictured, plain) = splitAt (min 3 (length edit.endingImages)) (inputsInto chars edit.endingLines)
  -- 照片画面的数据：每步一张图，步数不超过图的张数（见上面的 splitAt）。
  storyData images title = case images of
    first : rest -> object (["title" .= title, "image" .= first] <> ["images" .= [object ["image" .= i] | i <- rest] | not (null rest)])
    [] -> object ["title" .= title]
  steppedLines groups = concat (zipWith (\j g -> map (stepped j . lineOf) g) [1 ..] groups)
  stepped j l = Line{voice = l.voice, text = l.text, step = j, refs = l.refs, pause = l.pause}
  -- 一组句子的要点：统稿写了 point 的用 point，没写的取句子本身，截到 60 字。
  pointsOf group = fitText 60 (T.intercalate "；" [maybe (T.dropWhileEnd (`elem` ("。！？" :: String)) (T.strip l.lineText)) T.strip l.linePoint | l <- group])
  lineOf l = Line{voice = fromMaybe "narrator" l.lineVoice, text = T.strip l.lineText, step = 1, refs = l.lineRefs, pause = Nothing}
  narrated t = Line{voice = "narrator", text = t, step = 1, refs = [], pause = Nothing}
  rewrite s = case [(j, t) | (sid, j, t) <- edit.rewrites, sid == s.sceneId] of
    [] -> s
    changes -> replaceLines s [(j, t) | (j, t) <- changes]

replaceLines :: Scene -> [(Int, Text)] -> Scene
replaceLines s changes =
  scene s.sceneId s.template s.payload [maybe l (\t -> Line{voice = l.voice, text = T.strip t, step = l.step, refs = l.refs, pause = l.pause}) (lookup j changes) | (j, l) <- zip [1 ..] s.sentences]
    `like` s

--------------------------------------------------------------------------------
-- 核查
--------------------------------------------------------------------------------

data Verdict = Verdict
  { key :: Text
  , verdict :: Text
  , text :: Maybe Text
  , reason :: Text
  }

instance FromJSON Verdict where
  parseJSON = withObject "Verdict" \o -> Verdict <$> o .: "line" <*> o .: "verdict" <*> o .:? "text" <*> o .:? "reason" .!= ""

instance ToJSON Verdict where
  toJSON v = object ["line" .= v.key, "verdict" .= v.verdict, "text" .= v.text, "reason" .= v.reason]

-- | 待核查的一句：编号（画面#句号）、原句、出处与原文里最相关的几段。
data Claim = Claim
  { key :: Text
  , sentence :: Text
  , whole :: Text
  -- ^ 这一行所在的整句（一句话可以在逗号处分成几行）。
  , refs :: [Text]
  , passages :: [(Text, Text)]
  , doubt :: Maybe Text
  }

{- | 逐句核查：含数字的句子、引语、存疑的句子，以及冷开场与结尾。每批 25 句，并行。
-}
runFactCheck :: Env -> Desk -> Edited -> [Doubt] -> IO ([Verdict], [StepReport])
runFactCheck env desk edited doubts = do
  texts <- readIORef desk.studio.sources
  let scenes = edited.opening <> concat [s | (_, _, s) <- edited.bodies] <> edited.closing
      claims =
        [ Claim{key, sentence = l.text, whole = T.concat [x.text | (i, x) <- zip [1 ..] s.sentences, i `elem` together s j], refs = l.refs, passages = relevantPassages texts l.refs l.text, doubt = lookup (s.sceneId, l.text) doubtIndex}
        | s <- scenes
        , (j, l) <- zip [1 :: Int ..] s.sentences
        , let key = s.sceneId <> "#" <> tshow j
        , T.any isDigit l.text || l.voice == "quote" || isJust (lookup (s.sceneId, l.text) doubtIndex) || any (`T.isPrefixOf` s.sceneId) ["cold", "ending"] || hasNames l.text
        ]
      batches = chunksOf 25 claims
  results <- mapConcurrently (uncurry (checkBatch env desk)) (zip [1 :: Int ..] batches)
  pure (concatMap fst results, map snd results)
 where
  doubtIndex = [((d.sceneId, d.text), d.reason) | d <- doubts]
  -- 带书名号、引号或“说”“表示”的句子多半有人名或引语。
  hasNames t = any (`T.isInfixOf` t) ["“", "说", "表示", "认为", "指出", "宣布"]

checkBatch :: Env -> Desk -> Int -> [Claim] -> IO ([Verdict], StepReport)
checkBatch env desk k claims = do
  (run, problems) <-
    agent env label checkSystem (checkPrompt claims) "你还没有调用 submit_verdicts。请现在逐句给出结论，调用 submit_verdicts 交稿。" \slot ->
      pure [viewMaterialTool desk, compiled (verdictTool claims slot)]
  let verdicts = fromMaybe [] run.value
      changed = length [v | v <- verdicts, v.verdict /= "keep"]
      summary = case run.value of
        Just _ -> label <> "：" <> tshow (length claims) <> " 句，删改 " <> tshow changed <> " 句，" <> run.modelName <> "。"
        Nothing -> label <> "：未能交稿，这一批不改（存疑的句子照播）。"
  pure (verdicts, stepReport ("video.deep.check" <> tshow k) summary run problems (toJSON verdicts))
 where
  label = "深度·核查" <> tshow k

checkSystem :: Text
checkSystem =
  T.unlines
    [ "你是幻想乡新闻社《東亞視界》视频部的核查编辑。下面是专题片解说词里需要核对的句子，每句附有它注明的出处，以及程序从材料原文里找出的最相关的几段。"
    , "逐句判断原文是否支持这句话：数字、日期、人名、职务、引语、因果与先后是否一致；没有原文支持的推断与夸大也算不支持。"
    , "· keep：原文支持；"
    , "· rewrite：大体有据但有出入，text 写改正后的整句（只用原文里有的事实与数字，保持口语，不比原句长，不用冒号、破折号，原句以逗号结尾的仍以逗号结尾）；"
    , "· delete：原文不支持且无法改正。以逗号结尾的是半句，附有整句；删掉其中一半，整句都会删掉，能改正的尽量 rewrite。"
    , "给出的段落是程序按字面从材料里检索的，可能漏掉原文的其他部分，尤其是外文材料（日文、韩文、英文等）与中文句子字面不同，往往检索不准。段落里找不到依据时，先用 view_material 看注明的出处的全文再下结论；看过全文仍找不到依据才 delete。常识性的背景交代（例如首都、国名）可以保留。注明“存疑”的句子是程序比对数字时没有找到相符原文的，重点核对。reason 写一句理由。"
    , "最后调用一次 submit_verdicts，每句都要给结论。"
    ]

checkPrompt :: [Claim] -> Text
checkPrompt claims =
  T.unlines $
    concat
      [ [ "## " <> c.key <> "：" <> c.sentence <> (if c.whole == c.sentence then "" else "（整句：" <> c.whole <> "）")
        , "出处：" <> (if null c.refs then "没有注明" else T.intercalate "、" c.refs) <> maybe "" ("；存疑：" <>) c.doubt
        ]
          <> ["> [" <> source <> "] " <> passage | (source, passage) <- c.passages]
          <> [""]
      | c <- claims
      ]

verdictTool :: [Claim] -> IORef (Maybe [Verdict]) -> LT.AgentTool VerdictList
verdictTool claims slot =
  L.agentTool
    "submit_verdicts"
    "提交逐句的核查结论。"
    (L.jsonParams schema)
    \_ (VerdictList verdicts) _ _ -> do
      let keys = [c.key | c <- claims]
          problems =
            [ "没有给 " <> key <> " 下结论" | key <- keys, key `notElem` map (.key) verdicts ]
              <> [ v.key <> " 不在这一批里" | v <- verdicts, v.key `notElem` keys ]
              <> [ v.key <> " 是 rewrite，要写改后的整句" | v <- verdicts, v.verdict == "rewrite", maybe True (T.null . T.strip) v.text ]
              <> [ v.key <> " 的改写加入了原文段落里没有的数字：" <> T.intercalate "、" extra
                 | v <- verdicts
                 , v.verdict == "rewrite"
                 , Just t <- [v.text]
                 , Just c <- [listToMaybe [c | c <- claims, c.key == v.key]]
                 , let allowed = numbersIn c.sentence <> concatMap (numbersIn . snd) c.passages
                       extra = [d | d <- numbersIn t, d `notElem` allowed]
                 , not (null extra)
                 ]
              <> [ v.key <> " 的改写" <> p | v <- verdicts, v.verdict == "rewrite", Just t <- [v.text], p <- markProblems t <> patternProblems t ]
              -- 改长了，画面的那一步就可能超过时长上限，出片前整个画面会被去掉。
              <> [ v.key <> " 的改写有 " <> tshow (T.length t) <> " 字，原句 " <> tshow (T.length c.sentence) <> " 字：改写不能比原句长，删掉没有依据的部分即可"
                 | v <- verdicts
                 , v.verdict == "rewrite"
                 , Just t <- [T.strip <$> v.text]
                 , Just c <- [listToMaybe [c | c <- claims, c.key == v.key]]
                 , T.length t > T.length c.sentence + 3
                 ]
      case problems of
        [] -> do
          writeIORef slot (Just verdicts)
          pure (stopResult "已收到核查结论。")
        _ -> pure (problemsResult problems)
 where
  schema =
    objectOf
      [ ( "verdicts"
        , S.Required
            ( arrayOf
                ( objectOf
                    [ ("line", S.Required (stringField "句子编号，例如 p2-3#1"))
                    , ("verdict", S.Required (choice ["keep", "rewrite", "delete"] "结论"))
                    , ("text", S.Optional (stringField "rewrite 时改后的整句"))
                    , ("reason", S.Required (stringField "一句理由"))
                    ]
                )
                1
                "逐句的结论"
            )
        )
      ]

newtype VerdictList = VerdictList [Verdict]

instance FromJSON VerdictList where
  parseJSON = withObject "VerdictList" \o -> VerdictList <$> o .: "verdicts"

-- | 核查结论用到成片上：改写的换句，删去的去掉；画面没有句子了就整个去掉，步号重新排。
applyVerdicts :: [Verdict] -> Edited -> Edited
applyVerdicts verdicts edited =
  Edited
    { opening = mapMaybe fix edited.opening
    , chapterCards = edited.chapterCards
    , bodies = [(k, plan, mapMaybe fix scenes) | (k, plan, scenes) <- edited.bodies]
    , closing = mapMaybe fix edited.closing
    }
 where
  decided = Map.fromList [(v.key, v) | v <- verdicts]
  fix s =
    let kept =
          [ if any (dropped s) (together s j) then Nothing else maybe (Just l) (decide l) (verdictOf s j)
          | (j, l) <- zip [1 :: Int ..] s.sentences
          ]
        remaining = [l | Just l <- kept]
     in if null remaining then Nothing else Just (renumber s remaining)
  verdictOf s j = Map.lookup (s.sceneId <> "#" <> tshow j) decided
  dropped s j = maybe False ((== "delete") . (.verdict)) (verdictOf s j)
  decide l v = case v.verdict of
    "delete" -> Nothing
    "rewrite" | Just t <- v.text -> Just Line{voice = l.voice, text = sameEnding l.text (T.strip t), step = l.step, refs = l.refs, pause = l.pause}
    _ -> Just l

-- | 与第 @j@ 行同属一句话的几行（从 1 数）：前一行没有用句号收住的，后一行接着它。
together :: Scene -> Int -> [Int]
together s j = headOr [j] [g | g <- groups, j `elem` g]
 where
  groups = go (zip [1 ..] s.sentences)
  go [] = []
  go xs =
    let (open, rest) = break (closed . snd) xs
     in map fst (open <> take 1 rest) : go (drop 1 rest)
  closed l = l.voice == "quote" || maybe False ((`elem` ("。！？”" :: String)) . snd) (T.unsnoc (T.strip l.text))

-- | 改写的半句仍以逗号结尾，整句仍以句号结尾。
sameEnding :: Text -> Text -> Text
sameEnding old new
  | "，" `T.isSuffixOf` old = T.dropWhileEnd (`elem` ("，。" :: String)) new <> "，"
  | "，" `T.isSuffixOf` new = T.dropEnd 1 new <> "。"
  | otherwise = new

-- | 删句以后，步号排成从 1 起连续的。
renumber :: Scene -> [Line] -> Scene
renumber s remaining = (scene s.sceneId s.template s.payload renumbered) `like` s
 where
  stepsUsed = Set.toAscList (Set.fromList (map (.step) remaining))
  newStep old = maybe 1 (+ 1) (lookup old (zip stepsUsed [0 ..]))
  renumbered = [Line{voice = l.voice, text = l.text, step = newStep l.step, refs = l.refs, pause = l.pause} | l <- remaining]

{- | 从材料原文里找与一句话最相关的几段：按句子切成约 200 字的段，按汉字二元组的重合与数字的相符打分。
注明了出处的，取出处里最相关的两段，再加其他材料里最相关的一段。
-}
relevantPassages :: Map.Map Text Text -> [Text] -> Text -> [(Text, Text)]
relevantPassages texts refs sentence
  | null cited = map snd (take 3 (ranked (Map.toList texts)))
  | otherwise = map snd (take 2 (ranked cited) <> take 1 (ranked others))
 where
  cited = [(r, t) | r <- refs, Just t <- [Map.lookup r texts]]
  others = [(r, t) | (r, t) <- Map.toList texts, r `notElem` refs]
  wanted = bigrams sentence
  digits = numbersIn sentence
  ranked pool =
    sortOn (Down . fst) [(score p, (source, p)) | (source, t) <- pool, p <- chunks t]
  score p = Set.size (Set.intersection wanted (bigrams p)) + 4 * length [d | d <- digits, d `T.isInfixOf` p]
  chunks t = map (T.take 320 . T.concat) (groupBy 200 (concatMap sentencesOf (T.lines t)))

bigrams :: Text -> Set.Set Text
bigrams t = Set.fromList [T.pack [a, b] | (a, b) <- zip cs (drop 1 cs)]
 where
  cs = filter (\c -> not (isSpace c) && c `notElem` ("，。、；：！？“”‘’（）《》" :: String)) (T.unpack t)

--------------------------------------------------------------------------------
-- 拼片
--------------------------------------------------------------------------------

assemble :: Env -> Text -> Outline -> Edited -> [Material] -> Storyboard
assemble env day outline edited materials =
  let cfg = env.config.video.deep
      body = concat [card : scenes | (card, (_, _, scenes)) <- zip edited.chapterCards edited.bodies]
      allScenes = edited.opening <> body <> edited.closing
      used = nub [r | s <- allScenes, l <- s.sentences, r <- l.refs]
      cited = take 14 [m | r <- used, m <- materials, m.materialId == r]
      spoken t = Line{voice = "narrator", text = t, step = 1, refs = [], pause = Nothing}
      opening =
        scene "opening" "opening" (object ["program" .= cfg.program, "subtitle" .= clip 24 outline.filmTitle]) [spoken ("这里是東亞視界" <> cfg.program <> "。本节目由人工智能生成。")]
      sourcesCard =
        setMinSeconds 6 $
          scene
            "sources"
            "sources"
            (object ["entries" .= [object ["media" .= clip 16 (if m.media `elem` ["本报稿件", "本报深度报道"] then "東亞視界" else m.media), "title" .= clip 40 m.title] | m <- cited]])
            [spoken "本期节目参考的主要资料列在屏幕上。"]
      outro =
        scene
          "outro"
          "outro"
          (object ["text" .= ("感谢收看" :: Text), "notes" .= outroNotes])
          [spoken ("以上就是本期" <> cfg.program <> "。本节目由人工智能生成，感谢收看。")]
   in Storyboard
      { boardId = "deep"
      , title = "東亞視界 · " <> cfg.program <> " · " <> outline.filmTitle
      , date = day
      , program = cfg.program
      , target = cfg.targetMinutes * 60
      , tolerance = cfg.tolerance
      , adjustSpeed = True
      , maxScene = boardLimit cfg.maxSceneSeconds
      , chapters =
          [("开篇", "opening")]
            <> [(p.title, c.sceneId) | (c, (_, p, _)) <- zip edited.chapterCards edited.bodies]
            <> [("结语", "ending")]
      , assets = Map.empty
      , scenes = [opening] <> edited.opening <> body <> edited.closing <> [sourcesCard | not (null cited)] <> [outro]
      }

--------------------------------------------------------------------------------
-- 工具
--------------------------------------------------------------------------------

data ViewParams = ViewParams Text Int

instance FromJSON ViewParams where
  parseJSON = withObject "ViewParams" \o -> ViewParams <$> o .: "id" <*> o .:? "offset" .!= 0

-- | 把说明要点（来源数、核查删改、所用模型）写进片尾。
withCredits :: [Text] -> Storyboard -> Storyboard
withCredits credits sb = withScenes (map add sb.scenes) sb
 where
  add s
    | s.sceneId == "outro" = (scene s.sceneId s.template (object ["text" .= ("感谢收看" :: Text), "notes" .= credits]) s.sentences) `like` s
    | otherwise = s

-- | 配音、音乐与图片的说明由真真接在后面。
outroNotes :: [Text]
outroNotes = ["资料来自各方公开报道与本报深度报道"]

-- | 看一份材料的全文，一次最多 6000 字。
viewMaterialTool :: Desk -> LT.SomeTool
viewMaterialTool desk =
  compiled $
    L.agentTool
      "view_material"
      "看材料表里一份材料的全文，一次最多 6000 字；长的材料用 offset 往后看。"
      (L.jsonParams (objectOf [("id", S.Required (stringField "材料编号，例如 M03、A05、F1")), ("offset", S.Optional (intField "从第几个字开始（从 0 数）" 0 1000000))]))
      \_ (ViewParams key offset) _ _ -> do
        texts <- readIORef desk.studio.sources
        pure case Map.lookup key texts of
          Nothing -> LT.errorToolResult ("没有这个材料编号：" <> key)
          Just text ->
            let part = T.take 6000 (T.drop offset text)
             in textResult ("[" <> key <> "] 共 " <> tshow (T.length text) <> " 字，从第 " <> tshow offset <> " 字起：\n\n" <> part <> (if offset + 6000 < T.length text then "\n\n（未完，offset 写 " <> tshow (offset + 6000) <> " 接着看）" else ""))

newtype UrlParams = UrlParams Text

instance FromJSON UrlParams where
  parseJSON = withObject "UrlParams" \o -> UrlParams <$> o .: "url"

-- | 细读网页，读到的登记为材料（返回材料编号）。已经登记过的地址不算次数。
readPageTool :: Env -> Desk -> Research -> LT.SomeTool
readPageTool env desk research =
  compiled $
    L.agentTool
      "read_page"
      "细读一个网页的正文（检索结果里的新闻、维基百科条目、材料表里未读的引用），读到的登记为新材料，返回材料编号。每次运行有次数上限。"
      (L.jsonParams (objectOf [("url", S.Required (stringField "网页地址"))]))
      \_ (UrlParams address) _ _ -> do
        known <- Map.lookup address <$> readIORef desk.byUrl
        case known of
          Just key -> do
            texts <- readIORef desk.studio.sources
            pure (textResult ("这个网页已经是材料 " <> key <> "：\n\n" <> T.take 8000 (Map.findWithDefault "" key texts)))
          Nothing
            | excluded env address -> pure (LT.errorToolResult "这个网站不在本报采信的范围内，请换一个来源。")
            | otherwise -> do
                left <- atomicModifyIORef' research.readsLeft \n -> (n - 1, n)
                if left <= 0
                  then pure (LT.errorToolResult "细读的次数已经用完，用已有的材料写。")
                  else do
                    modifyIORef' research.trail (("细读：" <> address) :)
                    result <- case wikipediaPage address of
                      Just (lang, title) -> do
                        fetched <- readWikipedia env.http 12000 lang title
                        let withTitle = (("标题：" <> title <> "\n\n") <>) <$> fetched
                        either (const (pure ())) (storeText desk.reader address) withTitle
                        pure withTitle
                      Nothing -> readArticle desk.reader address
                    case result of
                      Left problem -> pure (LT.errorToolResult ("读取失败：" <> problem <> "。换一个网页读。"))
                      Right text -> do
                        seen <- readIORef research.seen
                        let items = [i | i <- env.collection.items <> env.collection.outerRest, i.url == address]
                            pending = [c | c <- desk.unread, c.url == address]
                            (media, title) = case (wikipediaPage address, pending, items, Map.lookup address seen) of
                              (Just (_, t), _, _, _) -> ("维基百科", t)
                              (_, c : _, _, _) -> (c.media, c.title)
                              (_, _, i : _, _) -> (i.sourceName, i.title)
                              (_, _, _, Just (m, t)) -> (m, t)
                              _ -> (hostOf address, T.take 60 (fromMaybe "" (listToMaybe (T.lines text))))
                        full <- maybe (pure Nothing) (`storedText` address) env.researchDir
                        key <- register desk media title (Just address) "" (fromMaybe text full)
                        pure (textResult ("已登记为材料 " <> key <> "（" <> media <> "｜" <> title <> "）：\n\n" <> text))

--------------------------------------------------------------------------------
-- 辅助
--------------------------------------------------------------------------------

-- | 句中的数字（连续的阿拉伯数字，含小数点）。
numbersIn :: Text -> [Text]
numbersIn t = nub (filter (T.any isDigit) (T.split (\c -> not (isDigit c || c == '.')) t))

sentencesOf :: Text -> [Text]
sentencesOf t = filter (not . T.null) (map T.strip (go t))
 where
  go s
    | T.null s = []
    | otherwise =
        let (before, after) = T.break (`elem` ("。！？" :: String)) s
         in (before <> T.take 1 after) : go (T.drop 1 after)

-- | 把统稿的句子按字数分组，每组不超过 @n@ 字（一句超过的单独成组）。
inputsInto :: Int -> [LineInput] -> [[LineInput]]
inputsInto n = foldr add []
 where
  add l [] = [[l]]
  add l (g : gs)
    | sum (map (T.length . (.lineText)) (l : g)) <= n = (l : g) : gs
    | otherwise = [l] : g : gs

-- | 把句子按字数分组，每组不超过 @n@ 字（一句超过的单独成组）。
groupBy :: Int -> [Text] -> [[Text]]
groupBy n = foldr add []
 where
  add s [] = [[s]]
  add s (g : gs)
    | T.length (T.concat (s : g)) <= n = (s : g) : gs
    | otherwise = [s] : g : gs

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = take n xs : chunksOf n (drop n xs)

headOr :: a -> [a] -> a
headOr fallback = \case
  x : _ -> x
  [] -> fallback

