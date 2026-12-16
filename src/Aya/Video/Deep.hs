{- | 深度报告（需求 J3、A4～A8）：约二十分钟，把当期的深度报道做成一部解释性的专题片。

1. 材料表（A4）：深度报道本身（F1）、它引用与细读过的网页（研究目录里的全文，M01…）、
   相关稿件（A05…）。没有全文的引用列为“未读”，智能体可以细读后补进材料表。
2. 总编导（A5）定提纲：片名、冷开场、4～6 个部分（标题、问题、类型、要点、材料、秒数、画面）。
   观众多是中国大陆的观众，对别国的政体、政党、选举制度与近现代史未必了解，
   提纲至少要有一个“背景”部分，合计不少于各部分时长的四分之一。
3. 章节撰稿（A6）并行写各部分的镜头：逐句配音带出处，画面用图片、数字卡、图表、大事记、
   引语与各方说法。程序逐句查播音稿与句中数字；数字对不上原文的句子记为存疑，交给核查。
4. 统稿（A7）写冷开场、各部分的章节导语与结尾，删去重复，改顺衔接，不加新数字。
5. 核查（A8）逐句对照原文段落（程序从材料里检索出最相关的几段）：保留、删去或改写。
-}
module Aya.Video.Deep (makeDeep) where

import Aya.Article (Reader, readArticle, storeText, storedText)
import Aya.Collect (Collection (..))
import Aya.Config (Config (..), DeepConfig (..), VideoConfig (..))
import Aya.Edition
import Aya.Runtime
import Aya.Search (hostOf, readWikipedia, wikipediaPage)
import Aya.Steps.Common (articleIndex, articleText)
import Aya.Steps.Research (Research (..), excluded, newResearch, searchTools)
import Aya.Types (Item (..))
import Aya.Video.Shots
import Control.Concurrent.Async (forConcurrently, mapConcurrently)
import Control.Monad (forM, forM_)
import Data.Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isDigit, isSpace)
import Data.Foldable (toList)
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
    (outline, outlineReport) <- runOutline env desk feature
    let images = assignImages edition feature outline
    parts <- forConcurrently (zip [1 ..] outline.parts) \(k, plan) -> runPart env desk feature outline images k plan
    let written = [(k, plan, scenes) | ((scenes, _, _), (k, plan)) <- zip parts (zip [1 :: Int ..] outline.parts)]
        doubts = concat [d | (_, d, _) <- parts]
    (edit, editReport) <- runEdit env desk feature outline written
    let edited = applyEdit outline.filmTitle edit written
    (verdicts, checkReports) <-
      if cfg.factCheck then runFactCheck env desk edited doubts else pure ([], [])
    let checked = applyVerdicts verdicts edited
    materials <- readIORef desk.materials
    let changed = length [v | v <- verdicts, v.verdict /= "keep"]
        credits =
          [ "参考资料 " <> tshow (length materials) <> " 份" <> (if cfg.factCheck then "；核查 " <> tshow (length verdicts) <> " 句，删改 " <> tshow changed <> " 句" else "")
          , modelCredit ([outlineReport] <> [r | (_, _, r) <- parts] <> [editReport])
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

instance ToJSON PartPlan where
  toJSON p = object ["title" .= p.title, "question" .= p.question, "kind" .= p.kind, "brief" .= p.brief, "materials" .= p.sources, "seconds" .= p.seconds, "visuals" .= p.visuals]

data Outline = Outline
  { filmTitle :: Text
  , coldOpen :: Text
  , parts :: [PartPlan]
  , ending :: Text
  }

instance FromJSON Outline where
  parseJSON = withObject "Outline" \o ->
    Outline <$> o .: "title" <*> o .: "cold_open" <*> o .: "parts" <*> o .: "ending"

instance ToJSON Outline where
  toJSON o = object ["title" .= o.filmTitle, "cold_open" .= o.coldOpen, "parts" .= o.parts, "ending" .= o.ending]

partKinds :: [Text]
partKinds = ["由头", "背景", "各方", "影响", "前景", "其他"]

visualKinds :: [Text]
visualKinds = ["story", "figures", "chart", "timeline", "quote", "voices", "anchor"]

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
    , "观众：多是中国大陆的观众，关心东北亚、东南亚与中亚，但对别国的政体、政党、选举制度、近现代史与社会结构未必了解。比如讲马来西亚的政局，观众可能不知道马来西亚有哪些主要政党、各自代表谁、选举怎样进行、执政联盟怎样分合。所以："
    , "· 至少要有一个 kind 为“背景”的部分，专门讲历史沿革与制度背景（政体与选举制度、主要政党或势力的来历与主张、关键人物的履历、问题是怎样一步步形成的、过去几十年的转折），“背景”部分合计不少于各部分总时长的四分之一；"
    , "· 背景要服务于理解今天的新闻：讲到今天这件事为什么会发生、各方为什么这样做为止，不写成百科全书；"
    , "· 其他部分第一次提到的政党、机构、制度、人物，也要交代一两句。"
    , ""
    , "各部分的类型（kind）：由头（新闻本身与它为什么重要）、背景（历史沿革与制度背景）、各方（各方立场与利益）、影响（对本地区、对中国、对普通人的影响）、前景、其他。一般按由头、背景、各方、影响、前景的顺序，可以合并或调整。"
    , ""
    , "提纲的要求："
    , "1. title 是片名，不超过 24 字；每部分的 title 不超过 14 字，question 是这一部分回答的问题，不超过 30 字。"
    , "2. 每部分的 brief 写清楚要讲哪些事实、用哪些材料，避免各部分重复。"
    , "3. 每部分至少指定两份材料（materials 写材料编号）。材料不够时先用 search_news、search_wikipedia 检索、用 read_page 细读，读到的网页会登记为新材料；尤其是背景部分，可以多读维基百科的相关条目（政党、选举、历史事件、人物）。"
    , "4. 画面（visuals）：至少一个部分有大事记（timeline），至少一个部分有图表或数字卡（chart、figures，要有可靠的数据）；能找到图片的用 story，有分量的原话用 quote，各方说法用 voices。"
    , "5. 各部分秒数合计约 " <> tshow (round (cfg.targetMinutes * 60 - fixedSeconds 5) :: Int) <> " 秒（全片 " <> tshow (round (cfg.targetMinutes * 60) :: Int) <> " 秒，减去片头、冷开场、章节卡、结尾等约 " <> tshow (round (fixedSeconds 5) :: Int) <> " 秒），每部分 120 到 360 秒。"
    , "6. cold_open 写冷开场用什么事实开场；ending 写结尾落在哪里（不加新事实）。"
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
      , ("cold_open", S.Required (stringField "冷开场用什么事实开场"))
      , ( "parts"
        , S.Required
            ( arrayOf
                ( objectOf
                    [ ("title", S.Required (stringField "部分标题，不超过 14 字"))
                    , ("question", S.Required (stringField "这一部分回答的问题，不超过 30 字"))
                    , ("kind", S.Required (choice partKinds "类型"))
                    , ("brief", S.Required (stringField "要讲哪些事实、用哪些材料"))
                    , ("materials", S.Required (arrayOf (stringField "材料编号") 2 "用到的材料"))
                    , ("seconds", S.Required (S.num S.defaultNumberOptions{S.numberAnnotations = annotated "秒数"}))
                    , ("visuals", S.Optional (arrayOf (choice visualKinds "画面模板") 0 "打算用的画面"))
                    ]
                )
                4
                "各部分，按先后"
            )
        )
      , ("ending", S.Required (stringField "结尾落在哪里"))
      ]

outlineProblems :: Env -> Map.Map Text Text -> Outline -> [Text]
outlineProblems env texts o =
  [ "片名有 " <> tshow (T.length o.filmTitle) <> " 字，不超过 24 字" | T.length o.filmTitle > 24 ]
    <> [ "要有 4 到 6 个部分" | n < 4 || n > 6 ]
    <> concat
      [ [ "第 " <> tshow k <> " 部分的标题“" <> p.title <> "”超过 14 字" | T.length p.title > 14 ]
          <> [ "第 " <> tshow k <> " 部分的问题超过 30 字" | T.length p.question > 30 ]
          <> [ "第 " <> tshow k <> " 部分的材料 " <> m <> " 不在材料表里（未读的引用要先 read_page）" | m <- p.sources, not (Map.member m texts) ]
          <> [ "第 " <> tshow k <> " 部分至少要两份材料" | length (nub p.sources) < 2 ]
          <> [ "第 " <> tshow k <> " 部分 " <> tshow (round p.seconds :: Int) <> " 秒，应在 120 到 360 秒之间" | p.seconds < 120 || p.seconds > 360 ]
      | (k, p) <- zip [1 :: Int ..] o.parts
      ]
    <> [ "至少要有一个“背景”部分，专讲历史沿革与制度背景" | null background ]
    <> [ "“背景”部分合计 " <> tshow (round backgroundSeconds :: Int) <> " 秒，不到各部分总时长的四分之一（" <> tshow (round (total / 4) :: Int) <> " 秒）" | not (null background), backgroundSeconds < total / 4 ]
    <> [ "至少一个部分要有大事记（visuals 里写 timeline）" | "timeline" `notElem` allVisuals ]
    <> [ "至少一个部分要有图表或数字卡（chart 或 figures）" | not (any (`elem` allVisuals) ["chart", "figures"]) ]
    <> [ "各部分共 " <> tshow (round total :: Int) <> " 秒，应在 " <> tshow (round low :: Int) <> " 到 " <> tshow (round high :: Int) <> " 秒之间" | n >= 4, total < low || total > high ]
 where
  cfg = env.config.video.deep
  n = length o.parts
  total = sum (map (.seconds) o.parts)
  budget = cfg.targetMinutes * 60 - fixedSeconds n
  low = budget - 0.05 * cfg.targetMinutes * 60
  high = budget + 0.05 * cfg.targetMinutes * 60
  background = [p | p <- o.parts, p.kind == "背景"]
  backgroundSeconds = sum (map (.seconds) background)
  allVisuals = concatMap (.visuals) o.parts

-- | 提纲的退路：深度报道的各节就是各部分，秒数按字数分配；第二节当作背景。
fallbackOutline :: Env -> Desk -> Feature -> IO Outline
fallbackOutline env desk feature = do
  ms <- readIORef desk.materials
  let chapters = take 6 feature.chapters
      weights = [fromIntegral (max 200 (sum (map T.length c.paragraphs))) | c <- chapters]
      budget = env.config.video.deep.targetMinutes * 60 - fixedSeconds (length chapters)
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
              }
          | (k, c, s) <- zip3 [1 :: Int ..] chapters seconds
          ]
      , ending = "回到议题的前景"
      }

--------------------------------------------------------------------------------
-- 图片的分配
--------------------------------------------------------------------------------

{- | 本报的图片（深度报道与相关稿件的配图）先分给各部分：每张只给一个部分，免得全片用超两次。
深度报道的配图留给冷开场。
-}
assignImages :: Edition -> Feature -> Outline -> Map.Map Int [(Text, Text)]
assignImages edition feature outline =
  Map.fromListWith (flip (<>)) [(k, [img]) | (k, img) <- zip (cycle [1 .. max 1 (length outline.parts)]) articleImages]
 where
  index = articleIndex edition
  articleImages =
    [ ("img-" <> key, a.headline)
    | key <- feature.related
    , Just (_, a) <- [Map.lookup key index]
    , isJust a.image
    ]

--------------------------------------------------------------------------------
-- 章节撰稿
--------------------------------------------------------------------------------

newtype PartInput = PartInput [ShotInput]

instance FromJSON PartInput where
  parseJSON = withObject "PartInput" \o -> PartInput <$> o .: "shots"

-- | 写一个部分。返回画面、存疑的句子与记录。
runPart :: Env -> Desk -> Feature -> Outline -> Map.Map Int [(Text, Text)] -> Int -> PartPlan -> IO ([Scene], [Doubt], StepReport)
runPart env desk feature outline images k plan = do
  research <- newResearch cfg.searchBudget cfg.readBudget
  imageBudget <- newIORef cfg.imageBudget
  chartBudget <- newIORef cfg.chartBudget
  previewBudget <- newIORef cfg.previewBudget
  texts <- readIORef desk.studio.sources
  ms <- readIORef desk.materials
  let label = "深度·第" <> tshow k <> "部分"
      prompt = partPrompt feature outline ms texts (Map.findWithDefault [] k images) k plan
  (run, problems) <-
    agent env label (partSystem env desk.studio) prompt "你还没有调用 submit_part。请现在写好这一部分，调用 submit_part 交稿。" \slot ->
      pure
        ( [viewMaterialTool desk, readPageTool env desk research]
            <> searchTools env research
            <> [ findImagesTool desk.studio imageBudget
               , makeChartTool desk.studio chartBudget
               , previewTool desk.studio previewBudget
               , checkSpeechTool desk.studio "narrator"
               , compiled (partTool env desk k plan slot)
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
    , "写法："
    , "1. 按后面附的播音稿规范写给耳朵听：短句，一句一个意思，先说结论再说细节。篇幅按分配的秒数写，大约每秒 4 个字，误差不超过 12%。"
    , "2. 事实只能来自材料：数字、日期、人名、引语与原文一致，不编造，拿不准的不写。材料不够时可以检索、细读，读到的网页会登记为新材料。"
    , "3. 每句配音的 refs 写支持这句话的材料编号；含数字、日期、人名、引语的句子必须写。程序会逐句核对句中的数字，核对不上的交给核查，核查不通过的句子会被删掉。"
    , "4. 镜头：有图片时用 story（title 不超过 14 字，image 写图片编号；分 2 到 3 步时第 2、3 步的图写进 images）；关键数字用 figures 数字卡或 chart 图表（make_chart 当场核对出处，通过的才有编号）；时间线用 timeline 大事记；有分量的原话用 quote 引语卡；各方说法对照用 voices；没有合适的图时用 anchor 文字卡（section 写本部分标题，text 写要点）。数字卡、引语卡、大事记与各方说法的 evidence 从材料里逐字摘出含这个事实的一段，对不上原文的会被退回；外语原话译成中文时写 translated: true。"
    , "5. 画面节奏：每个画面每一步的配音不超过 " <> tshow (round cfg.maxSceneSeconds :: Int) <> " 秒，也就是同一步的几句合计不超过约 " <> tshow (floor (cfg.maxSceneSeconds * 3.6) :: Int) <> " 字，超过就分步（timeline、figures、chart 可以逐项出现）或拆成几个镜头。同一张图全片最多用两次。画面要有变化，不要连续用同一个模板超过三次。"
    , "6. 字幕与画面上不写链接；称谓与措辞按写作规范。只写这一部分，不写开场白与结束语，不重复其他部分的内容（统稿会加衔接）。"
    , "7. 拿不准的句子先用 check_speech 查；版式拿不准时用 preview_scene 看文字是否放得下。最后调用一次 submit_part 交稿；没有通过检查时按问题清单逐条改正后重交。"
    , ""
    , "画面模板目录（data 的字段以它为准）："
    , catalogFor studio.catalog visualKinds
    ]
      <> policyLines env.config
      <> ["", studio.guide, "", env.style]
 where
  cfg = env.config.video.deep

partPrompt :: Feature -> Outline -> [Material] -> Map.Map Text Text -> [(Text, Text)] -> Int -> PartPlan -> Text
partPrompt feature outline ms texts images k plan =
  T.unlines $
    [ "片名：《" <> outline.filmTitle <> "》。全片各部分："
    ]
      <> [ (if j == k then "▶ " else "  ") <> tshow j <> ". " <> p.title <> "（" <> p.kind <> "，约 " <> tshow (round p.seconds :: Int) <> " 秒）：" <> p.question <> " —— " <> p.brief
         | (j, p) <- zip [1 :: Int ..] outline.parts
         ]
      <> [ ""
         , "你写第 " <> tshow k <> " 部分“" <> plan.title <> "”（" <> plan.kind <> "），约 " <> tshow (round plan.seconds :: Int) <> " 秒、" <> tshow (round (plan.seconds * 4) :: Int) <> " 字。要回答的问题：" <> plan.question
         , "要点：" <> plan.brief
         , "打算用的画面：" <> (if null plan.visuals then "自定" else T.intercalate "、" plan.visuals)
         , ""
         , "可用的图片：" <> (if null images then "没有现成的图；需要时用 find_images 从材料的原文网页里找。" else T.intercalate "；" [key <> "（" <> clip 30 caption <> "）" | (key, caption) <- images])
         , ""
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

partTool :: Env -> Desk -> Int -> PartPlan -> IORef (Maybe ([Scene], [Doubt])) -> LT.AgentTool PartInput
partTool env desk k plan slot =
  L.agentTool
    "submit_part"
    "提交这一部分的镜头。没有通过检查时会返回问题清单，改正后重新提交。"
    (L.jsonParams (objectOf [("shots", S.Required (arrayOf (shotSchema visualKinds ["narrator", "quote"] True) 1 "镜头，按先后"))]))
    \_ (PartInput shots) _ _ -> do
      let scenes = zipWith (\j shot -> shotScene "narrator" [] ("p" <> tshow k <> "-" <> tshow j) shot) [1 :: Int ..] shots
          unsourced = ["“" <> clip 24 l.text <> "”含数字，要在 refs 里写出处" | s <- scenes, l <- s.sentences, T.any isDigit l.text, null l.refs]
      checked <- checkScenes desk.studio (pacingLimit cfg.maxSceneSeconds) False scenes
      let got = sceneSeconds checked scenes
          problems =
            unsourced
              <> checked.problems
              <> [ "这一部分约 " <> tshow (round got :: Int) <> " 秒，分配的是 " <> tshow (round plan.seconds :: Int) <> " 秒，" <> (if got > plan.seconds then "请删减" else "请补充")
                 | abs (got - plan.seconds) > 0.12 * plan.seconds
                 ]
      case problems of
        [] -> do
          writeIORef slot (Just (scenes, checked.doubts))
          pure (stopResult ("已收到第 " <> tshow k <> " 部分，约 " <> tshow (round got :: Int) <> " 秒。" <> (if null checked.doubts then "" else "有 " <> tshow (length checked.doubts) <> " 句的数字与原文对不上，交给核查。")))
        _ -> pure (problemsResult problems)
 where
  cfg = env.config.video.deep

-- | 一部分没能交稿时：朗读深度报道里相应的一节，按秒数截取，每张文字卡约 70 字。
fallbackPart :: Feature -> Int -> PartPlan -> [Scene]
fallbackPart feature k plan =
  [ scene ("p" <> tshow k <> "-" <> tshow j) "anchor" (object ["section" .= clip 10 plan.title, "text" .= clip 60 (headOr plan.question group)]) [Line{voice = "narrator", text = t, step = 1, refs = ["F1"], pause = Nothing} | t <- group]
  | (j, group) <- zip [1 :: Int ..] (groupBy 70 picked)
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
  , coldImage :: Maybe Text
  , chapterLines :: [(Int, [Text])]
  , endingLines :: [LineInput]
  , deletes :: [Text]
  , rewrites :: [(Text, Int, Text)]
  }

instance FromJSON Edit where
  parseJSON = withObject "Edit" \o -> do
    chapters <- o .:? "chapters" .!= []
    rewrites <- o .:? "rewrites" .!= []
    Edit
      <$> o .: "cold_open"
      <*> o .:? "cold_open_image"
      <*> mapM (withObject "chapter" \c -> (,) <$> c .: "part" <*> c .: "lines") chapters
      <*> o .: "ending"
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

runEdit :: Env -> Desk -> Feature -> Outline -> [(Int, PartPlan, [Scene])] -> IO (Edit, StepReport)
runEdit env desk feature outline written = do
  let fallback = fallbackEdit feature outline
  (run, problems) <-
    agent env "深度·统稿" (editSystem env desk.studio) (editPrompt outline written) "你还没有调用 submit_edit。请现在调用 submit_edit 交稿。" \slot ->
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
    , "要做的："
    , "1. cold_open：冷开场，2 到 5 句、约 25 秒，用片中最抓人的一个事实或场景开场，引出全片的问题。cold_open_image 可以写一张片中用到的图片编号（或 img-F1）。"
    , "2. chapters：每个部分开头的章节导语，1 到 2 句，承上启下，引出这一部分的问题（章节卡上已经写了标题与问题，不要照读）。"
    , "3. ending：结尾，3 到 5 句、约 30 秒，归纳全片，落在议题的前景或观众需要关注的地方；不加新的事实与数字。"
    , "4. delete：各部分之间重复的画面（写画面编号），删掉后面的那个；背景交代重复的保留第一次。"
    , "5. rewrites：改顺衔接、改掉前后矛盾的说法、补上第一次出现时缺的交代（例如政党、机构是什么）。写画面编号、第几句（从 1 数）与改后的整句；改写不能加入原句没有的数字。"
    , "冷开场与结尾的句子同样写 refs（材料编号）。全片时长目标 " <> tshow (round (cfg.targetMinutes * 60) :: Int) <> " 秒，误差不超过 7%：太长就多删重复，太短就少删。"
    , "按播音稿规范写给耳朵听。最后调用一次 submit_edit 交稿；没有通过检查时改正后重交。"
    ]
      <> policyLines env.config
      <> ["", studio.guide]
 where
  cfg = env.config.video.deep

editPrompt :: Outline -> [(Int, PartPlan, [Scene])] -> Text
editPrompt outline written =
  T.unlines $
    ["片名：《" <> outline.filmTitle <> "》", "冷开场的设想：" <> outline.coldOpen, "结尾的设想：" <> outline.ending, ""]
      <> concat
        [ ("## 第 " <> tshow k <> " 部分：" <> plan.title <> "（" <> plan.kind <> "）——" <> plan.question) : concatMap sceneLines scenes <> [""]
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
      known <- readIORef desk.studio.assets
      let edited = applyEdit outline.filmTitle edit written
          newScenes = edited.opening <> edited.chapterCards <> edited.closing <> [s | (_, _, scenes) <- edited.bodies, s <- scenes, s.sceneId `elem` [sid | (sid, _, _) <- edit.rewrites]]
          sceneIds = [s.sceneId | (_, _, scenes) <- written, s <- scenes]
          originalLine sid j = listToMaybe [l | (_, _, scenes) <- written, s <- scenes, s.sceneId == sid, (i, l) <- zip [1 ..] s.sentences, i == j]
          structural =
            [ "没有这个画面编号：" <> sid | sid <- edit.deletes <> [sid | (sid, _, _) <- edit.rewrites], sid `notElem` sceneIds ]
              <> [ "画面 " <> sid <> " 没有第 " <> tshow j <> " 句" | (sid, j, _) <- edit.rewrites, sid `elem` sceneIds, null (originalLine sid j) ]
              <> [ "改写的“" <> clip 24 t <> "”加入了原句没有的数字：" <> T.intercalate "、" extra
                 | (sid, j, t) <- edit.rewrites
                 , Just l <- [originalLine sid j]
                 , let extra = [d | d <- numbersIn t, d `notElem` numbersIn l.text]
                 , not (null extra)
                 ]
              <> [ "冷开场要 2 到 5 句" | length edit.coldOpen < 2 || length edit.coldOpen > 5 ]
              <> [ "结尾要 3 到 5 句" | length edit.endingLines < 3 || length edit.endingLines > 5 ]
              <> [ "结尾不加新数字：“" <> clip 24 l.lineText <> "”" | l <- edit.endingLines, T.any isDigit l.lineText, null l.lineRefs ]
              <> [ "cold_open_image 不是已知的图片编号：" <> i | Just i <- [edit.coldImage], not (Map.member i known) ]
              <> [ "第 " <> tshow k <> " 部分不存在" | (k, _) <- edit.chapterLines, k < 1 || k > length outline.parts ]
              <> [ "第 " <> tshow k <> " 部分的章节导语有 " <> tshow n <> " 字，不超过 70 字（章节卡只有一步，约 18 秒）" | (k, ls) <- edit.chapterLines, let n = sum (map T.length ls), n > 70 ]
      if not (null structural)
        then pure (problemsResult structural)
        else do
          checked <- checkScenes desk.studio (pacingLimit env.config.video.deep.maxSceneSeconds) False newScenes
          -- 全片时长取 zz 对整部分镜的估计（含停顿与最短时长）；估计不了时按字数粗算。
          ms <- readIORef desk.materials
          (estimated, _, _) <- validateBoard desk.studio (withAssets known (assemble env (T.pack (show desk.studio.day)) outline edited ms))
          let partSeconds = sum [estimate l.text | (_, _, scenes) <- edited.bodies, s <- scenes, s.sceneId `notElem` map (.sceneId) newScenes, l <- s.sentences]
              total = fromMaybe (partSeconds + sceneSeconds checked newScenes + 16) estimated
              target = env.config.video.deep.targetMinutes * 60
              problems =
                checked.problems
                  <> [ "全片约 " <> tshow (round total :: Int) <> " 秒，目标 " <> tshow (round target :: Int) <> " 秒，误差超过 7%：" <> (if total > target then "多删重复的画面" else "少删一些")
                     | abs (total - target) > 0.07 * target
                     ]
          case problems of
            [] -> do
              writeIORef slot (Just edit)
              pure (stopResult ("已收到统稿，全片约 " <> tshow (round total :: Int) <> " 秒。"))
            _ -> pure (problemsResult problems)
 where
  line text = objectOf [("text", S.Required (stringField text)), ("refs", S.Optional (arrayOf (stringField "材料编号") 0 "出处"))]
  schema =
    objectOf
      [ ("cold_open", S.Required (arrayOf (line "一句") 2 "冷开场，2 到 5 句"))
      , ("cold_open_image", S.Optional (stringField "冷开场的图片编号"))
      , ("chapters", S.Required (arrayOf (objectOf [("part", S.Required (intField "第几部分" 1 6)), ("lines", S.Required (arrayOf (stringField "一句") 1 "章节导语，1 到 2 句，合计不超过 70 字"))]) 1 "各部分的章节导语"))
      , ("ending", S.Required (arrayOf (line "一句") 3 "结尾，3 到 5 句"))
      , ("delete", S.Optional (arrayOf (stringField "画面编号") 0 "删去的画面"))
      , ("rewrites", S.Optional (arrayOf (objectOf [("scene", S.Required (stringField "画面编号")), ("line", S.Required (intField "第几句" 1 20)), ("text", S.Required (stringField "改后的整句"))]) 0 "改写"))
      ]
  estimate t = fromIntegral (T.length t) / 3.6

-- | 统稿的退路：冷开场读提要的前两句，结尾读提要的最后一句，章节导语读问题。
fallbackEdit :: Feature -> Outline -> Edit
fallbackEdit feature outline =
  Edit
    { coldOpen = [LineInput{lineText = s, lineVoice = Nothing, lineStep = Nothing, lineRefs = ["F1"]} | s <- take 2 summary]
    , coldImage = if isJust feature.image then Just "img-F1" else Nothing
    , chapterLines = [(k, [p.question]) | (k, p) <- zip [1 ..] outline.parts]
    , endingLines = [LineInput{lineText = s, lineVoice = Nothing, lineStep = Nothing, lineRefs = ["F1"]} | s <- lastN 2 summary]
    , deletes = []
    , rewrites = []
    }
 where
  summary = sentencesOf feature.summary
  lastN n xs = drop (length xs - n) xs

-- | 统稿用到成片上：冷开场、章节卡（带导语）、删去与改写、结尾。
applyEdit :: Text -> Edit -> [(Int, PartPlan, [Scene])] -> Edited
applyEdit filmTitle edit written =
  Edited
    { opening =
        [ scene ("cold" <> suffix k) (if k == 1 && isJust edit.coldImage then "story" else "anchor") (if k == 1 then coldData else object ["section" .= ("开篇" :: Text), "text" .= clip 60 filmTitle]) group
        | (k, group) <- zip [1 :: Int ..] (linesInto 70 (lineOf <$> edit.coldOpen))
        ]
    , chapterCards =
        [ scene ("ch" <> tshow k) "chapter" (object ["number" .= k, "total" .= length written, "title" .= plan.title, "question" .= plan.question]) [narrated t | t <- fromMaybe [plan.question] (lookup k edit.chapterLines)]
        | (k, plan, _) <- written
        ]
    , bodies =
        [ (k, plan, [rewrite s | s <- scenes, s.sceneId `notElem` edit.deletes])
        | (k, plan, scenes) <- written
        ]
    , closing =
        [ scene ("ending" <> suffix k) "anchor" (object ["section" .= ("结语" :: Text), "text" .= clip 60 filmTitle]) group
        | (k, group) <- zip [1 :: Int ..] (linesInto 70 (lineOf <$> edit.endingLines))
        ]
    }
 where
  -- 冷开场与结尾按字数分成几个画面（一个画面一步），第一个画面的编号不带后缀，章节从它开始。
  suffix k = if k == 1 then "" else "-" <> tshow k
  coldData = case edit.coldImage of
    Just image -> object ["title" .= ("开篇" :: Text), "image" .= image]
    Nothing -> object ["section" .= ("开篇" :: Text), "text" .= clip 60 filmTitle]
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
        [ Claim{key, sentence = l.text, refs = l.refs, passages = relevantPassages texts l.refs l.text, doubt = lookup (s.sceneId, l.text) doubtIndex}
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
    , "· rewrite：大体有据但有出入，text 写改正后的整句（只用原文里有的事实与数字，保持口语、长度相近）；"
    , "· delete：原文不支持且无法改正。"
    , "给出的段落是程序按字面从材料里检索的，可能漏掉原文的其他部分，尤其是外文材料（日文、韩文、英文等）与中文句子字面不同，往往检索不准。段落里找不到依据时，先用 view_material 看注明的出处的全文再下结论；看过全文仍找不到依据才 delete。常识性的背景交代（例如首都、国名）可以保留。注明“存疑”的句子是程序比对数字时没有找到相符原文的，重点核对。reason 写一句理由。"
    , "最后调用一次 submit_verdicts，每句都要给结论。"
    ]

checkPrompt :: [Claim] -> Text
checkPrompt claims =
  T.unlines $
    concat
      [ [ "## " <> c.key <> "：" <> c.sentence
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
          [ maybe (Just l) (decide l) (Map.lookup (s.sceneId <> "#" <> tshow j) decided)
          | (j, l) <- zip [1 :: Int ..] s.sentences
          ]
        remaining = [l | Just l <- kept]
     in if null remaining then Nothing else Just (renumber s remaining)
  decide l v = case v.verdict of
    "delete" -> Nothing
    "rewrite" | Just t <- v.text -> Just Line{voice = l.voice, text = T.strip t, step = l.step, refs = l.refs, pause = l.pause}
    _ -> Just l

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
      , maxScene = pacingLimit cfg.maxSceneSeconds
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
    | s.sceneId == "outro" = (scene s.sceneId s.template (object ["text" .= ("感谢收看" :: Text), "notes" .= (credits <> outroNotes)]) s.sentences) `like` s
    | otherwise = s

outroNotes :: [Text]
outroNotes = ["资料来自各方公开报道与本报深度报道", "配音由语音合成完成，画面由程序合成"]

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

-- | 把配音按字数分组，每组不超过 @n@ 字（一句超过的单独成组）。
linesInto :: Int -> [Line] -> [[Line]]
linesInto n = foldr add []
 where
  add l [] = [[l]]
  add l (g : gs)
    | sum (map (T.length . (.text)) (l : g)) <= n = (l : g) : gs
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

payloadStrings :: Value -> [Text]
payloadStrings = \case
  String t -> [t]
  Array xs -> concatMap payloadStrings (toList xs)
  Object o -> concatMap payloadStrings (KeyMap.elems o)
  _ -> []
