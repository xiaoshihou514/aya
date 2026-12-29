{- | 新闻简报（需求 J2、A1～A3）：约十分钟，把当期报纸的要闻、各版要点、快讯、国际视野与本报评论
做成一档电视新闻。

1. 编导（A1）排串联单：每段选哪几篇稿件、各占多少秒，哪三条进提要，另给几条候补。
   程序检查编号、秒数、总时长、全报头条与伤亡灾害、地区分布；不合格时按默认模板排。
2. 撰稿（A2）按段分四批并行：要闻；各版要点；快讯与国际视野；评论与预告。每批开写之前，程序先从
   每条稿件的原文网页找图（大图在前，E2），撰稿按编号挑图。每批交来每篇稿件的镜头（画面模板、数据与
   逐句配音）与提要句。程序检查字数、播音稿、画面、句中数字与真真的质量提示（见 "Aya.Video.Shots"），
   有配图的稿件必须有照片画面（E1）；不合格的一批改为导语直读。
3. 片头、头版、提要、段落转场（真真的 segment）、结束语由程序生成（A3），拼成分镜。
-}
module Aya.Video.Briefing (makeBriefing) where

import Aya.Config (BriefingConfig (..), Config (..), VideoConfig (..))
import Aya.Edition
import Aya.Log (say, warn)
import Aya.Runtime
import Aya.Steps.Common (articleIndex, articleText, viewArticleTool)
import Aya.Types (Board (..))
import Aya.Article (storedText)
import Aya.Video.Footage (Want (..), gatherClips)
import Aya.Video.Shots
import Aya.Video.Spoken (lineProblems, passageProblems, questionProblems)
import Control.Concurrent.Async (concurrently, forConcurrently, wait, withAsync)
import Data.Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isDigit)
import Control.Monad (forM)
import Data.IORef
import Data.List (nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set qualified as Set
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (defaultTimeLocale, formatTime)
import Luwu qualified as L
import Luwu.Agent.Tool qualified as LT
import Luwu.Schema.Builders qualified as S

--------------------------------------------------------------------------------
-- 串联单
--------------------------------------------------------------------------------

-- | 一条稿件、分配的秒数与它和今日主线的关系（或对观众的意义）。
data Pick = Pick
  { articleId :: Text
  , seconds :: Double
  , angle :: Text
  , imageQueries :: [Text]
  -- ^ 原文网页的图不够时到维基共享资源找资料照片的检索词。
  }
  deriving stock (Show)

instance FromJSON Pick where
  parseJSON = withObject "Pick" \o -> Pick <$> o .: "article_id" <*> o .: "seconds" <*> o .:? "angle" .!= "" <*> (queriesOf <$> o .:? "image_queries" <*> o .:? "image_query")

instance ToJSON Pick where
  toJSON p = object (["article_id" .= p.articleId, "seconds" .= p.seconds] <> ["angle" .= p.angle | not (T.null p.angle)] <> ["image_queries" .= p.imageQueries | not (null p.imageQueries)])

-- | 资料照片的检索词：新写法是 @image_queries@（几个），旧的串联单只有一个 @image_query@。
queriesOf :: Maybe [Text] -> Maybe Text -> [Text]
queriesOf many one = take 3 (filter (not . T.null) (map T.strip (fromMaybe [] many <> maybe [] pure one)))

data Rundown = Rundown
  { theme :: Text
  -- ^ 今日主线：把今天最重要的几条新闻串起来的一句话。
  , teasers :: [Text]
  , top :: [Pick]
  -- ^ 要闻。
  , boards :: [Pick]
  -- ^ 各版要点。
  , briefs :: [Pick]
  -- ^ 快讯。
  , world :: [Pick]
  -- ^ 国际视野。
  , reserves :: [Text]
  -- ^ 候补快讯。
  }
  deriving stock (Show)

instance FromJSON Rundown where
  parseJSON = withObject "Rundown" \o ->
    Rundown
      <$> o .:? "theme" .!= ""
      <*> o .: "teasers"
      <*> o .: "top"
      <*> o .: "boards"
      <*> o .: "briefs"
      <*> o .: "world"
      <*> o .:? "reserves" .!= []

instance ToJSON Rundown where
  toJSON r = object ["theme" .= r.theme, "teasers" .= r.teasers, "top" .= r.top, "boards" .= r.boards, "briefs" .= r.briefs, "world" .= r.world, "reserves" .= r.reserves]

-- | 各段的秒数范围：（段名，第一条的范围，其余各条的范围，条数范围）。
data Limits' = Limits' {lead :: (Double, Double), others :: (Double, Double), count :: (Int, Int)}

topLimits, boardLimits, briefLimits, worldLimits :: Limits'
topLimits = Limits'{lead = (90, 150), others = (50, 90), count = (3, 4)}
boardLimits = Limits'{lead = (35, 60), others = (35, 60), count = (2, 4)}
briefLimits = Limits'{lead = (6, 10), others = (6, 10), count = (3, 4)}
worldLimits = Limits'{lead = (30, 50), others = (30, 50), count = (1, 2)}

-- | 程序生成的部分（片头、头版与提要、四段的段落转场、评论、预告与结束）大约占的秒数。
fixedSeconds :: Double
fixedSeconds = 8 + 30 + 4 * 3 + 17 + 16

-- | 一步的配音最多几个字：按每秒约 3.8 字留点余量，估计的秒数超过 12 秒文字卡就算静止。
stepChars :: BriefingConfig -> Int
stepChars cfg = floor (cfg.maxSceneSeconds * 3.8)

-- | 快讯一条最多几个字：快讯列表一条一步。
briefChars :: BriefingConfig -> Int
briefChars cfg = floor (cfg.maxSceneSeconds * 4.2)

--------------------------------------------------------------------------------
-- 入口
--------------------------------------------------------------------------------

-- | 做简报的分镜。@frontPage@ 是头版图片的素材编号（有的话）。
makeBriefing :: Env -> Studio -> Edition -> Maybe Text -> IO Made
makeBriefing env studio edition frontPage = do
  let cfg = env.config.video.briefing
      target = cfg.targetMinutes * 60
      index = articleIndex edition
  -- 评论与预告不依赖串联单，与编导同时开始。
  withAsync (runClosing env studio edition) \closingJob -> do
    (rundown, rundownReport) <- runRundown env edition target
    let picked = concatMap (map (.articleId)) [rundown.top, rundown.boards, rundown.world]
        teaserSet = rundown.teasers
        known = Map.keysSet index
        reserveBriefs = take 2 [r | r <- rundown.reserves, r `elem` known]
        -- 要闻每批最多两条：一批五条时，画面、节奏、出处的检查一次总有几处不过，改了这处又冒出那处，
        -- 撰稿常常在轮数用完前交不了稿，整段只能导语直读。几批写完再按段合并。
        topGroups = chunksOf 2 rundown.top
        topBatches =
          [ Batch (if length topGroups == 1 then "要闻" else "要闻（第 " <> tshow (offset + 1) <> (if length g > 1 then " 到 " <> tshow (offset + length g) else "") <> " 条）") offset [Segment "top" "要闻" (map Story g)]
          | (offset, g) <- zip (scanl (+) 0 (map length topGroups)) topGroups
          ]
        batches =
          topBatches
            <> [ Batch "各版要点" 0 [Segment "boards" "各版要点" (map Story rundown.boards)]
               , Batch "快讯与国际视野" 0 [Segment "briefs" "快讯" (map Brief rundown.briefs <> [Brief (Pick r 9 "" []) | r <- reserveBriefs]), Segment "world" "国际视野" (map Story rundown.world)]
               ]
    results <- forConcurrently batches \batch -> runBatch env studio edition rundown.theme teaserSet (Map.fromList [(r, ()) | r <- reserveBriefs]) batch
    (closing, closingReport) <- wait closingJob
    let segments = mergeSegments (concatMap fst results)
        reports = [rundownReport] <> concatMap snd results <> [closingReport]
        board = assemble env edition rundown frontPage segments closing (modelCredit reports)
        notes =
          [ "简报：串联单 " <> tshow (length picked + length rundown.briefs) <> " 条稿件，" <> rundownReport.model <> "。"
          ]
            <> ["导语直读的段：" <> T.intercalate "、" [s.name | s <- segments, s.fallback] | any (.fallback) segments]
    pure Made{board = Just board, reports, notes, extras = [("rundown.json", toJSON rundown)]}

--------------------------------------------------------------------------------
-- 编导
--------------------------------------------------------------------------------

runRundown :: Env -> Edition -> Double -> IO (Rundown, StepReport)
runRundown env edition target = do
  let cfg = env.config.video.briefing
      fallback = defaultRundown env.config edition target
      attempt model = do
        slot <- newIORef Nothing
        let tools = [viewArticleTool edition, compiled (rundownTool env edition target slot)]
        runAgent env Limits{turns = cfg.maxTurns, minutes = cfg.timeoutMinutes} "简报·编导" model (rundownSystem env target) tools (rundownPrompt edition) "你还没有调用 submit_rundown。请现在排好串联单，调用 submit_rundown 交稿。" slot
  (run, problems) <- withFallback env "简报·编导" attempt (const [])
  let chosen = fromMaybe fallback run.value
      summary = case run.value of
        Just _ -> "简报编导：串联单 " <> tshow (rundownSize chosen) <> " 条，" <> run.modelName <> "。"
        Nothing -> "简报编导：未能交稿，按默认模板排串联单。"
  pure (chosen, stepReport "video.briefing.rundown" summary run problems (toJSON chosen))

rundownSize :: Rundown -> Int
rundownSize r = sum (map length [r.top, r.boards, r.briefs, r.world])

rundownSystem :: Env -> Double -> Text
rundownSystem env target =
  T.unlines $
    [ "你是幻想乡新闻社《東亞視界》视频部的编导。今天要把当期报纸编成一档约 " <> minutes <> " 分钟的电视新闻简报《" <> cfg.program <> "》。你只排串联单：选哪些稿件、各占多少秒、放在哪一段；播音稿与画面由撰稿另写。"
    , ""
    , "主线：观众反映以前的简报信息太多、没有主线、条与条之间串不起来，看着无聊。这一次少选几条、每条讲透，并且先定今天的主线："
    , "· theme：今日主线，主播报完日期以后直接念的一句平常话（不超过 32 字，以句号收尾），说出今天最要紧的一两件事，例如“美国打击古巴以后，各国今天要在安理会上表态。”。写具体的事，不写“格局”“考验”“博弈”这样的抽象概括；不用冒号、破折号，不设问。"
    , "· 要闻段按主线排：第一条之后，与它相关的稿件紧跟着放，观众听得出它们是一件事的几个侧面；不相关的放后面。"
    , "· 要闻、各版要点与国际视野的每条写 angle（不超过 30 字）：这条稿件着重讲哪一段来龙去脉、哪个人物或哪个环节。这是给撰稿定重点用的，不会念出来。"
    , "· 宁少勿多：凑不进主线、对观众又没有实际影响的例行新闻（会见、致电、表态）宁可不选。每条的秒数按画面撑得住的长度给：配图少的稿件不要给长时间。"
    , "· 要闻、各版要点与国际视野的每条写 image_queries（2 到 3 个）：到维基共享资源（Wikimedia Commons）找资料照片的检索词，用英文或当地文字。第一个写这条新闻的主体：具体的人物、建筑、设施（例如“Bank of Japan head office”“Toktogul Dam”）；后面写地点与场景，给背景与过渡句配画面（例如“Bishkek street winter”“Sapporo snow”“Jakarta commuter train”）。不写抽象概念，不找地图；不要检索中国的机构、会议与官员（同名照片多是台湾当局的）。节目的画面以照片与实拍为主，几秒一换，这些检索词决定了撰稿手里有多少张图。"
    , ""
    , "节目按先后分这几段："
    , "1. 片头、头版与提要（程序生成）：主播说出今日主线，提要是本期最重要的三条，一条一句。"
    , "2. 要闻（top）：第一条是全报头条（90 到 150 秒，讲成一个有来龙去脉的小故事），再选 2 到 3 条（各 50 到 90 秒）。"
    , "3. 各版要点（boards）：从" <> T.intercalate "、" middleBoards <> "等版里选 2 到 4 条（各 35 到 60 秒），一般是该版头条，也可以换成本版更重要、更适合电视的一篇；不必每版都选。"
    , "4. 快讯（briefs）：3 到 4 条，每条 6 到 10 秒，只说一两句（快讯列表是文字画面，全段不要超过 40 秒）。"
    , "5. 国际视野（world）：从" <> T.intercalate "、" outerBoards <> "版选 1 到 2 条（各 30 到 50 秒）。"
    , "6. 本报评论、深度报告预告与结束语（程序与另一位撰稿完成）。"
    , ""
    , "时长：程序生成的部分约 " <> tshow (round fixedSeconds :: Int) <> " 秒；四段稿件的秒数合计约 " <> tshow (round (target - fixedSeconds) :: Int) <> " 秒，全片 " <> tshow (round target :: Int) <> " 秒，误差不超过 5%。"
    , ""
    , "选稿："
    , "· 全报头条（要闻版第一篇）必须放在要闻段第一条；要闻版上有人员伤亡的灾害、事故必须进要闻段。"
    , "· 分量先看对人的实际影响：伤亡重大的灾害与事故、直接改变众多民众生计的政策，分量不低于首脑会晤与外交表态；例行的会见、致电、表态不因人物地位高而多给时间。"
    , "· 地区要多样：全片至少覆盖四个国家或地区，单一国家或地区的稿件不超过四成。"
    , "· 同一事件只选一次，每篇稿件只出现在一段里。"
    , "· 电视需要画面：要闻与各版要点优先选有配图的稿件；没有配图的适合做快讯。"
    , "· teasers：从要闻、各版要点与国际视野里挑最重要的三条进提要。"
    , "· reserves：再挑 2 到 3 条简讯作候补，时长不够时补进快讯。"
    , ""
    , "要核实稿件内容时用 view_article。最后调用一次 submit_rundown 交稿；没有通过检查时按问题清单改正后重交。"
    ]
      <> policyLines env.config
 where
  cfg = env.config.video.briefing
  minutes = T.pack (show (round (target / 60) :: Int))
  middleBoards = [b.name | b <- drop 1 env.config.boards, not b.outer]
  outerBoards = [b.name | b <- env.config.boards, b.outer]

rundownPrompt :: Edition -> Text
rundownPrompt edition =
  T.unlines $
    [ "今天是 " <> editionDate edition.day <> "。本期稿件如下，格式为：[编号] 版面｜角色｜重要性｜地区｜有无配图｜主题｜导语开头"
    , ""
    ]
      <> concat
        [ ("## " <> s.board) : [line s.board a | a <- s.articles]
        | s <- edition.sections
        ]
      <> concat [["", "本报评论（" <> o.column <> "）：" <> o.title] | o <- take 1 edition.opinions]
      <> concat [["", "深度报道（另做深度报告，简报末尾预告）：" <> f.headline] | f <- edition.features]
 where
  line board a =
    "[" <> a.articleId <> "] " <> board <> "｜" <> a.role <> "｜" <> tshow a.importance <> "｜" <> a.region <> "｜"
      <> (if isJust a.image then "有图" else "无图") <> "｜" <> a.headline <> "｜" <> clip 60 a.lead

rundownTool :: Env -> Edition -> Double -> IORef (Maybe Rundown) -> LT.AgentTool Rundown
rundownTool env edition target slot =
  L.agentTool
    "submit_rundown"
    "提交串联单。只调用一次；没有通过检查时会返回问题清单，改正后重新提交。"
    (L.jsonParams schema)
    \_ rundown _ _ -> case rundownProblems env.config edition target rundown of
      [] -> do
        writeIORef slot (Just rundown)
        pure (stopResult ("已收到串联单，稿件部分共 " <> tshow (round (rundownSeconds rundown) :: Int) <> " 秒。"))
      problems -> pure (problemsResult problems)
 where
  pick text = S.obj [("article_id", S.Required (S.strDesc "稿件编号")), ("seconds", S.Required (S.num S.defaultNumberOptions{S.numberAnnotations = annotated "秒数"})), ("angle", S.Optional (S.strDesc "这条着重讲哪段来龙去脉、哪个人物或环节，不超过 30 字（快讯不写）")), ("image_queries", S.Optional (S.arr (S.strDesc "检索词") S.defaultArrOptions{S.arrAnnotations = annotated "到维基共享资源找资料照片的检索词，2 到 3 个（英文或当地文字：先写主体人物、建筑、设施，再写地点与场景；快讯不写）"}))] S.defaultObjectOptions{S.objAnnotations = annotated text}
  list text = S.arr (pick text) S.defaultArrOptions{S.arrAnnotations = annotated text}
  schema =
    objectOf
      [ ("theme", S.Required (stringField "今日主线，报完日期直接念的一句平常话，不超过 32 字"))
      , ("teasers", S.Required (arrayOf (stringField "稿件编号") 1 "进提要的三条（稿件编号）"))
      , ("top", S.Required (list "要闻段，第一条是全报头条"))
      , ("boards", S.Required (list "各版要点，每版一条"))
      , ("briefs", S.Required (list "快讯"))
      , ("world", S.Required (list "国际视野"))
      , ("reserves", S.Optional (arrayOf (stringField "稿件编号") 0 "候补快讯"))
      ]

rundownSeconds :: Rundown -> Double
rundownSeconds r = sum (map (.seconds) (r.top <> r.boards <> r.briefs <> r.world))

-- | 串联单的检查（A1）。
rundownProblems :: Config -> Edition -> Double -> Rundown -> [Text]
rundownProblems config edition target r =
  [ "没有这个稿件编号：" <> i | i <- everything <> r.teasers <> r.reserves, not (Map.member i index) ]
    <> [ "要写 theme（今日主线，一句话）" | T.null (T.strip r.theme) ]
    <> [ "theme 有 " <> tshow (T.length r.theme) <> " 字，不超过 32 字" | T.length r.theme > 32 ]
    <> [ "theme " <> p | p <- lineProblems r.theme <> questionProblems "" 0 [r.theme] ]
    <> [ p.articleId <> " 要写 angle（着重讲哪段来龙去脉、哪个人物或环节）" | p <- r.top <> r.boards <> r.world, T.null (T.strip p.angle) ]
    <> [ p.articleId <> " 要写 2 到 3 个 image_queries（主体一个，地点与场景一两个）" | config.video.briefing.commonsImages > 0, p <- r.top <> r.boards <> r.world, length p.imageQueries < 2 ]
    <> [ p.articleId <> " 的 angle 有 " <> tshow (T.length p.angle) <> " 字，不超过 30 字" | p <- r.top <> r.boards <> r.world, T.length p.angle > 36 ]
    <> [ "稿件 " <> i <> " 出现了不止一次（每篇只能在一段里）" | i <- duplicates everything ]
    <> [ "候补 " <> i <> " 已经在串联单里" | i <- r.reserves, i `elem` everything ]
    <> [ "提要要三条（稿件不足三条时可以少）" | length r.teasers /= min 3 (length (r.top <> r.boards <> r.world)) ]
    <> [ "提要里的 " <> i <> " 不在要闻、各版要点或国际视野里" | i <- r.teasers, i `notElem` map (.articleId) (r.top <> r.boards <> r.world) ]
    <> concat [segmentProblems name limits picks | (name, limits, picks) <- [("要闻", topLimits, r.top), ("各版要点", boardLimits, r.boards), ("快讯", briefLimits, r.briefs), ("国际视野", worldLimits, r.world)]]
    <> [ "全报头条 " <> h <> " 应当是要闻段的第一条" | Just h <- [frontHeadline], fmap (.articleId) (headMaybe r.top) /= Just h ]
    <> [ "要闻版上的 " <> a.articleId <> "（" <> a.headline <> "）有人员伤亡，必须进要闻段" | a <- frontArticles, casualty a, a.articleId `notElem` map (.articleId) r.top ]
    <> [ "国际视野段只选" <> T.intercalate "、" outerBoards <> "版的稿件：" <> p.articleId <> " 不是" | p <- r.world, maybe True ((`notElem` outerBoards) . fst) (Map.lookup p.articleId index) ]
    <> [ "全片只覆盖了 " <> tshow (length regions) <> " 个国家或地区（" <> T.intercalate "、" (Map.keys regions) <> "），至少要四个" | length regions < 4 ]
    <> [ region <> "的稿件有 " <> tshow n <> " 条，超过四成" | (region, n) <- Map.toList regions, fromIntegral n > (0.4 :: Double) * fromIntegral (length chosen) ]
    <> [ "稿件部分共 " <> tshow (round total :: Int) <> " 秒，应在 " <> tshow (round low :: Int) <> " 到 " <> tshow (round high :: Int) <> " 秒之间" | total < low || total > high ]
 where
  index = articleIndex edition
  everything = map (.articleId) (r.top <> r.boards <> r.briefs <> r.world)
  chosen = mapMaybe (`Map.lookup` index) everything
  regions = Map.fromListWith (+) [(primaryRegion a, 1 :: Int) | (_, a) <- chosen]
  total = rundownSeconds r
  budget = target - fixedSeconds
  low = budget - 0.05 * target
  high = budget + 0.05 * target
  frontArticles = case edition.sections of
    s : _ -> s.articles
    [] -> []
  frontHeadline = (.articleId) <$> headMaybe frontArticles
  outerBoards = [b.name | b <- config.boards, b.outer]
  segmentProblems name limits picks =
    [ name <> "段有 " <> tshow (length picks) <> " 条，应有 " <> tshow lo <> " 到 " <> tshow hi <> " 条" | let (lo, hi) = limits.count, length picks < lo || length picks > hi ]
      <> [ name <> "段的 " <> p.articleId <> " 分了 " <> tshow p.seconds <> " 秒，应在 " <> tshow lo <> " 到 " <> tshow hi <> " 秒之间"
         | (k, p) <- zip [0 :: Int ..] picks
         , let (lo, hi) = if k == 0 then limits.lead else limits.others
         , p.seconds < lo || p.seconds > hi
         ]

-- | 默认串联单（A1 的退路）：要闻版进要闻段，各版头条进各版要点，简讯按重要性进快讯。
defaultRundown :: Config -> Edition -> Double -> Rundown
defaultRundown config edition _ =
  Rundown
    { theme = maybe "" (\a -> fitText 32 a.headline) (headMaybe front)
    , teasers = take 3 (map (.articleId) (top <> boards <> world))
    , top
    , boards
    , briefs = [Pick i 9 "" [] | i <- take 4 briefIds]
    , world
    , reserves = take 2 (drop 4 briefIds)
    }
 where
  outerNames = [b.name | b <- config.boards, b.outer]
  (front, rest) = case edition.sections of
    s : more -> (s.articles, more)
    [] -> ([], [])
  top = zipWith (\k a -> Pick a.articleId (if k == 0 then 100 else 60) "" []) [0 :: Int ..] (take 4 front)
  middle = [s | s <- rest, s.board `notElem` outerNames]
  boards = take 4 [Pick a.articleId 45 "" [] | s <- middle, a : _ <- [filter (not . isBrief) s.articles]]
  world = take 2 [Pick a.articleId 40 "" [] | s <- rest, s.board `elem` outerNames, a <- s.articles, not (isBrief a)]
  taken = map (.articleId) (top <> boards <> world)
  briefIds = map (.articleId) (sortOn (Down . (.importance)) [a | s <- edition.sections, a <- s.articles <> s.reserve, isBrief a, a.articleId `notElem` taken])

--------------------------------------------------------------------------------
-- 撰稿
--------------------------------------------------------------------------------

-- | 简报撰稿能用的模板。
briefTemplates :: [Text]
briefTemplates = ["footage", "tv", "story", "montage", "map", "person", "source-card", "keyword", "figures", "quote", "anchor"]

-- | 会动的真实画面或照片：有配图或实拍的稿件至少要有一个。
pictureTemplates :: [Text]
pictureTemplates = ["story", "footage", "tv", "montage"]

-- | 一批：名称与其中的几段。
-- | 一批：名称、这一批第一条在本段里排第几（从 0 数）、各段。
data Batch = Batch Text Int [Segment]

-- | 同一段分几批写的，按先后合并成一段。
mergeSegments :: [Written] -> [Written]
mergeSegments = \case
  a : b : rest
    | a.key == b.key ->
        mergeSegments
          ( Written
              { key = a.key
              , name = a.name
              , headlines = a.headlines <> b.headlines
              , stories = a.stories <> b.stories
              , briefItems = a.briefItems <> b.briefItems
              , fallback = a.fallback || b.fallback
              }
              : rest
          )
  a : rest -> a : mergeSegments rest
  [] -> []

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = take n xs : chunksOf n (drop n xs)

-- | 一段：键（画面编号用，只能是字母、数字与 - _ .）、段名（上画面）与其中的稿件。
data Segment = Segment Text Text [Entry]

-- | 段里的一条：写成镜头的稿件，或快讯列表里的一条。
data Entry = Story Pick | Brief Pick

entryPick :: Entry -> Pick
entryPick = \case
  Story p -> p
  Brief p -> p

-- | 写好的一段。
data Written = Written
  { key :: Text
  , name :: Text
  , headlines :: [Text]
  -- ^ 段落转场上列出的几条标题。
  , stories :: [(Text, Maybe Text, [Scene])]
  -- ^ 稿件编号、提要句、镜头。
  , briefItems :: [BriefItem]
  , fallback :: Bool
  }

data BriefItem = BriefItem
  { articleId :: Text
  , headline :: Text
  , place :: Text
  , spoken :: [Text]
  , isReserve :: Bool
  }

-- | 交来的一批。
data Submission = Submission
  { storyInputs :: [(Text, Maybe Text, [ShotInput])]
  , briefInputs :: [(Text, Text, Text, [Text])]
  }

instance FromJSON Submission where
  parseJSON = withObject "Submission" \o -> do
    ss <- o .:? "stories" .!= []
    bs <- o .:? "briefs" .!= []
    Submission
      <$> mapM (withObject "story" \s -> (,,) <$> s .: "article_id" <*> s .:? "teaser" <*> s .: "shots") ss
      <*> mapM (withObject "brief" \b -> (,,,) <$> b .: "article_id" <*> b .: "text" <*> b .:? "place" .!= "" <*> b .: "lines") bs

runBatch :: Env -> Studio -> Edition -> Text -> [Text] -> Map.Map Text () -> Batch -> IO ([Written], [StepReport])
runBatch env studio edition theme teaserIds reserveSet batch@(Batch label _ segments) = do
  let cfg = env.config.video.briefing
      storyIds = [p.articleId | Segment _ _ es <- segments, Story p <- es]
      queries = Map.fromList [(p.articleId, filter (not . T.null) (map T.strip p.imageQueries)) | Segment _ _ es <- segments, Story p <- es]
  (gallery0, footage) <- concurrently (gatherImages env studio edition queries storyIds) (gatherFootage env studio edition queries storyIds)
  originals <- gatherOriginals env studio edition storyIds
  -- 撰稿之前先看图：不能播的不给撰稿，能播的写上图里是什么。
  keep <- screened studio (nub [k | ps <- Map.elems gallery0, (k, _) <- ps])
  let gallery = Map.map (mapMaybe keep) gallery0
      shelf = Shelf{gallery, footage, originals}
  say studio.logger ("简报·" <> label <> "：找图 " <> tshow (length storyIds) <> " 条稿件，有图的 " <> tshow (Map.size (Map.filter (not . null) gallery)) <> " 条，共 " <> tshow (sum (map length (Map.elems gallery))) <> " 张；有实拍的 " <> tshow (Map.size (Map.filter (not . null) footage)) <> " 条，有原文可摘的 " <> tshow (Map.size (Map.filter (not . null) originals)) <> " 条")
  imageBudget <- newIORef (if "要闻" `T.isPrefixOf` label then cfg.imageBudget else 0)
  mapBudget <- newIORef 2
  let attempt model = do
        slot <- newIORef Nothing
        let tools =
              [viewArticleTool edition, checkSpeechTool studio "anchor", makeMapTool studio mapBudget, locateTool studio]
                <> [findImagesTool studio imageBudget | "要闻" `T.isPrefixOf` label]
                <> [compiled (segmentTool env studio shelf teaserIds reserveSet batch slot)]
        runAgent env Limits{turns = cfg.maxTurns, minutes = cfg.timeoutMinutes} ("简报·" <> label) model (writerSystem env studio) tools (writerPrompt edition theme shelf teaserIds reserveSet batch) "你还没有调用 submit_segment。请现在按要求写好这一批，调用 submit_segment 交稿。" slot
  (run, problems) <- withFallback env ("简报·" <> label) attempt (const [])
  written <- case run.value of
    Just w -> pure w
    Nothing -> pure (leadFallback edition shelf.gallery teaserIds reserveSet segments)
  let summary = case run.value of
        Just _ -> "简报撰稿（" <> label <> "）：" <> tshow (sum [length w.stories + length w.briefItems | w <- written]) <> " 条，" <> run.modelName <> "。"
        Nothing -> "简报撰稿（" <> label <> "）：未能交稿，改为导语直读。"
  pure (written, [stepReport ("video.briefing." <> label) summary run problems Null])

-- | 一批稿件可用的素材：配图、实拍与可以摘录的原文（出处编号、媒体名、原文）。
data Shelf = Shelf
  { gallery :: Map.Map Text [(Text, Text)]
  , footage :: Map.Map Text [Clip]
  , originals :: Map.Map Text [(Text, Text, Text)]
  }

{- | 给要写成镜头的稿件找实拍：原文网页自己的视频，另按本报标题与中文原文的标题匹配央视《新闻联播》的分条视频；
都不够时按编导写的检索词到维基共享资源找资料画面。
-}
gatherFootage :: Env -> Studio -> Edition -> Map.Map Text [Text] -> [Text] -> IO (Map.Map Text [Clip])
gatherFootage env studio edition queries ids =
  Map.fromList <$> forConcurrently ids \i -> case Map.lookup i index of
    Nothing -> pure (i, [])
    Just (_, a) -> do
      clips <-
        gatherClips
          env.http
          studio
          Want
            { label = i
            , pages = [(c.url, c.media) | c <- a.sources]
            , titles = nub (a.headline : [c.title | c <- take 3 a.sources, chinese c.title, T.length c.title <= 60])
            , context = a.headline <> "。" <> clip 200 a.lead
            , limit = env.config.video.briefing.footageClips
            , -- 地点与场景的检索词在前（第一个检索词是主体人物、机构，找视频不如找照片）。
              broll = let qs = Map.findWithDefault [] i queries in drop 1 qs <> take 1 qs
            }
      pure (i, clips)
 where
  index = articleIndex edition
  -- 央视的分条视频只按中文标题匹配。
  chinese t = T.length (T.filter (\c -> c >= '\x4E00' && c <= '\x9FFF') t) * 2 >= T.length t

{- | 可以用原文卡摘录的原文：稿件的前两个原文网页里，出报纸时细读过、存在研究目录里的全文。
登记成出处（编号形如 A05-o1），返回稿件编号到（编号，媒体名，原文）。
-}
gatherOriginals :: Env -> Studio -> Edition -> [Text] -> IO (Map.Map Text [(Text, Text, Text)])
gatherOriginals env studio edition ids = do
  found <- forM ids \i -> case (Map.lookup i index, env.researchDir) of
    (Just (_, a), Just dir) -> do
      texts <- forM (zip [1 :: Int ..] (take 2 a.sources)) \(k, c) -> fmap (\t -> (i <> "-o" <> tshow k, c.media, t)) <$> storedText dir c.url
      pure (i, [x | Just x@(_, _, t) <- texts, T.length t >= 200])
    _ -> pure (i, [])
  addSources studio (Map.fromList [(k, t) | (_, xs) <- found, (k, _, t) <- xs])
  pure (Map.fromList found)
 where
  index = articleIndex edition

{- | 给要写成镜头的稿件找图（E2）：依次从前三个原文网页找，找到四张大图为止。找到大图时不再给本报的
配图（多半就是同一个网页的同一张图，只是小一些）；找不到时本报的配图放在前面。然后按编导写的几个检索词
到维基共享资源补资料照片（地点、设施、人物），放在新闻照片后面：画面以照片为主、几秒一换，只靠原文网页
的一两张图撑不住。返回稿件编号到（素材编号，给撰稿看的一行说明）。
-}
gatherImages :: Env -> Studio -> Edition -> Map.Map Text [Text] -> [Text] -> IO (Map.Map Text [(Text, Text)])
gatherImages env studio edition queries ids =
  Map.fromList <$> forConcurrently ids \i -> case Map.lookup i index of
    Nothing -> pure (i, [])
    Just (_, a) -> do
      found <- search [] (take 3 a.sources)
      let large = [f | f <- found, not f.small]
          paper = [("img-" <> a.articleId, "img-" <> a.articleId <> "：本报配图，署名 " <> pic.credit) | Just pic <- [a.image]]
          listed f = (f.key, foundLine f)
          own = if null large then paper <> map listed found else map listed large
      extra <-
        if cfg.commonsImages <= 0
          then pure []
          else concat <$> forM (Map.findWithDefault [] i queries) \q -> do
            hits <- commonsPhotos env.http studio cfg.commonsImages q
            case hits of
              Left why -> do
                warn studio.logger ("维基共享资源检索“" <> q <> "”没有做成：" <> why)
                pure []
              Right fs -> pure [(f.key, "资料照片（检索“" <> q <> "”）：" <> foundLine f) | f <- fs, not f.small]
      pure (i, nubOn fst (own <> extra))
 where
  cfg = env.config.video.briefing
  index = articleIndex edition
  nubOn f = go []
   where
    go _ [] = []
    go seen (x : xs) = if f x `elem` seen then go seen xs else x : go (f x : seen) xs
  search acc [] = pure acc
  search acc (c : rest)
    | length [f | f <- acc, not f.small] >= 4 = pure acc
    | otherwise = do
        outcome <- findImages studio (object ["url" .= c.url, "media" .= c.media, "date" .= show studio.day, "max" .= (4 :: Int)])
        case outcome of
          Right (found, _) -> search (acc <> [f | f <- found, f.key `notElem` map (.key) acc]) rest
          Left _ -> search acc rest

writerSystem :: Env -> Studio -> Text
writerSystem env studio =
  T.unlines $
    [ "你是幻想乡新闻社《東亞視界》视频部的撰稿，为电视新闻简报《" <> cfg.program <> "》写播音稿并设计画面。主播的角色是 anchor；直接引语可以交给 quote 角色读。"
    , ""
    , "任务：把分配给你的稿件改写成播音稿，给每条设计镜头。段落开头的转场由程序加，不用写串词。"
    , ""
    , "主线与信息量：观众反映以前的简报信息太多、没有主线、条与条串不起来，看着无聊。所以："
    , "· 每条围绕一两个要点展开，把事情的来龙去脉讲完整就收。“角度”是给你定重点用的，不要念出来，也不要另写一句点明意义、提醒观众的话。篇幅仍按分配的秒数写够（程序会查），多出来的时间用来交代前因后果，不要再塞新的事实和数字。"
    , "· 数字要节制：一句话最多一个数字，配音里的数字（日期、年份也算）大约每 15 秒不超过一个，程序会数；关键数字交给数字卡。人名、机构名只留必需的。日期能说“昨天”“本周”的就不报几月几日。"
    , "· 同一段里相邻两条有关联时，后一条的第一句可以接上前一条（例如“同一天，柬埔寨和泰国的总理也见了面”）；没有关联不要硬接。"
    , ""
    , "写法："
    , "1. 按后面附的播音稿规范写，尤其是第一节“讲法”：像一个懂行的人把一件事从头讲给朋友听，不照读报纸原文，也不写成通稿。第一句直接说谁做了什么，接着顺着时间或因果往下讲，用“因为”“所以”“但是”“后来”把前后的事连成完整的长句，一句话一般 25 到 45 个字。几乎不用问句（这一批最多 1 个），不自问自答，不写点题、提醒、感叹的话，最后一个事实讲完就结束。关键数字配一个材料里的参照，有具体的人和地方就用上。冒号、破折号与规范里列出的禁用句式一处都不许有，程序会退回。"
    , "2. 篇幅按分配的秒数写，大约每秒 4.3 个字，误差不超过 15%（程序按 20% 卡）。快讯每条只说一两句，不超过 " <> tshow (briefChars cfg) <> " 字。"
    , "3. 事实只能来自所给稿件（标题、导语、主体、背景与来源说明）：数字、日期、人名、引语与稿件一致。可以把稿件里的事实连起来解释原因与影响，但不加稿件里没有依据的评论与推测。程序会逐句核对句中的数字，稿件里没有的数字会被退回（比较用的数字也一样）。"
    , "4. 镜头：画面以真实的画面为主。我们学的那几位作者，屏幕上几乎一直是实拍与照片，几秒一换，文字只在字幕里；文字卡（anchor、figures、quote）是没有画面时的退路，不是主角。每条稿件按这个次序配：有实拍先用 footage；然后是 story 照片，分 2 到 3 步、每步换一张不同的图（第 2、3 步的图写进 images，句子写 step）；同一事件有三四张照片时用 montage 快速连切；没有专门画面的过渡句用 keyword 把关键词压在前一个照片上。title 是屏幕标题（不超过 14 字，写这条新闻的要点，不要写段名），place 写地点（取电头里的城市），image 写配图编号。标着“资料照片”的是维基共享资源上这个地方、设施或人物的照片，可以配背景、地点与过渡的句子，但不要拿它当成新闻现场来讲。镜头数按画面算：60 秒以上的稿件一般 4 到 8 个。同一条稿件不要把同一张图用两次；标着“小图”的尽量不用。"
    , "   文字卡要少：一条稿件里 anchor、figures、quote 合计不超过这条稿件时长的三分之一（有三张以上可用的图或实拍时程序会查）。关键数字先考虑放在画面上（footage 的 figure，或者紧接照片的 keyword，例如“取消117个航班”），几个数字要对比时才用 figures 数字卡。连续的文字画面（数字卡、主持卡、引语都算，跨稿件也算）不超过 45 秒。各版要点的最后一条稿件以照片画面收尾（后面接着快讯列表）。"
    , "   关键数字可以加 figures 数字卡：value 只写数量（金额、比例、人数、次数等，连同单位），不写日期、年份，也不写不含数字的文字；evidence 从稿件里逐字摘出含这个数字的一段。分量重的直接引语可以用 quote 引语卡（evidence 同样逐字摘自稿件，读引语的那一句 voice 写 quote）。没有配图的稿件用 anchor 文字卡（section 写本段名，text 写这条新闻的要点），配合 figures、quote。"
    , "5. 画面节奏：一个画面每一步的配音不超过 " <> tshow (round cfg.maxSceneSeconds :: Int) <> " 秒，也就是同一步的几句合计不超过约 " <> tshow (stepChars cfg) <> " 字。不要为了这个上限把话写碎：一句长话在逗号处分成两行，前一行以逗号结尾，后一行的 step 加 1（换下一张图），念出来仍是一句；一句话要在同一个镜头里说完。story 分成 2 到 3 步、每步换图，再长就拆成几个镜头：一张照片停七八秒就该换了。文字卡（anchor、figures、quote）的每一步同样不超过这个长度，否则画面长时间不动：anchor 与 quote 只有一步，话多就拆成两张要点不同的卡，或改用照片、数字卡。同一张图全片最多用两次（提要的缩略图也算一次），60 秒内不能重复。"
    , "   实拍：稿件下面列着“可用实拍”的，第一个镜头用 footage（全屏实拍）：cuts 列 1 到 4 个镜头，每个写 clip（片段编号）与 shot（镜头编号），只选列出的镜头，全景、中景、近景依次接，每个镜头放 2.5 到 5 秒（看列出的起止时间，镜头不够长就多接一个）；一步一个镜头，配音按步分开（句子写 step）。标着“低清”的片段只能用 tv（小电视）。footage 的 title 是屏幕标题（不超过 14 字），figure 可以叠一个关键数字。照片多的稿件可以用 montage（同一事件 3 到 4 张照片快速连切）。story 的横幅照片有前景、背景层次时可以写 motion: parallax（景深视差），人像特写不用。"
    , "   原文卡：稿件下面列着“可以用 source-card 逐字摘录的原文”的，原话或关键数字本身有分量时可以用 source-card（一批最多一张，不是每条都要用）：paragraphs 从原文里逐字摘一两段（不翻译、不改写，合计不超过 200 字或 120 个词），highlight 是其中要划出的那一句（逐字），title 照抄原文标题（超过 60 字的只抄前半句），media 写媒体名，lang 写原文语言（ja、ko、en、zh……），points 写一到三条中文要点（逐条出现，配音分步对应）。没有列出原文的稿件不能用。"
    , "   过渡句可以用 keyword（关键词叠在前一个画面上，停 2 到 4 秒，配一句短配音），只能紧接在 story、footage、montage 后面，代替主持卡。"
    , "   地图与人物：观众未必熟悉的地方，讲位置时用 make_map 做地图（view 选视野，highlight 给相关国家着色，pins 写要标的地点），再用 map 画面，一步标出一个地点，6 秒左右；一批最多两张，不是每条都要。第一次讲到一位关键人物、又有他的照片时，可以用 person 人物卡（image 写照片编号，name 姓名，identity 身份，points 二到四条、一步一条），一批最多一张。"
    , "6. 进提要的稿件另写一句 teaser（不超过 30 字）：一句完整的陈述，说谁做了什么，不设问，不卖关子。"
    , "7. 字幕与画面上不写链接；称谓与措辞按写作规范，例如“中国台湾”“中国香港”“朝鲜”。"
    , "8. 拿不准的句子先用 check_speech 查。最后调用一次 submit_segment 交稿；没有通过检查时按问题清单逐条改正后重交。"
    , ""
    , "画面模板目录（data 的字段以它为准）："
    , catalogFor studio.catalog (briefTemplates <> ["brief-list"])
    ]
      <> policyLines env.config
      <> ["", studio.guide, "", env.style]
 where
  cfg = env.config.video.briefing

writerPrompt :: Edition -> Text -> Shelf -> [Text] -> Map.Map Text () -> Batch -> Text
writerPrompt edition theme shelf teaserIds reserveSet (Batch label offset segments) =
  T.unlines $
    [ "今天是 " <> editionDate edition.day <> "。今日主线：" <> theme
    , "这一批是“" <> label <> "”，各段与稿件如下。"
    , ""
    ]
      <> concatMap segmentText segments
      <> [ "交稿时：" <> T.intercalate "；" (map instructions segments) <> "。" ]
 where
  index = articleIndex edition
  gallery = shelf.gallery
  segmentText (Segment _ name entries) =
    ["## " <> name <> "（" <> tshow (length entries) <> " 条）", ""]
      <> concat (zipWith (entryText name) [offset + 1 ..] entries)
  entryText name k entry =
    let p = entryPick entry
        kind = case entry of
          Story _ -> "约 " <> tshow (round p.seconds :: Int) <> " 秒，约 " <> tshow (round (p.seconds * 4.3) :: Int) <> " 字" <> (if p.articleId `elem` teaserIds then "；进提要，另写一句 teaser" else "")
          Brief _ -> (if Map.member p.articleId reserveSet then "候补快讯，" else "") <> "约 " <> tshow (round p.seconds :: Int) <> " 秒，一两句"
     in case Map.lookup p.articleId index of
          Nothing -> []
          Just (board, a) ->
            [ "### " <> p.articleId <> "（" <> name <> "第 " <> tshow k <> " 条，" <> kind <> "）"
            , if T.null p.angle then "" else "角度：" <> p.angle
            , case (entry, Map.findWithDefault [] p.articleId gallery) of
                (Brief _, _) -> "快讯，不配图"
                (Story _, []) -> "没有配图" <> (if null a.sources then "" else "；来源网页：" <> T.intercalate "、" (map (.url) (take 2 a.sources)))
                (Story _, pictures) -> T.intercalate "\n" ("可用配图：" : ["- " <> line | (_, line) <- pictures])
            , case (entry, Map.findWithDefault [] p.articleId shelf.footage) of
                (Story _, clips@(_ : _)) -> T.intercalate "\n" ("可用实拍（新闻视频放在第一个镜头；署名“维基共享资源”的是地点与背景的资料画面，放在讲背景、地点的地方，不当作当天的现场；低清的用 tv；cuts 写 clip 与 shot）：" : ["- " <> clipLine c | c <- clips])
                _ -> ""
            , case (entry, Map.findWithDefault [] p.articleId shelf.originals) of
                (Story _, texts@(_ : _)) -> T.intercalate "\n" ("可以用 source-card 逐字摘录的原文（只能从这里摘）：" : concat [["[" <> key <> "] " <> media, clip 1200 t] | (key, media, t) <- texts])
                _ -> ""
            , articleText board a
            ]
  instructions (Segment _ name entries) = case entries of
    Brief _ : _ -> "“" <> name <> "”段的稿件写进 briefs（text 是快讯列表上的一句标题，不超过 24 字；place 写地点，不超过 6 字；lines 是配音，一两句）"
    _ -> "“" <> name <> "”段的稿件写进 stories（每条写 shots，进提要的写 teaser）"

segmentTool :: Env -> Studio -> Shelf -> [Text] -> Map.Map Text () -> Batch -> IORef (Maybe [Written]) -> LT.AgentTool Submission
segmentTool env studio shelf teaserIds reserveSet (Batch _ _ segments) slot =
  L.agentTool
    "submit_segment"
    "提交这一批的播音稿与镜头。没有通过检查时会返回问题清单，改正后重新提交。"
    (L.jsonParams schema)
    \_ submission0 _ _ -> do
      known <- readIORef studio.clips
      texts <- readIORef studio.sources
      -- 实拍画面的镜头：只能用列给这条稿件的片段与能用的镜头，类型按看片的判断填。
      let fixedStories =
            [ (i, teaser, shots', concat problems')
            | (i, teaser, shots) <- submission0.storyInputs
            , let allowed = Set.fromList (map (.key) (Map.findWithDefault [] i shelf.footage))
                  results = [(shot{shotData = d}, ps) | shot <- shots, let (d, ps) = fillCuts known allowed shot.shotTemplate shot.shotData]
                  shots' = map fst results
                  problems' = [[i <> "：" <> p | p <- ps] | (_, ps) <- results]
            ]
          submission = submission0{storyInputs = [(i, t, sh) | (i, t, sh, _) <- fixedStories]}
          cutProblems = concat [ps | (_, _, _, ps) <- fixedStories]
          -- 原文卡摘录的原文补进出处，真真按出处核对原文片段。
          originalsOf i = [(k, t) | (k, _, _) <- Map.findWithDefault [] i shelf.originals, Just t <- [Map.lookup k texts]]
          written = [w{stories = [(i, t, map (citeOriginals (originalsOf i)) sc) | (i, t, sc) <- w.stories]} | seg <- segments, let w = toWritten submission seg]
          cardProblems =
            concat
              [ sourceCardProblems (map snd (originalsOf i)) sc
              | w <- written
              , (i, _, storyScenes) <- w.stories
              , sc <- storyScenes
              ]
          cardCount = length [() | w <- written, (_, _, sc) <- w.stories, c <- sc, c.template == "source-card"]
          cardLimit = ["这一批用了 " <> tshow cardCount <> " 张 source-card（原文卡），一批最多一张：只留原话或关键数字最有分量的一条，其余改回 story 等画面" | cardCount > 1]
          structural = structureProblems submission <> cutProblems <> cardProblems <> cardLimit
          -- 提要句不进这一段的画面，但同样要查播音稿与句中数字。
          teaserProbe =
            -- 文字卡的文字各不相同，免得质量提示把这几张探针当成“相同的主持卡”。
            [ scene ("teaser-" <> i) "anchor" (object ["section" .= ("提要" :: Text), "text" .= fitText 60 (T.strip t)]) [Line{voice = "anchor", text = T.strip t, step = 1, refs = [i], pause = Nothing}]
            | (i, Just t, _) <- submission.storyInputs
            , not (T.null (T.strip t))
            ]
          scenes = concatMap writtenScenes written
          check = checkScenes studio (pacingLimit env.config.video.briefing.maxSceneSeconds) True
      -- 提要的探针另查：放在这一段的画面后面，会被质量提示当成连着的文字卡。
      (checked, probed) <-
        if null structural
          then (\(a, b) -> (Just a, b)) <$> concurrently (check scenes) (if null teaserProbe then pure Nothing else Just <$> check teaserProbe)
          else pure (Nothing, Nothing)
      let probeProblems = maybe [] (\c -> [p | p <- c.problems, not (any (`T.isPrefixOf` p) (map hintLine c.returnedLint))]) probed
          problems = structural <> pictureProblems written <> numberProblems written <> styleProblems written <> probeProblems <> maybe [] (\c -> c.problems <> lengthProblems c written <> runProblems c written <> tailProblems c written <> cardShareProblems c written) checked
      case problems of
        [] -> do
          writeIORef slot (Just written)
          pure (stopResult "已收到这一批。")
        _ -> pure (problemsResult problems)
 where
  storyIds = [p.articleId | Segment _ _ es <- segments, Story p <- es]
  briefIds = [p.articleId | Segment _ _ es <- segments, Brief p <- es]
  pickOf i = headMaybe [entryPick e | Segment _ _ es <- segments, e <- es, (entryPick e).articleId == i]
  structureProblems s =
    [ "没有写 " <> i <> " 的镜头（stories）" | i <- storyIds, i `notElem` [a | (a, _, _) <- s.storyInputs] ]
      <> [ "没有写 " <> i <> " 的快讯（briefs）" | i <- briefIds, i `notElem` [a | (a, _, _, _) <- s.briefInputs] ]
      <> [ i <> " 不在这一批的稿件里" | i <- [a | (a, _, _) <- s.storyInputs] <> [a | (a, _, _, _) <- s.briefInputs], i `notElem` storyIds <> briefIds ]
      <> [ i <> " 是快讯，写进 briefs" | (i, _, _) <- s.storyInputs, i `elem` briefIds ]
      <> [ i <> " 进提要，要写 teaser（一句，不超过 30 字）" | (i, t, _) <- s.storyInputs, i `elem` teaserIds, maybe True (T.null . T.strip) t ]
      <> [ i <> " 的 teaser 有 " <> tshow (T.length t) <> " 字，不超过 30 字" | (i, Just t, _) <- s.storyInputs, T.length t > 30 ]
      <> [ i <> " 至少要有一个镜头" | (i, _, shots) <- s.storyInputs, null shots ]
      <> [ "快讯 " <> i <> " 的配音要一两句" | (i, _, _, ls) <- s.briefInputs, null ls || length ls > 3 ]
  -- 配音里的数字（引语不算，日期、年份也算）：大约每 15 秒一个，至少允许两个。
  numberProblems written =
    [ i <> " 的配音里有 " <> tshow n <> " 个数字（日期、年份也算），这条约 " <> tshow (round p.seconds :: Int) <> " 秒，不超过 " <> tshow limit <> " 个：只留观众要记住的，日期能说“昨天”“本周”就不报几月几日，其余改成“近一半”这样的说法或交给数字卡"
    | w <- written
    , (i, _, scenes) <- w.stories
    , Just p <- [pickOf i]
    , let n = length [d | sc <- scenes, l <- sc.sentences, l.voice /= "quote", d <- T.split (\c -> not (isDigit c || c == '.')) l.text, T.any isDigit d]
          limit = max 2 (round (p.seconds / 15) :: Int)
    , n > limit
    ]
  -- 读起来碎不碎、问句多不多（引语不算）。
  styleProblems written =
    concat [passageProblems (i <> " 的配音") [[l.text | l <- sc.sentences, l.voice /= "quote"] | sc <- scenes] | w <- written, (i, _, scenes) <- w.stories]
      <> questionProblems "这一批的配音" 1 ([l.text | w <- written, sc <- writtenScenes w, l <- sc.sentences, l.voice /= "quote"] <> [t | w <- written, (_, Just t, _) <- w.stories])
  gallery = shelf.gallery
  -- 有配图的稿件必须有照片画面（E1）；有实拍的必须用实拍。
  pictureProblems written =
    [ i <> " 有配图（" <> T.intercalate "、" (map fst pictures) <> "），至少要有一个 story 照片画面"
    | w <- written
    , (i, _, scenes) <- w.stories
    , let pictures = Map.findWithDefault [] i gallery
    , not (null pictures)
    , not (any ((`elem` pictureTemplates) . (.template)) scenes)
    ]
      <> [ i <> " 有可用实拍（" <> T.intercalate "、" (map (.key) clips) <> "），第一个镜头要用 footage（低清的用 tv）"
         | w <- written
         , (i, _, scenes) <- w.stories
         , let clips = filter (not . stockClip) (Map.findWithDefault [] i shelf.footage)
         , not (null clips)
         , case scenes of
             first : _ -> first.template `notElem` ["footage", "tv"]
             [] -> True
         ]
  -- 文字卡的占比：有三张以上可用的图或实拍时，一条稿件里主持卡、数字卡、引语卡合计不超过三分之一。
  cardShareProblems checked written =
    [ i <> " 的文字卡（" <> T.intercalate "、" (nub [sc.template | sc <- scenes, isCard sc]) <> "）约 " <> tshow (round cards :: Int) <> " 秒，占这条的 " <> tshow (round (100 * cards / total) :: Int) <> "%，不超过三分之一：把要点改成照片画面加 keyword 关键词，数字放进 footage 的 figure，或多分几步换图"
    | w <- written
    , (i, _, scenes) <- w.stories
    , length (Map.findWithDefault [] i gallery) + 2 * length (Map.findWithDefault [] i shelf.footage) >= 3
    , let secs sc = Map.findWithDefault 0 sc.sceneId checked.seconds
          total = sum (map secs scenes)
          cards = sum [secs sc | sc <- scenes, isCard sc]
    , total > 0
    , cards > total / 3 + 3
    ]
   where
    isCard sc = sc.template `elem` ["anchor", "figures", "quote"] || (sc.template == "person" && not (visualScene sc))
  -- 连续的文字画面（E1）：这一批有图可用时，稿件的画面里连续文字不超过 45 秒（全片的目标是 60 秒，
  -- 段落转场与快讯列表也是文字画面，要留余地）。
  runProblems checked written =
    if any (\i -> not (null (Map.findWithDefault [] i gallery)) || not (null (Map.findWithDefault [] i shelf.footage))) storyIds
      then textRunProblems 45 checked.seconds [sc | w <- written, (_, _, scenes) <- w.stories, sc <- scenes]
      else []
  -- 各版要点后面是段落转场与快讯列表（都是文字画面）：这一批最后一条稿件有图时，最后的文字画面不超过 15 秒。
  tailProblems checked written =
    case reverse [(i, scenes) | w <- written, w.key == "boards", (i, _, scenes) <- w.stories] of
      (i, scenes) : _
        | not (null (Map.findWithDefault [] i gallery))
        , final : _ <- reverse scenes
        , not (visualScene final)
        , (x, _, _) : _ <- reverse (textRuns checked.seconds scenes)
        , x > 15 ->
            [i <> " 是这一批最后一条，后面接着快讯列表（文字画面）：最后约 " <> tshow (round x :: Int) <> " 秒都是文字画面，把照片画面挪到最后，或最后的文字画面不超过 15 秒"]
      _ -> []
  lengthProblems checked written =
    [ i <> " 的配音约 " <> tshow (round got :: Int) <> " 秒，分配的是 " <> tshow (round p.seconds :: Int) <> " 秒，" <> (if got > p.seconds then "请删减" else "请补充")
    | w <- written
    , (i, _, scenes) <- w.stories
    , Just p <- [pickOf i]
    , let got = sceneSeconds checked scenes
    , abs (got - p.seconds) > max 4 (0.2 * p.seconds)
    ]
      <> [ "快讯 " <> b.articleId <> " 的配音有 " <> tshow got <> " 字，超过 " <> tshow (briefChars cfg) <> " 字（列表上的一条停留太久），请删短"
         | w <- written
         , b <- w.briefItems
         , let got = T.length (T.concat b.spoken)
         , got > briefChars cfg
         ]
  cfg = env.config.video.briefing
  toWritten s (Segment key name entries) =
    let stories =
          [ (i, teaser, zipWith (\k shot -> setItem i (shotScene "anchor" [i] (i <> "-" <> tshow k) shot)) [1 :: Int ..] shots)
          | Story p <- entries
          , (i, teaser, shots) <- s.storyInputs
          , i == p.articleId
          ]
        briefItems =
          [ BriefItem{articleId = i, headline = T.strip t, place = T.strip pl, spoken = map T.strip ls, isReserve = Map.member i reserveSet}
          | Brief p <- entries
          , (i, t, pl, ls) <- s.briefInputs
          , i == p.articleId
          ]
     in Written
          { key
          , name
          , headlines = [t | (_, _, scenes) <- stories, Just t <- [storyTitle scenes]] <> [b.headline | b <- briefItems, not b.isReserve]
          , stories
          , briefItems
          , fallback = False
          }
  storyTitle scenes = case [t | sc <- scenes, sc.template == "story", Object o <- [sc.payload], Just (String t) <- [KeyMap.lookup "title" o]] of
    t : _ -> Just t
    [] -> Nothing
  schema =
    objectOf
      ( []
          <> [ ( "stories"
               , S.Required
                   ( arrayOf
                       ( objectOf
                           [ ("article_id", S.Required (stringField "稿件编号"))
                           , ("teaser", S.Optional (stringField "提要句，进提要的稿件才写，不超过 30 字"))
                           , ("shots", S.Required (arrayOf (shotSchema briefTemplates ["anchor", "quote"] False) 1 "镜头，按先后"))
                           ]
                       )
                       1
                       "写成镜头的稿件"
                   )
               )
             | not (null storyIds)
             ]
          <> [ ( "briefs"
               , S.Required
                   ( arrayOf
                       ( objectOf
                           [ ("article_id", S.Required (stringField "稿件编号"))
                           , ("text", S.Required (stringField "快讯列表上的一句标题，不超过 24 字"))
                           , ("place", S.Optional (stringField "地点，不超过 6 字"))
                           , ("lines", S.Required (arrayOf (stringField "一句配音") 1 "配音，一两句"))
                           ]
                       )
                       1
                       "快讯"
                   )
               )
             | not (null briefIds)
             ]
      )

-- | 一段写成的画面：段落转场、稿件的镜头、快讯列表。用于检查与拼片。
writtenScenes :: Written -> [Scene]
writtenScenes w =
  [introScene w]
    <> concat [scenes | (_, _, scenes) <- w.stories]
    <> briefScenes w

-- | 段落转场（真真的 segment）：2～3 秒，没有配音，列出本段的几条标题（每条不超过 20 字的才列）。
introScene :: Written -> Scene
introScene w = scene ("seg-" <> w.key) "segment" (object (["name" .= w.name] <> ["headlines" .= shown | not (null shown)])) []
 where
  shown = take 4 [h | h <- w.headlines, T.length h <= 20]

{- | 快讯列表：一个画面最多五条，多了分成两个画面，第二个可删（时长超了先删）；候补另成一个画面。
-}
briefScenes :: Written -> [Scene]
briefScenes w =
  zipWith3 make [1 :: Int ..] (chunks regular) [0, 4]
    <> [setReserve (make (9 :: Int) reserved 0) | length reserved >= 2]
 where
  regular = [b | b <- w.briefItems, not b.isReserve]
  reserved = [b | b <- w.briefItems, b.isReserve]
  chunks xs
    | length xs <= 5 = [xs | length xs >= 2]
    | otherwise = let half = (length xs + 1) `div` 2 in [take half xs, drop half xs]
  make k items priority =
    setPriority priority (scene ("briefs-" <> tshow k) "brief-list" (object ["title" .= ("快讯" :: Text), "items" .= [object (["text" .= b.headline] <> ["place" .= b.place | not (T.null b.place)]) | b <- items]]) (concat (zipWith lines' [1 ..] items)))
  lines' k b = [Line{voice = "anchor", text = t, step = k, refs = [b.articleId], pause = Nothing} | t <- b.spoken]

{- | 导语直读（A2 的退路）：每条稿件从导语读起、接着读正文，读满分配的秒数，有图时先配照片；
快讯读导语的第一句。
-}
leadFallback :: Edition -> Map.Map Text [(Text, Text)] -> [Text] -> Map.Map Text () -> [Segment] -> [Written]
leadFallback edition gallery teaserIds reserveSet segments =
  [ Written
      { key
      , name
      , headlines = [fitText 20 a.headline | Story p <- entries, Just (_, a) <- [Map.lookup p.articleId index]]
      , stories =
          [ (p.articleId, if p.articleId `elem` teaserIds then Just (fitText 30 a.headline) else Nothing, leadScenes name p.seconds (map fst (Map.findWithDefault [] p.articleId gallery)) a)
          | Story p <- entries
          , Just (_, a) <- [Map.lookup p.articleId index]
          ]
      , briefItems =
          [ BriefItem{articleId = a.articleId, headline = clip 24 a.headline, place = clip 6 (cityOf a.dateline), spoken = take 1 (sentencesOf a.lead), isReserve = Map.member a.articleId reserveSet}
          | Brief p <- entries
          , Just (_, a) <- [Map.lookup p.articleId index]
          ]
      , fallback = True
      }
  | Segment key name entries <- segments
  ]
 where
  index = articleIndex edition

{- | 一条稿件读满分配的秒数（导语，接着是正文），每组约 40 字以内（一步不超过 12 秒，免得画面长时间不动）。
有图时前三组是一个照片画面（每步换一张图），其余每组一张文字卡，文字卡上是这一组的第一句。
-}
leadScenes :: Text -> Double -> [Text] -> Article -> [Scene]
leadScenes section seconds pictures a =
  map (setItem a.articleId) $
    [ scene (a.articleId <> "-1") "story" (object (["title" .= fitText 14 a.headline, "image" .= first] <> ["images" .= [object ["image" .= i] | i <- more] | not (null more)])) (concat (zipWith spoken [1 ..] shown))
    | first : rest <- [pictures]
    , let more = take (length shown - 1) rest
    ]
      <> [ scene (a.articleId <> "-" <> tshow k) "anchor" (object ["section" .= fitText 10 section, "text" .= fitText 60 (case (k, group) of (1, _) -> a.headline; (_, g : _) -> g; _ -> a.headline)]) (spoken 1 group)
         | (k, group) <- zip [(if null pictures then 1 else 2) :: Int ..] plain
         ]
 where
  groups = grouped (concatMap (splitLong 40) (takeChars (round (seconds * 4.2)) (concatMap sentencesOf (a.lead : a.body))))
  (shown, plain) = if null pictures then ([], groups) else splitAt 3 groups
  spoken k group = [Line{voice = "anchor", text = t, step = k, refs = [a.articleId], pause = Nothing} | t <- group]
  takeChars :: Int -> [Text] -> [Text]
  takeChars _ [] = []
  takeChars n (x : xs)
    | n <= 0 = []
    | otherwise = x : takeChars (n - T.length x) xs
  -- 一句超过 40 字时在逗号、分号处断开，免得一步的配音太长（主持卡只能一步，照片画面一步不超过 12 秒）。
  splitLong :: Int -> Text -> [Text]
  splitLong n t
    | T.length t <= n = [t]
    | otherwise = foldr merge [] (clauses t)
   where
    merge c [] = [c]
    merge c (x : xs)
      | T.length c + T.length x <= n = (c <> x) : xs
      | otherwise = c : x : xs
  clauses t = case T.break (`elem` ("，；：" :: String)) t of
    (before, rest) | Just (mark, after) <- T.uncons rest, not (T.null after) -> T.snoc before mark : clauses after
    _ -> [t]
  grouped = foldr add []
  add s [] = [[s]]
  add s (g : gs)
    | T.length (T.concat (s : g)) <= 40 = (s : g) : gs
    | otherwise = [s] : g : gs

--------------------------------------------------------------------------------
-- 评论与预告
--------------------------------------------------------------------------------

data Closing = Closing
  { commentary :: Maybe Scene
  , preview :: [Text]
  , previewTitle :: Text
  -- ^ 预告画面的屏幕标题（不超过 14 字）。
  }

data ClosingInput = ClosingInput
  { title :: Text
  , points :: [Text]
  , spoken :: [LineInput]
  , previewLines :: [Text]
  , previewTitle :: Maybe Text
  }

instance FromJSON ClosingInput where
  parseJSON = withObject "ClosingInput" \o ->
    ClosingInput <$> o .: "title" <*> o .: "points" <*> o .: "lines" <*> o .:? "preview" .!= [] <*> o .:? "preview_title"

runClosing :: Env -> Studio -> Edition -> IO (Closing, StepReport)
runClosing env studio edition = case edition.opinions of
  [] -> pure (Closing Nothing (programPreview edition) defaultPreviewTitle, stepReport "video.briefing.closing" "简报：本期没有评论，不做评论段。" noRun [] Null)
  opinion : _ -> do
    let cfg = env.config.video.briefing
        attempt model = do
          slot <- newIORef Nothing
          let tools = [checkSpeechTool studio "anchor", compiled (closingTool env studio edition opinion slot)]
          runAgent env Limits{turns = cfg.maxTurns, minutes = cfg.timeoutMinutes} "简报·评论与预告" model (closingSystem env studio) tools (closingPrompt edition opinion) "你还没有调用 submit_closing。请现在调用 submit_closing 交稿。" slot
    (run, problems) <- withFallback env "简报·评论与预告" attempt (const [])
    let closing = fromMaybe (Closing (Just (commentaryFallback opinion)) (programPreview edition) defaultPreviewTitle) run.value
        summary = case run.value of
          Just _ -> "简报撰稿（评论与预告）：" <> run.modelName <> "。"
          Nothing -> "简报撰稿（评论与预告）：未能交稿，按评论的标题与首句生成。"
    pure (closing, stepReport "video.briefing.closing" summary run problems Null)
 where
  noRun = Run{value = Nothing :: Maybe (), modelName = "", inputTokens = 0, outputTokens = 0, failure = Nothing}

closingSystem :: Env -> Studio -> Text
closingSystem env studio =
  T.unlines $
    [ "你是幻想乡新闻社《東亞視界》视频部的撰稿，为电视新闻简报写末尾的两段：本报评论与深度报告预告。主播的角色是 anchor。"
    , ""
    , "1. 本报评论：用 commentary 画面转述本期本报评论的论点。title 写评论标题（不超过 20 字，可以压缩原标题）；points 写 1 到 3 条论点（每条不超过 40 字）；lines 是主播的配音，约 " <> tshow (round (2 * cfg.maxSceneSeconds) :: Int) <> " 秒、" <> tshow (2 * stepChars cfg) <> " 字以内，分两步：第 1 步的句子 step 写 1，第 2 步写 2，每一步合计不超过约 " <> tshow (stepChars cfg) <> " 字（" <> tshow (round cfg.maxSceneSeconds :: Int) <> " 秒，画面不能长时间不动）。第一句说明这是本报评论员文章的观点，例如“本报今天发表评论员文章认为……”。写成连贯的长句，长句可以在逗号处分成两行、后一行写第 2 步。只转述评论自己的论点与理由，不另立论，不加评论没有的事实。"
    , "2. 预告（preview）：一两句陈述，说随后播出的深度报告讲什么事、从哪里讲起，约 10 秒，不设问，不卖关子；preview_title 是预告画面上的一句标题，不超过 14 字。"
    , "按后面附的播音稿规范写。最后调用 submit_closing 交稿；没有通过检查时改正后重交。"
    , ""
    , catalogFor studio.catalog ["commentary"]
    ]
      <> policyLines env.config
      <> ["", studio.guide, "", env.style]
 where
  cfg = env.config.video.briefing

closingPrompt :: Edition -> Opinion -> Text
closingPrompt edition opinion =
  T.unlines $
    [ "本报评论（" <> opinion.column <> "，" <> opinion.byline <> "）：" <> opinion.title
    , ""
    ]
      <> opinion.paragraphs
      <> [""]
      <> case edition.features of
        f : _ -> ["深度报告的议题：" <> f.headline, f.summary]
        [] -> ["本期没有深度报告，preview 留空。"]

closingTool :: Env -> Studio -> Edition -> Opinion -> IORef (Maybe Closing) -> LT.AgentTool ClosingInput
closingTool env studio edition opinion slot =
  L.agentTool
    "submit_closing"
    "提交本报评论的画面与配音，以及深度报告的预告。"
    (L.jsonParams schema)
    \_ input _ _ -> do
      let ls = map (.lineText) input.spoken <> input.previewLines
          commentaryScene = (shotScene "anchor" ["O1"] "commentary" ShotInput{shotTemplate = "commentary", shotData = object ["title" .= input.title, "points" .= input.points], shotMotion = Nothing, shotLines = input.spoken})
          previewTitle = maybe defaultPreviewTitle T.strip input.previewTitle
          previewScene = scene "preview" "anchor" (object ["section" .= ("预告" :: Text), "text" .= previewTitle]) [Line{voice = "anchor", text = t, step = 1, refs = [], pause = Nothing} | t <- input.previewLines]
          scenes = commentaryScene : [previewScene | not (null input.previewLines)]
      addSources studio (Map.singleton "O1" (T.unlines (opinion.title : opinion.paragraphs)))
      checked <- checkScenes studio (pacingLimit env.config.video.briefing.maxSceneSeconds) True scenes
      let got = sceneSeconds checked [commentaryScene]
          problems =
            checked.problems
              <> questionProblems "评论与预告" 0 ls
              <> ["评论的配音约 " <> tshow (round got :: Int) <> " 秒，应在 14 到 " <> tshow (round (2 * cfg.maxSceneSeconds + 2) :: Int) <> " 秒之间（两步，每步不超过 " <> tshow (round cfg.maxSceneSeconds :: Int) <> " 秒）" | got < 14 || got > 2 * cfg.maxSceneSeconds + 2]
              <> ["本期有深度报告，要写 preview" | not (null edition.features), null input.previewLines]
              <> ["preview_title 有 " <> tshow (T.length previewTitle) <> " 字，不超过 14 字" | T.length previewTitle > 14]
      case problems of
        [] -> do
          writeIORef slot (Just Closing{commentary = Just commentaryScene, preview = input.previewLines, previewTitle})
          pure (stopResult "已收到。")
        _ -> pure (problemsResult problems)
 where
  schema =
    objectOf
      [ ("title", S.Required (stringField "评论标题，不超过 20 字"))
      , ("points", S.Required (arrayOf (stringField "一条论点，不超过 40 字") 1 "论点，1 到 3 条"))
      , ("lines", S.Required (arrayOf (objectOf [("text", S.Required (stringField "一句配音")), ("step", S.Optional (intField "第几步（1 或 2）" 1 2))]) 1 "配音，约 40 秒"))
      , ("preview", S.Optional (arrayOf (stringField "一句") 0 "深度报告预告，一两句"))
      , ("preview_title", S.Optional (stringField "预告画面上的标题，不超过 14 字"))
      ]
  cfg = env.config.video.briefing

-- | 评论的退路：第一步读标题，第二步读各段首句里最短的一句（太长的不读）。
commentaryFallback :: Opinion -> Scene
commentaryFallback opinion =
  scene
    "commentary"
    "commentary"
    (object ["title" .= clip 20 opinion.title, "points" .= map (clip 40) (take 2 points)])
    ( Line{voice = "anchor", text = "本报今天发表评论员文章，题目是" <> opinion.title <> "。", step = 1, refs = [], pause = Nothing}
        : [Line{voice = "anchor", text = p, step = 2, refs = ["O1"], pause = Nothing} | p <- take 1 (sortOn T.length short)]
    )
 where
  points = concatMap (take 1 . sentencesOf) opinion.paragraphs
  short = [p | p <- points, T.length p <= 55]

defaultPreviewTitle :: Text
defaultPreviewTitle = "随后：深度报告"

programPreview :: Edition -> [Text]
programPreview edition = case edition.features of
  f : _ -> ["随后播出的深度报告，关注" <> clip 30 f.headline <> "。"]
  [] -> []

--------------------------------------------------------------------------------
-- 拼片（A3）
--------------------------------------------------------------------------------

assemble :: Env -> Edition -> Rundown -> Maybe Text -> [Written] -> Closing -> Text -> Storyboard
assemble env edition rundown frontPage segments closing credit =
  Storyboard
    { boardId = "briefing"
    , title = "東亞視界 · " <> cfg.program
    , date = T.pack (show edition.day)
    , program = cfg.program
    , target = cfg.targetMinutes * 60
    , tolerance = cfg.tolerance
    , adjustSpeed = False
    , maxScene = boardLimit cfg.maxSceneSeconds
    , chapters =
        [("片头", "opening")]
          <> [(w.name, firstId (writtenScenes w)) | w <- segments, not (null (writtenScenes w))]
          <> [("评论", "commentary") | isJust closing.commentary]
          <> [("结束", if null closing.preview then "outro" else "preview")]
    , assets = Map.empty
    , scenes =
        [opening]
          <> frontScenes
          <> [teaserScene | not (null teaserItems)]
          <> concatMap writtenScenes segments
          <> maybe [] pure closing.commentary
          <> [previewScene | not (null closing.preview)]
          <> [outro]
    }
 where
  cfg = env.config.video.briefing
  index = articleIndex edition
  spokenLine t = Line{voice = "anchor", text = t, step = 1, refs = [], pause = Nothing}
  dateText = T.pack (formatTime defaultTimeLocale "%-m月%-d日" edition.day)
  weekday = T.pack ["一二三四五六日" !! (read (formatTime defaultTimeLocale "%u" edition.day) - 1)]
  -- 片头只说一句（片头画面不动，长了就是静止画面）；日期放到头版画面上说，没有头版时另起一张卡。
  todayLine = "今天是" <> dateText <> "，星期" <> weekday <> "。"
  opening =
    scene
      "opening"
      "opening"
      (object ["program" .= cfg.program, "subtitle" .= ("星期" <> weekday)])
      [spokenLine ("各位观众早上好，这里是東亞視界" <> cfg.program <> "。本节目由人工智能生成。")]
  -- 头版画面只有一步：日期加主线（连同两句后面的停顿）超过一步的上限时，主线另起一张大字卡。
  frontScenes
    | fromIntegral (T.length todayLine + T.length themeLine) / 4.2 + 1 <= boardLimit cfg.maxSceneSeconds - 0.5 = [todayScene [todayLine, themeLine]]
    | otherwise =
        [ todayScene [todayLine]
        , scene "theme" "anchor" (object ["section" .= ("今日主线" :: Text), "text" .= fitText 60 (T.strip rundown.theme)]) [spokenLine themeLine]
        ]
  todayScene ls = case frontPage of
    Just _ -> scene "front" "front-page" (object ["page" .= frontPage, "caption" .= ("本期头版" :: Text)]) (map spokenLine ls)
    Nothing -> scene "front" "anchor" (object ["section" .= ("今天" :: Text), "text" .= (dateText <> " 星期" <> weekday)]) (map spokenLine ls)
  -- 今日主线：编导写的一句话，主播报完日期直接说；没有时照旧引出提要。
  themeLine = case T.strip rundown.theme of
    "" -> "先来看今天报纸的主要内容。"
    t -> if T.last t `elem` ("。！？" :: String) then t else t <> "。"
  storyTeasers = [(i, t, scenes) | w <- segments, (i, Just t, scenes) <- w.stories, i `elem` rundown.teasers, not (T.null (T.strip t))]
  imageUses = Map.fromListWith (+) [(t, 1 :: Int) | w <- segments, (_, _, scenes) <- w.stories, s <- scenes, t <- payloadStrings s.payload, isImage t]
  isImage t = "img-" `T.isPrefixOf` t || "web-" `T.isPrefixOf` t
  -- 提要的缩略图：这条稿件镜头里的第一张图，没有时用本报的配图；全片已经用了两次的不再用。
  teaserItems =
    [ (t, i, image)
    | teaserId <- rundown.teasers
    , (i, t, scenes) <- take 1 [x | x@(j, _, _) <- storyTeasers, j == teaserId]
    , let candidates =
            [u | s <- scenes, u <- payloadStrings s.payload, isImage u]
              <> [("img-" <> i) | Just (_, a) <- [Map.lookup i index], isJust a.image]
          image = case candidates of
            c : _ | Map.findWithDefault 0 c imageUses <= 1 -> Just c
            _ -> Nothing
    ]
  teaserScene =
    scene
      "teasers"
      "teasers"
      (object ["items" .= [object (["text" .= t] <> ["image" .= img | Just img <- [image]]) | (t, _, image) <- teaserItems]])
      [Line{voice = "anchor", text = t, step = k, refs = [i], pause = Nothing} | (k, (t, i, _)) <- zip [1 ..] teaserItems]
  -- 预告：深度报道有配图时用照片画面，没有时用文字卡。
  previewScene = case [f | f <- take 1 edition.features, isJust f.image] of
    _ : _ -> scene "preview" "story" (object ["title" .= fitText 14 closing.previewTitle, "image" .= ("img-F1" :: Text), "label" .= ("预告" :: Text)]) (map spokenLine closing.preview)
    [] -> scene "preview" "anchor" (object ["section" .= ("预告" :: Text), "text" .= fitText 60 closing.previewTitle]) (map spokenLine closing.preview)
  outro =
    scene
      "outro"
      "outro"
      (object ["text" .= ("感谢收看" :: Text), "notes" .= notes])
      [spokenLine ("以上就是今天的" <> cfg.program <> "。本节目由人工智能生成，感谢收看。")]
  storyCount = sum [length w.stories + length [b | b <- w.briefItems, not b.isReserve] | w <- segments]
  -- 配音、音乐与图片的说明由真真接在后面。
  notes =
    [ "内容取自《東亞視界》" <> dateText <> "的报纸，共 " <> tshow storyCount <> " 条稿件"
    , credit
    , "画面由程序合成；新闻图片取自各报道的原文网页"
    ]
  firstId = \case
    s : _ -> s.sceneId
    [] -> ""

--------------------------------------------------------------------------------
-- 辅助
--------------------------------------------------------------------------------

primaryRegion :: Article -> Text
primaryRegion a = T.strip (T.takeWhile (`notElem` ("、，,/" :: String)) a.region)

casualty :: Article -> Bool
casualty a = any (`T.isInfixOf` (a.headline <> a.lead)) ["死亡", "丧生", "遇难", "罹难", "伤亡", "受伤", "失踪", "死伤"]

duplicates :: [Text] -> [Text]
duplicates xs = Map.keys (Map.filter (> (1 :: Int)) (Map.fromListWith (+) [(x, 1) | x <- xs]))

headMaybe :: [a] -> Maybe a
headMaybe = \case
  x : _ -> Just x
  [] -> Nothing

-- | 按句号、问号、叹号分句，保留标点。
sentencesOf :: Text -> [Text]
sentencesOf t = filter (not . T.null) (map T.strip (go t))
 where
  go s
    | T.null s = []
    | otherwise =
        let (before, after) = T.break (`elem` ("。！？" :: String)) s
         in (before <> T.take 1 after) : go (T.drop 1 after)

-- | 电头里的城市：“东京12月10日”取“东京”。
cityOf :: Text -> Text
cityOf = T.takeWhile (\c -> c `notElem` ("0123456789" :: String))
