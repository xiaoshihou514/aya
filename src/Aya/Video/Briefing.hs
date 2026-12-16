{- | 新闻简报（需求 J2、A1～A3）：约十分钟，把当期报纸的要闻、各版要点、快讯、国际视野与本报评论
做成一档电视新闻。

1. 编导（A1）排串联单：每段选哪几篇稿件、各占多少秒，哪三条进提要，另给几条候补。
   程序检查编号、秒数、总时长、全报头条与伤亡灾害、地区分布；不合格时按默认模板排。
2. 撰稿（A2）按段分四批并行：要闻；各版要点；快讯与国际视野；评论与预告。每批交来每篇稿件的
   镜头（画面模板、数据与逐句配音）、本段开头的串词与提要句。程序检查字数、播音稿、画面与句中数字
   （见 "Aya.Video.Shots"）；不合格的一批改为导语直读。
3. 片头、头版、提要、结束语由程序生成（A3），拼成分镜。
-}
module Aya.Video.Briefing (makeBriefing) where

import Aya.Config (BriefingConfig (..), Config (..), VideoConfig (..))
import Aya.Edition
import Aya.Runtime
import Aya.Steps.Common (articleIndex, articleText, viewArticleTool)
import Aya.Types (Board (..))
import Aya.Video.Shots
import Control.Concurrent.Async (forConcurrently, wait, withAsync)
import Data.Aeson
import Data.IORef
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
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

-- | 一条稿件与分配的秒数。
data Pick = Pick
  { articleId :: Text
  , seconds :: Double
  }
  deriving stock (Show)

instance FromJSON Pick where
  parseJSON = withObject "Pick" \o -> Pick <$> o .: "article_id" <*> o .: "seconds"

instance ToJSON Pick where
  toJSON p = object ["article_id" .= p.articleId, "seconds" .= p.seconds]

data Rundown = Rundown
  { teasers :: [Text]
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
      <$> o .: "teasers"
      <*> o .: "top"
      <*> o .: "boards"
      <*> o .: "briefs"
      <*> o .: "world"
      <*> o .:? "reserves" .!= []

instance ToJSON Rundown where
  toJSON r = object ["teasers" .= r.teasers, "top" .= r.top, "boards" .= r.boards, "briefs" .= r.briefs, "world" .= r.world, "reserves" .= r.reserves]

-- | 各段的秒数范围：（段名，第一条的范围，其余各条的范围，条数范围）。
data Limits' = Limits' {lead :: (Double, Double), others :: (Double, Double), count :: (Int, Int)}

topLimits, boardLimits, briefLimits, worldLimits :: Limits'
topLimits = Limits'{lead = (60, 100), others = (35, 60), count = (3, 5)}
boardLimits = Limits'{lead = (25, 50), others = (25, 50), count = (3, 6)}
briefLimits = Limits'{lead = (6, 15), others = (6, 15), count = (5, 10)}
worldLimits = Limits'{lead = (20, 40), others = (20, 40), count = (1, 3)}

-- | 程序生成的部分（片头、头版与提要、四段串词、评论、预告与结束）大约占的秒数。
fixedSeconds :: Double
fixedSeconds = 8 + 30 + 4 * 6 + 25 + 16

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
        reserveBriefs = take 4 [r | r <- rundown.reserves, r `elem` known]
        batches =
          [ Batch "要闻" [Segment "top" "要闻" (map Story rundown.top)]
          , Batch "各版要点" [Segment "boards" "各版要点" (map Story rundown.boards)]
          , Batch "快讯与国际视野" [Segment "briefs" "快讯" (map Brief rundown.briefs <> [Brief (Pick r 9) | r <- reserveBriefs]), Segment "world" "国际视野" (map Story rundown.world)]
          ]
    results <- forConcurrently batches \batch -> runBatch env studio edition teaserSet (Map.fromList [(r, ()) | r <- reserveBriefs]) batch
    (closing, closingReport) <- wait closingJob
    let segments = concatMap fst results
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
    , "节目按先后分这几段："
    , "1. 片头、头版与提要（程序生成）：提要是本期最重要的三条，一条一句。"
    , "2. 要闻（top）：第一条是全报头条（60 到 100 秒），再选 2 到 4 条（各 35 到 60 秒）。"
    , "3. 各版要点（boards）：" <> T.intercalate "、" middleBoards <> "等版各选一条（各 25 到 50 秒），一般是该版头条，也可以换成本版更重要、更适合电视的一篇。"
    , "4. 快讯（briefs）：5 到 10 条，每条 6 到 15 秒，只说一两句。"
    , "5. 国际视野（world）：从" <> T.intercalate "、" outerBoards <> "版选 1 到 3 条（各 20 到 40 秒）。"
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
    , "· reserves：再挑 3 到 5 条简讯作候补，时长不够时补进快讯。"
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
  pick text = S.obj [("article_id", S.Required (S.strDesc "稿件编号")), ("seconds", S.Required (S.num S.defaultNumberOptions{S.numberAnnotations = annotated "秒数"}))] S.defaultObjectOptions{S.objAnnotations = annotated text}
  list text = S.arr (pick text) S.defaultArrOptions{S.arrAnnotations = annotated text}
  schema =
    objectOf
      [ ("teasers", S.Required (arrayOf (stringField "稿件编号") 1 "进提要的三条（稿件编号）"))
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
    { teasers = take 3 (map (.articleId) (top <> boards <> world))
    , top
    , boards
    , briefs = map (`Pick` 9) (take 8 briefIds)
    , world
    , reserves = take 4 (drop 8 briefIds)
    }
 where
  outerNames = [b.name | b <- config.boards, b.outer]
  (front, rest) = case edition.sections of
    s : more -> (s.articles, more)
    [] -> ([], [])
  top = zipWith (\k a -> Pick a.articleId (if k == 0 then 80 else 45)) [0 :: Int ..] (take 4 front)
  middle = [s | s <- rest, s.board `notElem` outerNames]
  boards = [Pick a.articleId 35 | s <- middle, a : _ <- [filter (not . isBrief) s.articles]]
  world = take 2 [Pick a.articleId 30 | s <- rest, s.board `elem` outerNames, a <- s.articles, not (isBrief a)]
  taken = map (.articleId) (top <> boards <> world)
  briefIds = map (.articleId) (sortOn (Down . (.importance)) [a | s <- edition.sections, a <- s.articles <> s.reserve, isBrief a, a.articleId `notElem` taken])

--------------------------------------------------------------------------------
-- 撰稿
--------------------------------------------------------------------------------

-- | 一批：名称与其中的几段。
data Batch = Batch Text [Segment]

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
  , transition :: [Text]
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
  { transitions :: [(Text, [Text])]
  , storyInputs :: [(Text, Maybe Text, [ShotInput])]
  , briefInputs :: [(Text, Text, Text, [Text])]
  }

instance FromJSON Submission where
  parseJSON = withObject "Submission" \o -> do
    ts <- o .:? "transitions" .!= []
    ss <- o .:? "stories" .!= []
    bs <- o .:? "briefs" .!= []
    Submission
      <$> mapM (withObject "transition" \t -> (,) <$> t .: "segment" <*> t .: "lines") ts
      <*> mapM (withObject "story" \s -> (,,) <$> s .: "article_id" <*> s .:? "teaser" <*> s .: "shots") ss
      <*> mapM (withObject "brief" \b -> (,,,) <$> b .: "article_id" <*> b .: "text" <*> b .:? "place" .!= "" <*> b .: "lines") bs

runBatch :: Env -> Studio -> Edition -> [Text] -> Map.Map Text () -> Batch -> IO ([Written], [StepReport])
runBatch env studio edition teaserIds reserveSet batch@(Batch label segments) = do
  let cfg = env.config.video.briefing
  imageBudget <- newIORef (if label == "要闻" then cfg.imageBudget else 0)
  let attempt model = do
        slot <- newIORef Nothing
        let tools =
              [viewArticleTool edition, checkSpeechTool studio "anchor"]
                <> [findImagesTool studio imageBudget | label == "要闻"]
                <> [compiled (segmentTool env studio teaserIds reserveSet batch slot)]
        runAgent env Limits{turns = cfg.maxTurns, minutes = cfg.timeoutMinutes} ("简报·" <> label) model (writerSystem env studio) tools (writerPrompt edition teaserIds reserveSet batch) "你还没有调用 submit_segment。请现在按要求写好这一批，调用 submit_segment 交稿。" slot
  (run, problems) <- withFallback env ("简报·" <> label) attempt (const [])
  written <- case run.value of
    Just w -> pure w
    Nothing -> pure (leadFallback edition teaserIds reserveSet segments)
  let summary = case run.value of
        Just _ -> "简报撰稿（" <> label <> "）：" <> tshow (sum [length w.stories + length w.briefItems | w <- written]) <> " 条，" <> run.modelName <> "。"
        Nothing -> "简报撰稿（" <> label <> "）：未能交稿，改为导语直读。"
  pure (written, [stepReport ("video.briefing." <> label) summary run problems Null])

writerSystem :: Env -> Studio -> Text
writerSystem env studio =
  T.unlines $
    [ "你是幻想乡新闻社《東亞視界》视频部的撰稿，为电视新闻简报《" <> cfg.program <> "》写播音稿并设计画面。主播的角色是 anchor；直接引语可以交给 quote 角色读。"
    , ""
    , "任务：把分配给你的稿件改写成播音稿，给每条设计镜头，再写本段开头的串词。"
    , ""
    , "写法："
    , "1. 按后面附的播音稿规范写给耳朵听，不照读报纸原文。每条的第一句就是这条新闻最重要的事实（导语），之后按倒金字塔展开。"
    , "2. 篇幅按分配的秒数写，大约每秒 4.3 个字，误差不超过 15%（程序按 20% 卡）。快讯每条只说一两句。"
    , "3. 事实只能来自所给稿件（标题、导语、主体、背景与来源说明）：数字、日期、人名、引语与稿件一致，不另加评论与判断。程序会逐句核对句中的数字，稿件里没有的数字会被退回。"
    , "4. 镜头：每条 1 到 3 个。有配图的稿件用 story（title 是屏幕标题，不超过 14 字；place 写地点，取电头里的城市；image 写配图编号）。关键数字可以加 figures 数字卡（value 写数字与单位，evidence 从稿件里逐字摘出含这个数字的一段）；分量重的直接引语可以用 quote 引语卡（evidence 同样逐字摘自稿件，读引语的那一句 voice 写 quote）。没有配图的稿件用 anchor 文字卡（section 写本段名，text 写这条新闻的要点），或者 figures、quote。"
    , "5. 画面节奏：一个画面每一步的配音不超过 " <> tshow (round cfg.maxSceneSeconds :: Int) <> " 秒，也就是同一步的几句合计不超过约 " <> tshow (floor (cfg.maxSceneSeconds * 3.8) :: Int) <> " 字。超过时把 story 分成 2 到 3 步（第 2、3 步换图，用 images 字段，句子写 step），或者拆成几个镜头。同一张图全片最多用两次（提要的缩略图也算一次）。"
    , "6. 进提要的稿件另写一句 teaser（不超过 30 字）。"
    , "7. 串词（transitions）：每段开头主持人说一两句，承上启下，例如“下面来看各版要点。”，不重复后面的导语。"
    , "8. 字幕与画面上不写链接；称谓与措辞按写作规范，例如“中国台湾”“中国香港”“朝鲜”。"
    , "9. 拿不准的句子先用 check_speech 查。最后调用一次 submit_segment 交稿；没有通过检查时按问题清单逐条改正后重交。"
    , ""
    , "画面模板目录（data 的字段以它为准）："
    , catalogFor studio.catalog ["story", "figures", "quote", "anchor", "brief-list"]
    ]
      <> policyLines env.config
      <> ["", studio.guide, "", env.style]
 where
  cfg = env.config.video.briefing

writerPrompt :: Edition -> [Text] -> Map.Map Text () -> Batch -> Text
writerPrompt edition teaserIds reserveSet (Batch label segments) =
  T.unlines $
    [ "今天是 " <> editionDate edition.day <> "。这一批是“" <> label <> "”，各段与稿件如下。"
    , ""
    ]
      <> concatMap segmentText segments
      <> [ "交稿时：transitions 给每段写一条串词（segment 写段名）；" <> T.intercalate "；" (map instructions segments) <> "。" ]
 where
  index = articleIndex edition
  segmentText (Segment _ name entries) =
    ["## " <> name <> "（" <> tshow (length entries) <> " 条）", ""]
      <> concat (zipWith (entryText name) [1 :: Int ..] entries)
  entryText name k entry =
    let p = entryPick entry
        kind = case entry of
          Story _ -> "约 " <> tshow (round p.seconds :: Int) <> " 秒，约 " <> tshow (round (p.seconds * 4.3) :: Int) <> " 字" <> (if p.articleId `elem` teaserIds then "；进提要，另写一句 teaser" else "")
          Brief _ -> (if Map.member p.articleId reserveSet then "候补快讯，" else "") <> "约 " <> tshow (round p.seconds :: Int) <> " 秒，一两句"
     in case Map.lookup p.articleId index of
          Nothing -> []
          Just (board, a) ->
            [ "### " <> p.articleId <> "（" <> name <> "第 " <> tshow k <> " 条，" <> kind <> "）"
            , case a.image of
                Just pic -> "可用配图：img-" <> a.articleId <> "（署名 " <> pic.credit <> "）"
                Nothing -> "没有配图" <> (if null a.sources then "" else "；来源网页：" <> T.intercalate "、" (map (.url) (take 2 a.sources)))
            , articleText board a
            ]
  instructions (Segment _ name entries) = case entries of
    Brief _ : _ -> "“" <> name <> "”段的稿件写进 briefs（text 是快讯列表上的一句标题，不超过 24 字；place 写地点，不超过 6 字；lines 是配音，一两句）"
    _ -> "“" <> name <> "”段的稿件写进 stories（每条写 shots，进提要的写 teaser）"

segmentTool :: Env -> Studio -> [Text] -> Map.Map Text () -> Batch -> IORef (Maybe [Written]) -> LT.AgentTool Submission
segmentTool env studio teaserIds reserveSet (Batch _ segments) slot =
  L.agentTool
    "submit_segment"
    "提交这一批的播音稿与镜头。没有通过检查时会返回问题清单，改正后重新提交。"
    (L.jsonParams schema)
    \_ submission _ _ -> do
      let written = [toWritten submission seg | seg <- segments]
          structural = structureProblems submission
          -- 提要句不进这一段的画面，但同样要查播音稿与句中数字。
          teaserProbe =
            [ scene ("teaser-" <> i) "anchor" (object ["section" .= ("提要" :: Text), "text" .= ("提要" :: Text)]) [Line{voice = "anchor", text = T.strip t, step = 1, refs = [i], pause = Nothing}]
            | (i, Just t, _) <- submission.storyInputs
            , not (T.null (T.strip t))
            ]
          scenes = concatMap writtenScenes written <> teaserProbe
      checked <- if null structural then Just <$> checkScenes studio (pacingLimit env.config.video.briefing.maxSceneSeconds) True scenes else pure Nothing
      let problems = structural <> maybe [] (\c -> c.problems <> lengthProblems c written) checked
      case problems of
        [] -> do
          writeIORef slot (Just written)
          pure (stopResult "已收到这一批。")
        _ -> pure (problemsResult problems)
 where
  storyIds = [p.articleId | Segment _ _ es <- segments, Story p <- es]
  briefIds = [p.articleId | Segment _ _ es <- segments, Brief p <- es]
  segmentNames = [n | Segment _ n _ <- segments]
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
      <> [ "没有写“" <> n <> "”段的串词（transitions）" | n <- segmentNames, n `notElem` map fst s.transitions || maybe True null (lookup n s.transitions) ]
  lengthProblems checked written =
    [ i <> " 的配音约 " <> tshow (round got :: Int) <> " 秒，分配的是 " <> tshow (round p.seconds :: Int) <> " 秒，" <> (if got > p.seconds then "请删减" else "请补充")
    | w <- written
    , (i, _, scenes) <- w.stories
    , Just p <- [pickOf i]
    , let got = sceneSeconds checked scenes
    , abs (got - p.seconds) > max 4 (0.2 * p.seconds)
    ]
      <> [ "快讯 " <> b.articleId <> " 的配音有 " <> tshow got <> " 字，超过 15 秒（约 64 字），请删短"
         | w <- written
         , b <- w.briefItems
         , let got = T.length (T.concat b.spoken)
         , got > 64
         ]
  toWritten s (Segment key name entries) =
    Written
      { key
      , name
      , transition = fromMaybe [] (lookup name s.transitions)
      , stories =
          [ (i, teaser, zipWith (\k shot -> setItem i (shotScene "anchor" [i] (i <> "-" <> tshow k) shot)) [1 :: Int ..] shots)
          | Story p <- entries
          , (i, teaser, shots) <- s.storyInputs
          , i == p.articleId
          ]
      , briefItems =
          [ BriefItem{articleId = i, headline = T.strip t, place = T.strip pl, spoken = map T.strip ls, isReserve = Map.member i reserveSet}
          | Brief p <- entries
          , (i, t, pl, ls) <- s.briefInputs
          , i == p.articleId
          ]
      , fallback = False
      }
  schema =
    objectOf
      ( [ ("transitions", S.Required (arrayOf (objectOf [("segment", S.Required (choice segmentNames "段名")), ("lines", S.Required (arrayOf (stringField "一句串词") 1 "串词，一两句"))]) 1 "每段开头的串词"))
        ]
          <> [ ( "stories"
               , S.Required
                   ( arrayOf
                       ( objectOf
                           [ ("article_id", S.Required (stringField "稿件编号"))
                           , ("teaser", S.Optional (stringField "提要句，进提要的稿件才写，不超过 30 字"))
                           , ("shots", S.Required (arrayOf (shotSchema ["story", "figures", "quote", "anchor"] ["anchor", "quote"] False) 1 "镜头，按先后"))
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

-- | 一段写成的画面：串词（anchor 文字卡）、稿件的镜头、快讯列表。用于检查与拼片。
writtenScenes :: Written -> [Scene]
writtenScenes w =
  [introScene w | not (null w.transition)]
    <> concat [scenes | (_, _, scenes) <- w.stories]
    <> briefScenes w

introScene :: Written -> Scene
introScene w = scene ("seg-" <> w.key) "anchor" (object ["section" .= w.name]) [Line{voice = "anchor", text = t, step = 1, refs = [], pause = Nothing} | t <- w.transition]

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

-- | 导语直读（A2 的退路）：每条稿件用文字卡读导语；快讯读导语的第一句。
leadFallback :: Edition -> [Text] -> Map.Map Text () -> [Segment] -> [Written]
leadFallback edition teaserIds reserveSet segments =
  [ Written
      { key
      , name
      , transition = ["下面来看" <> name <> "。"]
      , stories =
          [ (p.articleId, if p.articleId `elem` teaserIds then Just (clip 30 a.headline) else Nothing, leadScenes name a)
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

-- | 一条稿件的导语分成几张文字卡，每张约 50 字以内（不超过画面节奏的上限）。
leadScenes :: Text -> Article -> [Scene]
leadScenes section a =
  [ setItem a.articleId (scene (a.articleId <> "-" <> tshow k) "anchor" (object ["section" .= clip 10 section, "text" .= clip 60 a.headline]) [Line{voice = "anchor", text = t, step = 1, refs = [a.articleId], pause = Nothing} | t <- group])
  | (k, group) <- zip [1 :: Int ..] (grouped (sentencesOf a.lead))
  ]
 where
  grouped = foldr add []
  add s [] = [[s]]
  add s (g : gs)
    | T.length (T.concat (s : g)) <= 50 = (s : g) : gs
    | otherwise = [s] : g : gs

--------------------------------------------------------------------------------
-- 评论与预告
--------------------------------------------------------------------------------

data Closing = Closing
  { commentary :: Maybe Scene
  , preview :: [Text]
  }

data ClosingInput = ClosingInput
  { title :: Text
  , points :: [Text]
  , spoken :: [LineInput]
  , previewLines :: [Text]
  }

instance FromJSON ClosingInput where
  parseJSON = withObject "ClosingInput" \o ->
    ClosingInput <$> o .: "title" <*> o .: "points" <*> o .: "lines" <*> o .:? "preview" .!= []

runClosing :: Env -> Studio -> Edition -> IO (Closing, StepReport)
runClosing env studio edition = case edition.opinions of
  [] -> pure (Closing Nothing (programPreview edition), stepReport "video.briefing.closing" "简报：本期没有评论，不做评论段。" noRun [] Null)
  opinion : _ -> do
    let cfg = env.config.video.briefing
        attempt model = do
          slot <- newIORef Nothing
          let tools = [checkSpeechTool studio "anchor", compiled (closingTool env studio edition opinion slot)]
          runAgent env Limits{turns = cfg.maxTurns, minutes = cfg.timeoutMinutes} "简报·评论与预告" model (closingSystem env studio) tools (closingPrompt edition opinion) "你还没有调用 submit_closing。请现在调用 submit_closing 交稿。" slot
    (run, problems) <- withFallback env "简报·评论与预告" attempt (const [])
    let closing = fromMaybe (Closing (Just (commentaryFallback opinion)) (programPreview edition)) run.value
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
    , "1. 本报评论：用 commentary 画面转述本期本报评论的论点。title 写评论标题（不超过 20 字，可以压缩原标题）；points 写 1 到 3 条论点（每条不超过 40 字）；lines 是主播的配音，约 25 秒、100 字，分两步：第 1 步的句子 step 写 1，第 2 步写 2，每一步合计不超过约 55 字（15 秒）。第一句说明这是本报评论员文章的观点，例如“本报今天发表评论员文章认为……”。只转述评论自己的论点与理由，不另立论，不加评论没有的事实。"
    , "2. 预告（preview）：一两句，预告随后播出的深度报告讲什么，约 10 秒。"
    , "按播音稿规范写给耳朵听。最后调用 submit_closing 交稿；没有通过检查时改正后重交。"
    , ""
    , catalogFor studio.catalog ["commentary"]
    ]
      <> policyLines env.config
      <> ["", studio.guide]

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
      let commentaryScene = (shotScene "anchor" ["O1"] "commentary" ShotInput{shotTemplate = "commentary", shotData = object ["title" .= input.title, "points" .= input.points], shotMotion = Nothing, shotLines = input.spoken})
          previewScene = scene "preview" "anchor" (object ["section" .= ("预告" :: Text)]) [Line{voice = "anchor", text = t, step = 1, refs = [], pause = Nothing} | t <- input.previewLines]
          scenes = commentaryScene : [previewScene | not (null input.previewLines)]
      addSources studio (Map.singleton "O1" (T.unlines (opinion.title : opinion.paragraphs)))
      checked <- checkScenes studio (pacingLimit env.config.video.briefing.maxSceneSeconds) True scenes
      let got = sceneSeconds checked [commentaryScene]
          problems =
            checked.problems
              <> ["评论的配音约 " <> tshow (round got :: Int) <> " 秒，应在 18 到 34 秒之间（两步，每步不超过 15 秒）" | got < 18 || got > 34]
              <> ["本期有深度报告，要写 preview" | not (null edition.features), null input.previewLines]
      case problems of
        [] -> do
          writeIORef slot (Just Closing{commentary = Just commentaryScene, preview = input.previewLines})
          pure (stopResult "已收到。")
        _ -> pure (problemsResult problems)
 where
  schema =
    objectOf
      [ ("title", S.Required (stringField "评论标题，不超过 20 字"))
      , ("points", S.Required (arrayOf (stringField "一条论点，不超过 40 字") 1 "论点，1 到 3 条"))
      , ("lines", S.Required (arrayOf (objectOf [("text", S.Required (stringField "一句配音")), ("step", S.Optional (intField "第几步（1 或 2）" 1 2))]) 1 "配音，约 40 秒"))
      , ("preview", S.Optional (arrayOf (stringField "一句") 0 "深度报告预告，一两句"))
      ]

-- | 评论的退路：第一步读标题，第二步读各段首句里最短的一句（太长的不读）。
commentaryFallback :: Opinion -> Scene
commentaryFallback opinion =
  scene
    "commentary"
    "commentary"
    (object ["title" .= clip 20 opinion.title, "points" .= map (clip 40) (take 2 points)])
    ( Line{voice = "anchor", text = "本报今天发表评论员文章：" <> opinion.title <> "。", step = 1, refs = [], pause = Nothing}
        : [Line{voice = "anchor", text = p, step = 2, refs = ["O1"], pause = Nothing} | p <- take 1 (sortOn T.length short)]
    )
 where
  points = concatMap (take 1 . sentencesOf) opinion.paragraphs
  short = [p | p <- points, T.length p <= 55]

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
    , maxScene = pacingLimit cfg.maxSceneSeconds
    , chapters =
        [("片头", "opening")]
          <> [(w.name, firstId (writtenScenes w)) | w <- segments, not (null (writtenScenes w))]
          <> [("评论", "commentary") | isJust closing.commentary]
          <> [("结束", if null closing.preview then "outro" else "preview")]
    , assets = Map.empty
    , scenes =
        [opening]
          <> [frontScene | Just _ <- [frontPage]]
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
  opening =
    scene
      "opening"
      "opening"
      (object ["program" .= cfg.program, "subtitle" .= ("星期" <> weekday)])
      [spokenLine ("各位观众早上好，这里是東亞視界" <> cfg.program <> "。"), spokenLine ("今天是" <> dateText <> "，星期" <> weekday <> "。本节目由人工智能生成。")]
  frontScene = scene "front" "front-page" (object ["page" .= frontPage, "caption" .= ("本期头版" :: Text)]) [spokenLine "先来看今天报纸的主要内容。"]
  storyTeasers = [(i, t, scenes) | w <- segments, (i, Just t, scenes) <- w.stories, i `elem` rundown.teasers, not (T.null (T.strip t))]
  imageUses = Map.fromListWith (+) [(t, 1 :: Int) | w <- segments, (_, _, scenes) <- w.stories, s <- scenes, t <- payloadStrings s.payload, "img-" `T.isPrefixOf` t || "web-" `T.isPrefixOf` t]
  teaserItems =
    [ (t, i, image)
    | teaserId <- rundown.teasers
    , (i, t, _) <- take 1 [x | x@(j, _, _) <- storyTeasers, j == teaserId]
    , let candidate = case Map.lookup i index of
            Just (_, a) | isJust a.image -> Just ("img-" <> i)
            _ -> Nothing
          image = case candidate of
            Just c | Map.findWithDefault 0 c imageUses <= 1 -> Just c
            _ -> Nothing
    ]
  teaserScene =
    scene
      "teasers"
      "teasers"
      (object ["items" .= [object (["text" .= t] <> ["image" .= img | Just img <- [image]]) | (t, _, image) <- teaserItems]])
      [Line{voice = "anchor", text = t, step = k, refs = [i], pause = Nothing} | (k, (t, i, _)) <- zip [1 ..] teaserItems]
  previewScene =
    scene "preview" "anchor" (object (["section" .= ("预告" :: Text)] <> ["text" .= clip 60 f.headline | f <- take 1 edition.features])) (map spokenLine closing.preview)
  outro =
    scene
      "outro"
      "outro"
      (object ["text" .= ("感谢收看" :: Text), "notes" .= notes])
      [spokenLine ("以上就是今天的" <> cfg.program <> "。本节目由人工智能生成，感谢收看。")]
  storyCount = sum [length w.stories + length [b | b <- w.briefItems, not b.isReserve] | w <- segments]
  notes =
    [ "内容取自《東亞視界》" <> dateText <> "的报纸，共 " <> tshow storyCount <> " 条稿件"
    , credit
    , "配音由语音合成完成，画面由程序合成"
    , "新闻图片来自各报道的原文网页，注明了来源媒体"
    ]
  firstId = \case
    s : _ -> s.sceneId
    [] -> ""
  payloadStrings = \case
    String t -> [t]
    Array xs -> concatMap payloadStrings xs
    Object o -> concatMap payloadStrings o
    _ -> []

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
