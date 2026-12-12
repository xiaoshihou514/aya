{- | 编辑部理念：按配置里的办报理念审读整期报纸。

* 按理念重排要闻版、改选头条（可以把其他版的稿件调上要闻版）；
* 给最值得提示的几篇稿件加编者按；
* 撰写署名评论（栏目名与署名来自配置）。

理念只决定取舍、排序与评论的立场，不改动消息本身：消息仍然按写作规范客观陈述。
-}
module Aya.Steps.Ideology (runIdeology) where

import Aya.Config (Config (..), IdeologyConfig (..), frontBoard)
import Aya.Types (Board (..))
import Aya.Edition
import Aya.History (pastHeadlines, pastOpinions)
import Aya.Runtime
import Aya.Steps.Common
import Data.Aeson (FromJSON (..), object, withObject, (.!=), (.:), (.:?), (.=))
import Data.IORef
import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Luwu qualified as L
import Luwu.Agent.Tool qualified as LT
import Luwu.Schema.Builders qualified as S

-- | 交来的审读结果。
data Stance = Stance
  { front :: [Text]
  , notes :: [(Text, Text)]
  , title :: Text
  , paragraphs :: [Text]
  }

instance FromJSON Stance where
  parseJSON = withObject "Stance" \o -> do
    front <- o .:? "front" .!= []
    notes <- o .:? "notes" .!= []
    commentary <- o .: "commentary"
    Stance front [(n.articleId, n.text) | n :: NoteParam <- notes] <$> commentary .: "title" <*> commentary .: "paragraphs"

data NoteParam = NoteParam {articleId :: Text, text :: Text}

instance FromJSON NoteParam where
  parseJSON = withObject "NoteParam" \o -> NoteParam <$> o .: "article_id" <*> o .: "text"

runIdeology :: Env -> Edition -> IO (Edition, StepReport)
runIdeology base edition = do
  let cfg = base.config.ideology
  env <- stepEnv base cfg.model cfg.thinkingLevel
  let attempt model = do
        slot <- newIORef Nothing
        let tools = [viewArticleTool edition, compiled (submitTool env edition slot)]
        runAgent env Limits{turns = cfg.maxTurns, minutes = cfg.timeoutMinutes} "编辑部" model (systemPrompt env) tools (prompt env edition) nudge slot
  (run, problems) <- withFallback env "编辑部" attempt (\s -> chineseProblems (s.title : s.paragraphs))
  let applied = maybe edition (apply env edition) run.value
      summary = case run.value of
        Just s ->
          "编辑部：按“" <> T.take 24 cfg.statement <> "……”的理念审读，" <> cfg.column <> "《" <> s.title <> "》，编者按 " <> tshow (length s.notes) <> " 条"
            <> (if null s.front then "" else "，重排" <> frontBoard env.config <> "版") <> "，" <> run.modelName <> "。"
        Nothing -> "编辑部：未能交稿（" <> run.modelName <> "）。"
      details = case run.value of
        Just s -> object ["front" .= s.front, "notes" .= [object ["article_id" .= i, "text" .= t] | (i, t) <- s.notes]]
        Nothing -> object []
  pure (applied, stepReport "ideology" summary run problems details)
 where
  nudge = "你还没有调用 submit_stance。请现在调用 submit_stance 交稿。"

-- | 要闻版的篇数范围。
frontRange :: Env -> (Int, Int)
frontRange env = case env.config.boards of
  b : _ -> (b.minStories, b.maxStories)
  [] -> (3, 7)

systemPrompt :: Env -> Text
systemPrompt env =
  T.unlines $
    [ "你是幻想乡新闻社《東亞視界》编辑部的评论员，以“" <> cfg.byline <> "”署名。今天的报纸已经编好，你要按本报的理念审读整期报纸。"
    , ""
    , "本报的办报理念："
    , cfg.statement
    , ""
    , "编辑原则："
    ]
      <> ["· " <> p | p <- cfg.principles]
      <> ["", "优先关注的议题（按先后）："]
      <> zipWith (\i p -> tshow i <> ". " <> p) [1 :: Int ..] cfg.priorities
      <> ["", "本报不做的事："]
      <> ["· " <> p | p <- cfg.avoid]
      <> ["", "任务："]
      <> [ "· 要闻版：按本报理念与优先议题审视" <> frontBoard env.config <> "版。需要调整时，在 front 里按新的先后列出调整后" <> frontBoard env.config <> "版的全部稿件编号（" <> tshow lo <> " 到 " <> tshow hi <> " 篇），第一篇就是全报头条；可以把其他版的稿件调上来，没有列出的原有稿件退回它原来建议的版面。不需要调整时省略 front。头条仍要比较各事件对整个东亚的影响，理念决定的是同等重要时的取舍。"
         | cfg.rerankFront
         ]
      <> [ "· 编者按：挑出最多 " <> tshow cfg.editorNotes <> " 篇与本报理念关系最密切、读者最需要提示的稿件，各写一条编者按，60 到 120 字：点明这条新闻为什么值得关注、应当怎样看，体现本报立场；不重复导语，不渲染情绪，不下没有事实依据的结论。"
         | cfg.editorNotes > 0
         ]
      <> [ "· 评论：栏目“" <> cfg.column <> "”，按写作规范第八节写，" <> tshow cfg.minChars <> " 到 " <> tshow cfg.maxChars <> " 字，分 4 到 6 段。论点从本期新闻里来，立场与本报理念一致。引论以本期新闻为由头亮明论点，本论每段一个分论点并用本期稿件的事实论证，结论回扣论点、提出明确判断。以职业评论员的身份写作，用语庄重，不用比喻式俏皮话和口语，不用人设口吻。标题是表达论点的判断句。"
         , "· 不要与前几期雷同：评论的论题与论点不重复本报前几期的评论；头条与编者按优先给前几期没有报道过的事件，前一期的头条事件除非有重大新进展，不再作头条。"
         , "· 要核实细节时用 view_article 看稿件全文。最后调用一次 submit_stance 交稿。"
         , ""
         ]
      <> policyLines env.config
      <> [env.style]
 where
  cfg = env.config.ideology
  (lo, hi) = frontRange env

prompt :: Env -> Edition -> Text
prompt env edition =
  T.unlines $
    [ "今天是 " <> editionDate edition.day <> "（东八区）。本期各版稿件如下，格式为：[编号] 版面｜角色｜地区｜主题｜导语"
    , ""
    ]
      <> editionOutline edition{opinions = []}
      <> (case pastOpinions env.history of [] -> []; done -> ["", "## 本报前几期的评论"] <> done)
      <> (case [l | l <- pastHeadlines env.history, "｜头条｜" `T.isInfixOf` l] of [] -> []; done -> ["", "## 本报前几期的头条"] <> done)

submitTool :: Env -> Edition -> IORef (Maybe Stance) -> LT.AgentTool Stance
submitTool env edition slot =
  L.agentTool
    "submit_stance"
    "提交要闻版的调整、编者按与评论。只调用一次；没有通过检查时会返回问题清单，改正后重新提交。"
    (L.jsonParams schema)
    \_ stance _ _ -> do
      let known = articleIndex edition
          chars = sum (map hanCount stance.paragraphs)
          everything = stance.title : stance.paragraphs <> map snd stance.notes
          problems =
            [ "没有这个稿件编号：" <> i | i <- stance.front <> map fst stance.notes, not (Map.member i known) ]
              <> [ "front 里有重复的编号" | Set.size (Set.fromList stance.front) /= length stance.front ]
              <> [ "front 列出了 " <> tshow n <> " 篇，" <> frontBoard env.config <> "版应有 " <> tshow lo <> " 到 " <> tshow hi <> " 篇" | let n = length stance.front, n > 0, n < lo || n > hi ]
              <> [ "编者按最多 " <> tshow cfg.editorNotes <> " 条" | length stance.notes > cfg.editorNotes ]
              <> [ "编者按（" <> i <> "）有 " <> tshow n <> " 字，请写 60 到 120 字" | (i, t) <- stance.notes, let n = hanCount t, n < 40 || n > 160 ]
              <> [ "评论有 " <> tshow chars <> " 字，要求 " <> tshow cfg.minChars <> " 到 " <> tshow cfg.maxChars <> " 字" | chars < cfg.minChars || chars > cfg.maxChars * 6 `div` 5 ]
              <> [ "请以职业评论员的身份写作，不用“" <> w <> "”" | w <- ["天狗", "诸位", "各位", "本记者", "射命丸", "主编"], any (w `T.isInfixOf`) everything ]
              <> map ("评论：" <>) (wordingProblems (T.intercalate "。" stance.paragraphs))
      case problems of
        [] -> do
          writeIORef slot (Just stance)
          pure (stopResult "已收到。")
        _ -> pure (problemsResult problems)
 where
  cfg = env.config.ideology
  (lo, hi) = frontRange env
  schema =
    objectOf $
      [("front", S.Optional (arrayOf (stringField "稿件编号") 0 ("调整后" <> frontBoard env.config <> "版的稿件，按先后排列，第一篇是头条"))) | cfg.rerankFront]
        <> [ ("notes", S.Optional (arrayOf (objectOf [("article_id", S.Required (stringField "稿件编号")), ("text", S.Required (stringField "编者按，60 到 120 字"))]) 0 "编者按")) | cfg.editorNotes > 0]
        <> [ ("commentary", S.Required (objectOf [("title", S.Required (stringField "评论的标题，表达论点的判断句")), ("paragraphs", S.Required (arrayOf (stringField "一段") 3 "评论的各段"))]))
           ]

-- | 把审读结果落到基础信息上。
apply :: Env -> Edition -> Stance -> Edition
apply env edition stance =
  noted{opinions = opinion : [o | o <- noted.opinions, o.column /= cfg.column]}
 where
  cfg = env.config.ideology
  reranked = if cfg.rerankFront && not (null stance.front) then rerank (frontBoard env.config) stance.front edition else edition
  noteMap = Map.fromList stance.notes
  noted = overArticles (\a -> maybe a (\n -> a{editorNote = Just n}) (Map.lookup a.articleId noteMap)) reranked
  opinion = Opinion{column = cfg.column, title = stance.title, byline = cfg.byline, paragraphs = stance.paragraphs}

{- | 重排要闻版：列出的稿件按先后组成要闻版（从其他版调上来的从原版拿掉）；原来在要闻版、
这次没有列出的稿件退回分区编辑建议的版面，排在本版头条之后。然后各版重新确定头条：
第一篇不是简讯的稿件是头条，其余的“头条”改为“消息”。
-}
rerank :: Text -> [Text] -> Edition -> Edition
rerank frontName chosen edition = edition{sections = map settle moved}
 where
  index = Map.fromList [(a.articleId, a) | s <- edition.sections, a <- s.articles <> s.reserve]
  picked = [a{role = if isBrief a && null a.body then "简讯" else "消息"} | i <- chosen, Just a <- [Map.lookup i index]]
  pickedIds = Set.fromList (map (.articleId) picked)
  boardNames = [s.board | s <- edition.sections, s.board /= frontName]
  dropped =
    [ (home, a{role = "消息"})
    | s <- edition.sections
    , s.board == frontName
    , a <- s.articles
    , not (Set.member a.articleId pickedIds)
    , let home = case a.suggestedBoard of
            Just b | b `elem` boardNames -> b
            _ -> headOr frontName boardNames
    ]
  moved =
    [ if s.board == frontName
        then s{articles = picked}
        else
          let kept = [a | a <- s.articles, not (Set.member a.articleId pickedIds)]
              returning = [a | (home, a) <- dropped, home == s.board]
           in s{articles = take 1 kept <> returning <> drop 1 kept, reserve = [a | a <- s.reserve, not (Set.member a.articleId pickedIds)]}
    | s <- edition.sections
    ]
  settle s =
    let (briefs, stories) = partition isBrief s.articles
     in s{articles = zipWith (\i a -> a{role = if i == (0 :: Int) then "头条" else "消息"}) [0 ..] stories <> briefs}

headOr :: a -> [a] -> a
headOr fallback = \case
  x : _ -> x
  [] -> fallback
