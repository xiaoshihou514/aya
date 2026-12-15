{- | 编辑部理念：按配置里的办报理念审读整期报纸。

* 按理念重排要闻版、改选头条（可以把其他版的稿件调上要闻版）；
* 给最值得提示的几篇稿件加编者按；
* 撰写本报评论（栏目名与署名来自配置），以及几篇配本期稿件的短评。评论合起来占一版。

理念只决定取舍、排序与评论的立场，不改动消息本身：消息仍然按写作规范客观陈述。
-}
module Aya.Steps.Ideology (runIdeology) where

import Aya.Config (Config (..), IdeologyConfig (..), frontBoard)
import Aya.Types (Board (..))
import Aya.Edition
import Aya.History (pastHeadlines, pastOpinions)
import Aya.Runtime
import Aya.Article (newReader)
import Aya.Steps.Common
import Aya.Steps.Research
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
  , shorts :: [Short]
  }

instance FromJSON Stance where
  parseJSON = withObject "Stance" \o -> do
    front <- o .:? "front" .!= []
    notes <- o .:? "notes" .!= []
    shorts <- o .:? "short_commentaries" .!= []
    commentary <- o .: "commentary"
    title <- commentary .: "title"
    paragraphs <- commentary .: "paragraphs"
    pure Stance{front, notes = [(n.articleId, n.text) | n :: NoteParam <- notes], title, paragraphs, shorts}

-- | 一篇短评：配本期的一篇稿件。
data Short = Short {articleId :: Text, title :: Text, paragraphs :: [Text]}

instance FromJSON Short where
  parseJSON = withObject "Short" \o -> Short <$> o .: "article_id" <*> o .: "title" <*> o .: "paragraphs"

data NoteParam = NoteParam {articleId :: Text, text :: Text}

instance FromJSON NoteParam where
  parseJSON = withObject "NoteParam" \o -> NoteParam <$> o .: "article_id" <*> o .: "text"

runIdeology :: Env -> Edition -> IO (Edition, StepReport)
runIdeology base edition = do
  let cfg = base.config.ideology
  env <- stepEnv base cfg.model cfg.thinkingLevel
  reader <- newReader env.http (max 6000 env.config.articleChars)
  let attempt model = do
        slot <- newIORef Nothing
        research <- newResearch cfg.searchBudget cfg.readBudget
        let tools = [viewArticleTool edition] <> researchTools env reader research <> [compiled (submitTool env edition slot)]
        runAgent env Limits{turns = cfg.maxTurns, minutes = cfg.timeoutMinutes} "编辑部" model (systemPrompt env) tools (prompt env edition) nudge slot
  (run, problems) <- withFallback env "编辑部" attempt (\(s :: Stance) -> chineseProblems (s.title : s.paragraphs))
  let applied = maybe edition (apply env edition) run.value
      summary = case run.value of
        Just s ->
          "编辑部：按“" <> T.take 24 cfg.statement <> "……”的理念审读，" <> cfg.column <> "《" <> s.title <> "》，" <> cfg.shortColumn <> " " <> tshow (length s.shorts) <> " 篇，编者按 " <> tshow (length s.notes) <> " 条"
            <> (if null s.front then "" else "，重排" <> frontBoard env.config <> "版") <> "，" <> run.modelName <> "。"
        Nothing -> "编辑部：未能交稿（" <> run.modelName <> "）。"
      details = case run.value of
        Just s ->
          object
            [ "front" .= s.front
            , "notes" .= [object ["article_id" .= i, "text" .= t] | (i, t) <- s.notes]
            , "short_commentaries" .= [object ["article_id" .= x.articleId, "title" .= x.title] | x <- s.shorts]
            ]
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
      <> concat
        [ [ "· 要闻版：按本报理念与优先议题审视" <> front <> "版。需要调整时，在 front 里按新的先后列出调整后" <> front <> "版的全部稿件编号（" <> tshow lo <> " 到 " <> tshow hi <> " 篇），第一篇就是全报头条；可以把其他版的稿件调上来，没有列出的原有稿件退回它原来建议的版面。不需要调整时省略 front。"
          , "  分量先看对人的实际影响，再看涉事者的地位：造成重大伤亡的灾害与事故、直接改变众多民众生计的政策与事件，分量不低于首脑会晤与外交表态；例行的会见、握手、致电、表态不因人物地位高而上" <> front <> "版。" <> front <> "版不能清一色是外交与安全，也不必清一色是灾害与事故：当天有这类灾害、事故或民生大事而" <> front <> "版一篇都没有时，调上来一篇，伤亡重大的排在前两篇；已经有了就不必再加，不要把牵动大国关系或多国经济的实质性变化挤出" <> front <> "版。同等重要时，由本报理念决定取舍。"
          ]
        | cfg.rerankFront
        ]
      <> [ "· 编者按：按写作规范第九节写。挑出最多 " <> tshow cfg.editorNotes <> " 篇与本报理念关系最密切的稿件，各写一条编者按，60 到 120 字：补一条报道里没有的关键背景，或直接亮出本报的判断（是非、利害、该由谁做什么）；不复述报道，不教读者或记者怎么读、怎么报。编者按分散在不同版面，不要都加给外交与安全稿件，民生、劳动、灾害与公共安全的稿件优先。没有值得说的就少加，宁缺毋滥。需要背景时同样可以检索。"
         | cfg.editorNotes > 0
         ]
      <> [ "· 本报评论：栏目“" <> cfg.column <> "”，按写作规范第八节写，" <> tshow cfg.minChars <> " 到 " <> tshow cfg.maxChars <> " 字。"
         , "  1. 选题：从本期新闻里挑一件本报理念最有话可说、读者最需要一个判断的事，只评这一件，不把几条不相干的新闻拼在一起。不必总写大国博弈：灾害中的救援与问责、劳动者的处境、物价与住房，同样是本报评论的本分。"
         , "  2. 查背景：动笔前用 search_news、search_wikipedia、read_page 查这件事的来龙去脉、历史先例、关键数据与各方的利益（连同短评与编者按，最多检索 " <> tshow cfg.searchBudget <> " 次、细读 " <> tshow cfg.readBudget <> " 篇）。评论要给读者消息本身没有的信息和判断，只复述本期稿件的评论没有价值。"
         , "  3. 论点：标题就是论点，必须具体、可以争辩：谁应当做什么、为什么、不这样做会怎样。“加强对话”“管控分歧”“降低误判”一类谁都会说的话不是论点。立场与本报理念一致，旗帜鲜明，不和稀泥。"
         , "  4. 不写车轱辘话：不谈新闻应当怎样报道、读者应当怎样看；不两头堵（“既要……也要……”“不能只……”）；不层层免责（“不等于”“尚不足以断言”），拿不准的事干脆不写。交稿时程序会检查这些说法。"
         , "  以职业评论员的身份写作，用语庄重，不用比喻式俏皮话和口语，不用人设口吻。"
         ]
      <> concat
        [ [ "· 短评：栏目“" <> cfg.shortColumn <> "”，写 " <> tshow cfg.shortCommentaries <> " 篇，按写作规范第十节写，每篇 " <> tshow cfg.shortMinChars <> " 到 " <> tshow cfg.shortMaxChars <> " 字、一到两段，与本报评论排在同一版。每篇配本期的一篇稿件（article_id），一事一议：标题就是论点，开头一句点出所评的事，随即给出判断与理由，结尾落在谁应当做什么。"
          , "  各篇评不同的事，也不与本报评论评同一件事；所评的稿件分属不同的版面，其中至少一篇写民生、劳动、灾害或公共安全等与普通人直接相关的事，至多一篇写外交与安全。车轱辘话与措辞的要求同本报评论。"
          ]
        | cfg.shortCommentaries > 0
        ]
      <> [ "· 不要与前几期雷同：评论与短评的论题、论点不重复本报前几期的评论；头条与编者按优先给前几期没有报道过的事件，前一期的头条事件除非有重大新进展（灾害与事故的伤亡、救援与问责进展属于新进展），不再作头条。"
         , "· 要核实细节时用 view_article 看稿件全文。最后调用一次 submit_stance 交稿。"
         , ""
         ]
      <> policyLines env.config
      <> [env.style]
 where
  cfg = env.config.ideology
  front = frontBoard env.config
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
    "提交要闻版的调整、编者按、本报评论与短评。只调用一次；没有通过检查时会返回问题清单，改正后重新提交。"
    (L.jsonParams schema)
    \_ stance _ _ -> do
      let known = articleIndex edition
          chars = sum (map hanCount stance.paragraphs)
          shortIds = [x.articleId | x <- stance.shorts]
          everything = stance.title : stance.paragraphs <> map snd stance.notes <> concat [x.title : x.paragraphs | x <- stance.shorts]
          problems =
            [ "没有这个稿件编号：" <> i | i <- stance.front <> map fst stance.notes <> shortIds, not (Map.member i known) ]
              <> [ "front 里有重复的编号" | Set.size (Set.fromList stance.front) /= length stance.front ]
              <> [ "front 列出了 " <> tshow n <> " 篇，" <> frontBoard env.config <> "版应有 " <> tshow lo <> " 到 " <> tshow hi <> " 篇" | let n = length stance.front, n > 0, n < lo || n > hi ]
              <> [ "编者按最多 " <> tshow cfg.editorNotes <> " 条" | length stance.notes > cfg.editorNotes ]
              <> [ "编者按（" <> i <> "）有 " <> tshow n <> " 字，请写 60 到 120 字" | (i, t) <- stance.notes, let n = hanCount t, n < 40 || n > 160 ]
              <> [ "评论有 " <> tshow chars <> " 字，要求 " <> tshow cfg.minChars <> " 到 " <> tshow cfg.maxChars <> " 字" | chars < cfg.minChars || chars > cfg.maxChars * 6 `div` 5 ]
              <> [ "请以职业评论员的身份写作，不用“" <> w <> "”" | w <- ["天狗", "诸位", "各位", "本记者", "射命丸", "主编"], any (w `T.isInfixOf`) everything ]
              <> map ("评论：" <>) (wordingProblems (T.intercalate "。" stance.paragraphs))
              <> [ cfg.shortColumn <> "要写 " <> tshow cfg.shortCommentaries <> " 篇，现在是 " <> tshow (length stance.shorts) <> " 篇" | length stance.shorts /= cfg.shortCommentaries ]
              <> [ "几篇" <> cfg.shortColumn <> "配了同一篇稿件，请各评不同的事" | Set.size (Set.fromList shortIds) /= length shortIds ]
              <> concat
                [ [ at <> "有 " <> tshow n <> " 字，要求 " <> tshow cfg.shortMinChars <> " 到 " <> tshow cfg.shortMaxChars <> " 字" | let n = sum (map hanCount x.paragraphs), n < cfg.shortMinChars * 4 `div` 5 || n > cfg.shortMaxChars * 6 `div` 5 ]
                    <> [ at <> "标题有 " <> tshow (T.length x.title) <> " 个字，太长" | T.length x.title > 24 ]
                    <> map (at <>) (wordingProblems (T.intercalate "。" x.paragraphs))
                | x <- stance.shorts
                , let at = cfg.shortColumn <> "（" <> x.articleId <> "）："
                ]
              <> [ "有车轱辘话“" <> c <> "”，请删去或改成具体的事实与判断：" <> sentence
                 | c <- cfg.cliches
                 , sentence <- sentencesWith c everything
                 ]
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
        <> [ ( "short_commentaries"
             , S.Required
                ( arrayOf
                    ( objectOf
                        [ ("article_id", S.Required (stringField "所评稿件的编号"))
                        , ("title", S.Required (stringField "标题，表达论点的判断句"))
                        , ("paragraphs", S.Required (arrayOf (stringField "一段") 1 "正文，一到两段"))
                        ]
                    )
                    cfg.shortCommentaries
                    (cfg.shortColumn <> "，每篇配本期的一篇稿件")
                )
             )
           | cfg.shortCommentaries > 0
           ]

-- | 含有某个说法的句子。
sentencesWith :: Text -> [Text] -> [Text]
sentencesWith phrase texts =
  [ T.strip s
  | t <- texts
  , s <- T.split (`elem` ("。；！？" :: String)) t
  , phrase `T.isInfixOf` s
  ]

-- | 把审读结果落到基础信息上。
apply :: Env -> Edition -> Stance -> Edition
apply env edition stance =
  noted{opinions = opinion : shorts <> [o | o <- noted.opinions, o.column `notElem` [cfg.column, cfg.shortColumn]]}
 where
  cfg = env.config.ideology
  reranked = if cfg.rerankFront && not (null stance.front) then rerank (frontBoard env.config) stance.front edition else edition
  noteMap = Map.fromList stance.notes
  noted = overArticles (\a -> maybe a (\n -> a{editorNote = Just n}) (Map.lookup a.articleId noteMap)) reranked
  opinion = Opinion{column = cfg.column, title = stance.title, byline = cfg.byline, paragraphs = stance.paragraphs, subject = Nothing}
  shorts =
    [ Opinion{column = cfg.shortColumn, title = x.title, byline = cfg.shortByline, paragraphs = x.paragraphs, subject = Just x.articleId}
    | x <- stance.shorts
    ]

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
