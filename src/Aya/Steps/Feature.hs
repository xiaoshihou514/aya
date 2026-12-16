{- | 深度报道：选一个有深度的议题，检索公开信息，写成一篇解释性的长稿，单独占一版。

议题可以在配置里指定；不指定时由深度报道记者从当期稿件里选。检索的来源有当日采集的条目、
必应新闻与维基百科，细读网页有次数上限；内容禁区里不采信的网站（@[policy] exclude_domains@）直接从结果里去掉。
交稿时，来源地址必须出现过在检索结果或读过的网页里，程序据此填入媒体名与原标题，模型不能凭空给链接。
-}
module Aya.Steps.Feature (runFeature) where

import Aya.Article (newReader)
import Aya.Collect (Collection (..))
import Aya.Config (Config (..), FeatureConfig (..))
import Aya.Edition
import Aya.History (pastFeatures)
import Aya.Runtime
import Aya.Steps.Common
import Aya.Steps.Research
import Aya.Types (Item (..))
import Data.Aeson (FromJSON (..), object, withObject, (.!=), (.:), (.:?), (.=))
import Data.IORef
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Luwu qualified as L
import Luwu.Agent.Tool qualified as LT
import Luwu.Schema.Builders qualified as S

-- | 交来的深度报道。
data Draft = Draft
  { topic :: Text
  , kicker :: Maybe Text
  , headline :: Text
  , subheadline :: Maybe Text
  , summary :: Text
  , chapters :: [Chapter]
  , background :: [Int]
  -- ^ 讲历史沿革与制度背景的节（从 1 数）。
  , timeline :: [Milestone]
  , related :: [Text]
  , sources :: [SourceParam]
  }

instance FromJSON Draft where
  parseJSON = withObject "Draft" \o ->
    Draft
      <$> o .: "topic"
      <*> o .:? "kicker"
      <*> o .: "headline"
      <*> o .:? "subheadline"
      <*> o .: "summary"
      <*> o .: "chapters"
      <*> o .:? "background_chapters" .!= []
      <*> o .:? "timeline" .!= []
      <*> o .:? "related" .!= []
      <*> o .: "sources"

-- | 一份材料：地址、说明，以及（可选的）媒体或机构的中文名。
data SourceParam = SourceParam {url :: Text, note :: Text, media :: Maybe Text}

instance FromJSON SourceParam where
  parseJSON = withObject "SourceParam" \o -> SourceParam <$> o .: "url" <*> o .:? "note" .!= "" <*> o .:? "media"

runFeature :: Env -> Edition -> IO (Edition, StepReport)
runFeature base edition = do
  let cfg = base.config.feature
  env <- stepEnv base cfg.model cfg.thinkingLevel
  reader <- newReader env.http (max 6000 env.config.articleChars)
  trails <- newIORef []
  let attempt model = do
        research <- newResearch cfg.searchBudget cfg.readBudget
        slot <- newIORef Nothing
        let tools =
              [viewArticleTool edition]
                <> researchTools env reader research
                <> [compiled (submitTool env edition research slot)]
        run <- runAgent env Limits{turns = cfg.maxTurns, minutes = cfg.timeoutMinutes} "深度报道" model (systemPrompt env) tools (prompt env edition) nudge slot
        log' <- readIORef research.trail
        modifyIORef' trails (<> reverse log')
        pure run
  (run, problems) <- withFallback env "深度报道" attempt (\f -> chineseProblems (f.headline : f.summary : concatMap (.paragraphs) f.chapters))
  trail <- readIORef trails
  let summary = case run.value of
        Just f -> "深度报道：“" <> f.headline <> "”，检索与细读 " <> tshow (length trail) <> " 次，引用 " <> tshow (length f.sources) <> " 份材料，" <> run.modelName <> "。"
        Nothing -> "深度报道：未能交稿（" <> run.modelName <> "）。"
      report = stepReport "feature" summary run problems (object ["trail" .= trail])
  pure (edition{features = maybe edition.features (: []) run.value}, report)
 where
  nudge = "你还没有调用 submit_feature。请根据已经掌握的材料写好深度报道，现在调用 submit_feature 交稿。"

systemPrompt :: Env -> Text
systemPrompt env =
  T.unlines $
    [ "你是幻想乡新闻社《東亞視界》的深度报道记者。今天要写一篇深度报道，单独占一版（“" <> cfg.board <> "”版），读者是关心东北亚、东南亚与中亚局势的中文读者。"
    , ""
    , "选题："
    ]
      <> case cfg.topic of
        Just topic -> ["本期的议题已经确定：" <> topic <> "。围绕它确定切入角度，最好从本期稿件里找到新闻由头。"]
        Nothing ->
          [ "从本期稿件里选定一个议题。选题标准："
          , "· 有持续性、背后有结构性原因的议题，而不是一次性的突发事件；"
          , "· 影响东北亚、东南亚或中亚的多个国家和地区，或牵动地区格局；"
          , "· 读者需要背景与来龙去脉才能理解，值得把历史沿革与制度背景讲透；"
          , "· 本期稿件提供了新闻由头。"
          ]
            <> ["优先考虑这些方向：" <> T.intercalate "；" cfg.candidates <> "。" | not (null cfg.candidates)]
            <> case pastFeatures env.history of
              [] -> []
              done -> ["本报前几期已经做过下列议题，不要重复，也不要换个角度再写同一议题：" <> T.intercalate "；" done <> "。"]
      <> [ ""
         , "做法："
         , "1. 先用 view_article 看相关稿件的全文，确定议题与切入角度。"
         , "2. 检索公开信息，最多 " <> tshow cfg.searchBudget <> " 次：" <> T.intercalate "；" engineNotes <> "。检索词可以用中文、英文、日文、韩文、俄文等，查各方的报道、近几个月的进展、历史沿革、制度背景与基本数据。"
         , "3. 用 read_page 细读最有价值的网页，最多 " <> tshow cfg.readBudget <> " 次，可以一次同时读几篇。数字、日期、引语都要出自读过的材料，不能编造；拿不准的事实不写。"
         , "4. 结构：主题是实题，一般不超过 20 个字，可以配引题、副题；提要 100 到 160 字，概括议题与核心判断；正文分 4 到 7 节，每节有小标题，依次交代新闻由头、历史沿革与制度背景、各方立场与利益、影响与分析、前景；大事记 6 到 12 条，按时间先后，可以上溯到制度形成、关键转折的年份，日期写成“1957年8月”“2025年4月”“12月10日”一类。"
         , "5. 历史沿革与制度背景：读者多是中国大陆的中文读者，对别国的政体、政党、选举制度与近现代史未必了解，不能假定他们已经知道。要专门用一到两节（合计不少于正文的四分之一）把背景讲透，例如这个国家实行什么政体、选举怎样进行、有哪些主要政党（来历、基本主张、支持者是谁、彼此怎样分合）、关键人物的履历、相关制度或争端是怎样一步步形成的、过去几十年有哪些转折。正文其他各节第一次提到的政党、机构、制度、人物，也用一两句话交代是什么。背景同样要有出处，可以多读维基百科的相关条目。用 background_chapters 标出这几节。"
         , "6. 写法：深度报道是解释性报道，用事实与数据说话。关键事实交代原始来源（媒体或机构），不写“本期稿件”“本报稿件援引”，同一来源只交代一次；外国媒体与机构用通行的中文名；区分事实与判断，分析要有依据；平衡呈现各方立场，不替任何一方辩护。正文与提要（不含大事记）共 " <> tshow cfg.minChars <> " 到 " <> tshow cfg.maxChars <> " 个汉字，标点与数字不计。"
         , "7. sources 列出实际用到的材料，地址必须来自检索结果或读过的网页，note 写这份材料提供了什么；related 列出本期相关稿件的编号。"
         , "8. 最后调用一次 submit_feature 交稿。"
         , ""
         ]
      <> policyLines env.config
      <> [env.style]
 where
  cfg = env.config.feature
  engineNotes =
    ["search_items 查今天各媒体的条目" | "items" `elem` cfg.engines]
      <> ["search_news 查必应新闻" | "news" `elem` cfg.engines]
      <> ["search_wikipedia 查维基百科" | "wikipedia" `elem` cfg.engines]

prompt :: Env -> Edition -> Text
prompt env edition =
  T.unlines $
    [ "今天是 " <> editionDate edition.day <> "（东八区）。本期各版稿件如下，格式为：[编号] 版面｜角色｜地区｜主题｜导语"
    , ""
    ]
      <> editionOutline edition{features = [], opinions = []}
      <> concat [["", "共采集当日条目 " <> tshow (length env.collection.items + length env.collection.outerRest) <> " 条，可以用 search_items 检索。"] | "items" `elem` env.config.feature.engines]

--------------------------------------------------------------------------------
-- 工具
--------------------------------------------------------------------------------

submitTool :: Env -> Edition -> Research -> IORef (Maybe Feature) -> LT.AgentTool Draft
submitTool env edition research slot =
  L.agentTool
    "submit_feature"
    "提交深度报道。只调用一次；没有通过检查时会返回问题清单，改正后重新提交。"
    (L.jsonParams schema)
    \_ draft _ _ -> do
      seen <- readIORef research.seen
      let itemsByUrl = Map.fromList [(i.url, (i.sourceName, i.title)) | i <- env.collection.items <> env.collection.outerRest]
          lookupSource u = Map.lookup u seen `orElse` Map.lookup u itemsByUrl
          known = articleIndex edition
          bodyText = concatMap (.paragraphs) draft.chapters
          chars = sum (map hanCount (draft.summary : bodyText))
          backgroundChars = sum [hanCount p | (k, c) <- zip [1 :: Int ..] draft.chapters, k `elem` draft.background, p <- c.paragraphs]
          problems =
            [ "来源地址没有出现在检索结果或读过的网页里：" <> x.url | x <- draft.sources, not (isJust (lookupSource x.url)) ]
              <> [ "本期没有这个稿件编号：" <> r | r <- draft.related, not (Map.member r known) ]
              <> [ "正文与提要共 " <> tshow chars <> " 字，要求 " <> tshow cfg.minChars <> " 到 " <> tshow cfg.maxChars <> " 字" | chars < cfg.minChars * 4 `div` 5 || chars > cfg.maxChars * 6 `div` 5 ]
              <> [ "正文至少分 3 节" | length draft.chapters < 3 ]
              <> [ "background_chapters 里的节号 " <> tshow k <> " 不存在（正文共 " <> tshow (length draft.chapters) <> " 节，从 1 数）" | k <- draft.background, k < 1 || k > length draft.chapters ]
              <> [ "要有一到两节专门讲历史沿革与制度背景，并在 background_chapters 里标出" | null draft.background ]
              <> [ "历史沿革与制度背景的几节共 " <> tshow backgroundChars <> " 字，不到正文的五分之一，请把政体、政党、选举制度、历史转折等背景讲透"
                 | not (null draft.background)
                 , backgroundChars * 5 < sum (map hanCount bodyText)
                 ]
              <> [ "至少列出 3 份材料" | length draft.sources < 3 ]
              <> [ "主题有 " <> tshow (T.length draft.headline) <> " 个字，太长" | T.length draft.headline > 30 ]
          feature =
            Feature
              { board = cfg.board
              , page = cfg.page
              , topic = draft.topic
              , kicker = draft.kicker
              , headline = draft.headline
              , subheadline = draft.subheadline
              , summary = draft.summary
              , chapters = draft.chapters
              , timeline = draft.timeline
              , related = draft.related
              , sources =
                  [ Citation{media = fromMaybe found x.media, title, url = x.url, note = x.note, itemId = Nothing}
                  | x <- nubOn (.url) draft.sources
                  , Just (found, title) <- [lookupSource x.url]
                  ]
              , byline = cfg.byline
              , image = Nothing
              }
      -- 措辞问题不退回：重写一篇长稿要两三分钟，交给之后的语言编辑去改。
      case problems of
        [] -> do
          writeIORef slot (Just feature)
          pure (stopResult ("已收到深度报道，正文与提要共 " <> tshow chars <> " 字。"))
        _ -> pure (problemsResult problems)
 where
  cfg = env.config.feature
  orElse (Just x) _ = Just x
  orElse Nothing y = y
  nubOn f = foldr (\x acc -> x : filter (\y -> f y /= f x) acc) []
  schema =
    objectOf
      [ ("topic", S.Required (stringField "议题，一句话"))
      , ("kicker", S.Optional (stringField "引题，可省略"))
      , ("headline", S.Required (stringField "主题，实题"))
      , ("subheadline", S.Optional (stringField "副题，可省略"))
      , ("summary", S.Required (stringField "提要，100 到 160 字"))
      ,
        ( "chapters"
        , S.Required
            ( arrayOf
                (objectOf [("heading", S.Required (stringField "小标题")), ("paragraphs", S.Required (arrayOf (stringField "一段") 1 "本节各段"))])
                3
                "正文各节"
            )
        )
      , ("background_chapters", S.Required (arrayOf (intField "节号，从 1 数" 1 10) 1 "专门讲历史沿革与制度背景的节（一到两节）"))
      , ("timeline", S.Optional (arrayOf (objectOf [("date", S.Required (stringField "日期")), ("event", S.Required (stringField "事件，一句话"))]) 0 "大事记，按时间先后"))
      , ("related", S.Optional (arrayOf (stringField "稿件编号") 0 "本期相关稿件的编号"))
      ,
        ( "sources"
        , S.Required
            ( arrayOf
                ( objectOf
                    [ ("url", S.Required (stringField "地址"))
                    , ("media", S.Required (stringField "媒体或机构的中文名，例如“澳大利亚广播公司”“联合国毒品和犯罪问题办公室”；没有通行译名的写原名"))
                    , ("note", S.Required (stringField "这份材料提供了什么"))
                    ]
                )
                3
                "用到的材料"
            )
        )
      ]
