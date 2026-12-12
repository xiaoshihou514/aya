{- | 语言编辑：只改语言，不改事实。

先由程序做固定替换（配置里的 @replace@）与标点规范（汉字后面的半角逗号、分号、冒号、问号、
叹号改成全角），再由模型分批通读改稿：每版按几篇一批（编者按、评论、深度报道各一批），并发运行。
模型像校对一样只提交改动：段落编号、原文里要改的一小段、改成什么、一句依据，不重抄全文。
程序逐条检查：编号要存在，原文片段要找得到，改动不能大幅增写，改后措辞问题不能比原文多；
不合格的改动丢弃，其余的照改。改稿清单写进 @step.copyedit.json@。
-}
module Aya.Steps.Copyedit (
  Pass (..),
  runCopyedit,
  copyeditPass,
  copyeditReport,
  mechanicalFix,
) where

import Aya.Config (Config (..), CopyeditConfig (..), Replacement (..))
import Aya.Edition
import Aya.Runtime
import Aya.Steps.Common (stepEnv)
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.QSem
import Control.Exception (bracket_)
import Data.Aeson (FromJSON (..), object, withObject, (.:), (.:?), (.=))
import Data.Char (ord)
import Data.IORef
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Luwu qualified as L
import Luwu.Agent.Tool qualified as LT
import Luwu.Schema.Builders qualified as S

-- | 一处改动：把段落里的 @find@ 改成 @replace@。
data Edit = Edit
  { ref :: Text
  , find :: Text
  , replace :: Text
  , reason :: Text
  }

instance FromJSON Edit where
  parseJSON = withObject "Edit" \o -> Edit <$> o .: "ref" <*> o .: "find" <*> o .: "replace" <*> (fromMaybe "" <$> o .:? "reason")

newtype Edits = Edits [Edit]

instance FromJSON Edits where
  parseJSON = withObject "Edits" \o -> Edits <$> o .: "edits"

-- | 采纳的改动：编号、原文片段、改后片段、依据。
data Accepted = Accepted Text Text Text Text

-- | 一批：名称与其中的段落。
data Batch = Batch Text [Passage]

-- | 一遍改稿的结果：按编号给出改后的整段文字，以及改动清单与运行记录。
data Pass = Pass
  { replacements :: Map.Map Text Text
  , mechanical :: [(Text, Text, Text)]
  , accepted :: [Accepted]
  , runs :: [Run [Accepted]]
  , problems :: [Text]
  , batchCount :: Int
  }

-- | 改全部文字。
runCopyedit :: Env -> Edition -> IO (Edition, StepReport)
runCopyedit env edition = do
  pass <- copyeditPass env (const True) edition
  pure (applyPassages pass.replacements edition, copyeditReport [pass])

{- | 只改编号满足条件的段落，返回改后的文字（不直接改动基础信息）。流水线用它分两遍改：
其他步骤运行时先改已有的稿件，它们完成后再改新写的编者按、评论与深度报道。
-}
copyeditPass :: Env -> (Text -> Bool) -> Edition -> IO Pass
copyeditPass base wanted edition = do
  let cfg = base.config.copyedit
      selected = [p | p <- passages edition, wanted p.ref]
      mechanical = [(p.ref, p.text, fixed) | p <- selected, let fixed = mechanicalFix cfg.replace p.text, fixed /= p.text]
      fixedText = Map.fromList [(r, after) | (r, _, after) <- mechanical] `Map.union` Map.fromList [(p.ref, p.text) | p <- selected]
      grouped = batches edition [p{text = Map.findWithDefault p.text p.ref fixedText} | p <- selected]
  env <- stepEnv base cfg.model cfg.thinkingLevel
  semaphore <- newQSem (max 1 cfg.concurrency)
  results <- forConcurrently grouped \batch@(Batch name _) ->
    bracket_ (waitQSem semaphore) (signalQSem semaphore) do
      let attempt model = do
            slot <- newIORef Nothing
            let tools = [compiled (submitTool batch slot)]
            runAgent env Limits{turns = cfg.maxTurns, minutes = cfg.timeoutMinutes} ("语言编辑·" <> name) model (systemPrompt env) tools (prompt batch) nudge slot
      withFallback env ("语言编辑·" <> name) attempt (const [])
  let accepted = concat [fromMaybe [] run.value | (run, _) <- results]
      edited = Map.mapWithKey (\r edits -> foldl (\t (Accepted _ a b _) -> replaceFirst a b t) (Map.findWithDefault "" r fixedText) edits) (Map.fromListWith (flip (<>)) [(r, [e]) | e@(Accepted r _ _ _) <- accepted])
  pure
    Pass
      { replacements = edited `Map.union` Map.fromList [(r, after) | (r, _, after) <- mechanical]
      , mechanical
      , accepted
      , runs = map fst results
      , problems = concatMap snd results
      , batchCount = length grouped
      }
 where
  nudge = "你还没有调用 submit_edits。请现在调用 submit_edits 提交改动；没有要改的就提交空列表。"

-- | 几遍改稿合成一份记录。
copyeditReport :: [Pass] -> StepReport
copyeditReport passes = stepReport "copyedit" summary combined (concatMap (.problems) passes) details
 where
  runs = concatMap (.runs) passes
  mechanical = concatMap (.mechanical) passes
  accepted = concatMap (.accepted) passes
  combined =
    Run
      { value = Just ()
      , modelName = T.intercalate "、" (nubText (map (.modelName) runs))
      , inputTokens = sum (map (.inputTokens) runs)
      , outputTokens = sum (map (.outputTokens) runs)
      , failure = Nothing
      }
  summary =
    "语言编辑：固定替换与标点 " <> tshow (length mechanical) <> " 处，通读改稿 " <> tshow (length accepted) <> " 处（"
      <> tshow (sum (map (.batchCount) passes)) <> " 批），" <> (if null runs then "未调用模型" else combined.modelName) <> "。"
  details =
    object
      [ "mechanical" .= [object ["ref" .= r, "before" .= b, "after" .= a] | (r, b, a) <- mechanical]
      , "edits" .= [object ["ref" .= r, "before" .= b, "after" .= a, "reason" .= why] | Accepted r b a why <- accepted]
      ]

{- | 分批：稿件按版、每批的字数不超过三千左右；编者按一批；评论一批；每篇深度报道一批。
@selected@ 是要改的段落（已做过固定替换）。
-}
batches :: Edition -> [Passage] -> [Batch]
batches edition selected =
  filter (\(Batch _ items) -> not (null items)) $
    [ Batch (s.board <> (if total > 1 then tshow i else "")) [p | p <- body, unitOf p.ref `elem` ids]
    | s <- edition.sections
    , let groups = chunkBy 3000 [(a.articleId, articleChars a.articleId) | a <- s.articles <> s.reserve, articleChars a.articleId > 0]
          total = length groups
    , (i, ids) <- zip [1 :: Int ..] groups
    ]
      <> [Batch "编者按" notes]
      <> [Batch "评论" [p | p <- selected, "O" `T.isPrefixOf` p.ref]]
      <> [Batch ("深度报道" <> tshow i) [p | p <- selected, unitOf p.ref == "F" <> tshow i] | (i, _) <- zip [1 :: Int ..] edition.features]
 where
  isArticle p = any (`T.isPrefixOf` p.ref) ["A", "R"]
  notes = [p | p <- selected, isArticle p, ".note" `T.isSuffixOf` p.ref]
  body = [p | p <- selected, isArticle p, not (".note" `T.isSuffixOf` p.ref)]
  articleChars identifier = sum [T.length p.text | p <- body, unitOf p.ref == identifier]

-- | 按字数把编号分组，每组不超过 @limit@（单篇超过时独占一组）。
chunkBy :: Int -> [(Text, Int)] -> [[Text]]
chunkBy limit = go [] 0
 where
  go acc _ [] = [reverse acc | not (null acc)]
  go acc size ((i, n) : rest)
    | not (null acc) && size + n > limit = reverse acc : go [i] n rest
    | otherwise = go (i : acc) (size + n) rest

systemPrompt :: Env -> Text
systemPrompt env =
  T.unlines $
    [ "你是幻想乡新闻社《東亞視界》的文字编辑，负责付印前的语言把关。你只改语言，不改事实：不增删事实、数字、日期、人名与引语的内容，不改变观点与立场，不调整结构。"
    , ""
    , "要改的问题："
    ]
      <> ["· " <> r | r <- env.config.copyedit.rules]
      <> [ ""
         , "做法："
         , "1. 逐段通读。段落编号形如 A07.lead、A07.body.2、O1.p.3、F1.c2.p.1，编号后面是原文。"
         , "2. 像校对一样只提交改动，不重抄全文：ref 是段落编号；find 是原文里要改的那一小段，必须与原文逐字相同，并且足够长、在这一段里只出现一次；replace 是改成的文字（删除时为空）；reason 用一句话写明依据，例如“病句：主语残缺”“译名统一为新华社译名”“口语改书面语”“删去重复的来源交代”。同一段有几处问题就提交几条。"
         , "3. 改动要克制：没有问题的地方不要改，不要为了换个说法而改，不增写内容。"
         , "4. 标题（headline、kicker、subheadline）要准确、简练，主题必须是实题；导语要开门见山。"
         , "5. 最后调用一次 submit_edits；没有要改的就提交空列表。"
         , ""
         ]
      <> policyLines env.config
      <> [env.style]

prompt :: Batch -> Text
prompt (Batch name items) =
  T.unlines $
    ["以下是“" <> name <> "”的全部段落，共 " <> tshow (length items) <> " 段。", ""]
      <> ["[" <> p.ref <> "] " <> p.text | p <- items]

submitTool :: Batch -> IORef (Maybe [Accepted]) -> LT.AgentTool Edits
submitTool (Batch _ items) slot =
  L.agentTool
    "submit_edits"
    "提交改动。只调用一次。不合格的改动会被丢弃，结果里会列出原因。"
    ( L.jsonParams
        ( objectOf
            [ ( "edits"
              , S.Required
                  ( arrayOf
                      ( objectOf
                          [ ("ref", S.Required (stringField "段落编号"))
                          , ("find", S.Required (stringField "原文里要改的一小段，与原文逐字相同"))
                          , ("replace", S.Required (stringField "改成的文字；删除时为空"))
                          , ("reason", S.Required (stringField "修改依据，一句话"))
                          ]
                      )
                      0
                      "要改的段落"
                  )
              )
            ]
        )
    )
    \_ (Edits edits) _ _ -> do
      let originals = Map.fromList [(p.ref, p.text) | p <- items]
          -- 同一段的改动依次作用在改过的文字上。
          step (current, done, dropped) e = case judge current e of
            Left why -> (current, done, dropped <> [e.ref <> "（" <> T.take 20 e.find <> "）：" <> why])
            Right updated -> (updated, done <> [Accepted e.ref e.find e.replace e.reason], dropped)
          (_, accepted, rejected) = foldl step (originals, [], []) edits
      writeIORef slot (Just accepted)
      pure . stopResult $
        "采纳 " <> tshow (length accepted) <> " 处改动。"
          <> (if null rejected then "" else "\n丢弃的改动：\n" <> T.unlines (map ("- " <>) rejected))

-- | 检查一处改动，通过时返回改后的全部段落。
judge :: Map.Map Text Text -> Edit -> Either Text (Map.Map Text Text)
judge current e = case Map.lookup e.ref current of
  Nothing -> Left "没有这个段落编号"
  Just before
    | T.null e.find -> Left "find 为空"
    | e.find == e.replace -> Left "改前改后相同"
    | not (e.find `T.isInfixOf` before) -> Left "原文里找不到 find"
    | T.length e.replace > T.length e.find * 2 + 12 -> Left "增写太多，语言编辑不增加内容"
    | length (wordingProblems after) > length (wordingProblems before) -> Left ("改后出现措辞问题：" <> T.intercalate "；" (wordingProblems after))
    | otherwise -> Right (Map.insert e.ref after current)
   where
    after = replaceFirst e.find e.replace before

-- | 只替换第一处。
replaceFirst :: Text -> Text -> Text -> Text
replaceFirst needle replacement haystack = case T.breakOn needle haystack of
  (before, rest)
    | T.null rest -> haystack
    | otherwise -> before <> replacement <> T.drop (T.length needle) rest

{- | 一段文字的固定替换与标点规范。@to@ 里包含 @from@ 时（例如“香港”换成“中国香港”），
已经是 @to@ 的地方不再替换。
-}
mechanicalFix :: [Replacement] -> Text -> Text
mechanicalFix rules text = punctuation (foldl (flip replaceOne) text rules)

replaceOne :: Replacement -> Text -> Text
replaceOne rule text
  | T.null rule.from = text
  | rule.from `T.isInfixOf` rule.to = T.intercalate rule.to (map (T.replace rule.from rule.to) (T.splitOn rule.to text))
  | otherwise = T.replace rule.from rule.to text

-- | 汉字后面的半角标点改成全角。
punctuation :: Text -> Text
punctuation text = T.pack (go ' ' (T.unpack text))
 where
  go _ [] = []
  go previous (c : rest)
    | isHan previous, Just wide <- lookup c table = wide : go wide rest
    | otherwise = c : go c rest
  table = [(',', '，'), (';', '；'), (':', '：'), ('?', '？'), ('!', '！')]
  isHan ch = ord ch >= 0x4E00 && ord ch <= 0x9FFF

nubText :: [Text] -> [Text]
nubText = foldr (\x acc -> if x `elem` acc then acc else x : acc) []
