{- | 流水线：主编交版之后，在基础信息（'Edition'）上运行深度报道、编辑部理念与语言编辑，并配图。

各步改的是基础信息里互不重叠的部分，所以尽量并行：

1. 第一轮同时运行：深度报道（写 @features@）、编辑部理念（重排要闻版，写编者按与评论）、
   语言编辑的第一遍（只改已有稿件的正文，编号形如 @A07.lead@）。深度报道在出报时
   还可以提前开始：分区编辑交稿后、主编编排的同时就动笔，见 "Aya.Cli"。
2. 合并三者的结果。
3. 第二轮同时运行：语言编辑的第二遍（改新写的编者按、评论与深度报道）与配图。

每一步写出自己的结果 @edition.<步骤>.json@ 与记录 @step.<步骤>.json@，并把一句话的记录
追加进“本期说明”。@[pipeline] steps@ 决定启用哪些步骤，与先后无关。
-}
module Aya.Pipeline (
  runPipeline,
  stepNames,
  Pending,
) where

import Aya.Config (Config (..))
import Aya.Edition
import Aya.Images (illustrate)
import Aya.Json (writeJson)
import Aya.Log (say, within)
import Aya.Runtime
import Aya.Steps.Copyedit (Pass (..), copyeditPass, copyeditReport)
import Aya.Steps.Feature (runFeature)
import Aya.Steps.Ideology (runIdeology)
import Control.Concurrent.Async (Async, Concurrently (..), concurrently, wait)
import Control.Monad (forM_)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import System.FilePath ((</>))

-- | 步骤名与中文名。
stepNames :: [(Text, Text)]
stepNames = [("feature", "深度报道"), ("ideology", "编辑部理念"), ("copyedit", "语言编辑")]

-- | 已经开始的深度报道：它的输入（临时拼出的版面）与结果。
type Pending = Async (Edition, (Edition, StepReport))

{- | 运行启用的步骤并配图。@pending@ 是提前开始的深度报道；没有时在第一轮里从头写。
返回配好图的最终基础信息。
-}
runPipeline :: Env -> FilePath -> [Text] -> Maybe Pending -> Edition -> IO Edition
runPipeline env directory steps pending base = do
  case [s | s <- steps, s `notElem` map fst stepNames] of
    [] -> pure ()
    unknown -> fail ("未知的流水线步骤：" <> T.unpack (T.intercalate "、" unknown) <> "；可用的有 " <> T.unpack (T.intercalate "、" (map fst stepNames)))
  let enabled name = name `elem` steps
      labels = [label | (name, label) <- stepNames, enabled name]
  say logger ("同时运行 " <> (if null labels then "（无）" else T.intercalate "、" labels))
  (featured, ideological, firstPass) <-
    runConcurrently $
      (,,)
        <$> Concurrently (whenEnabled (enabled "feature") feature)
        <*> Concurrently (whenEnabled (enabled "ideology") (runIdeology env base))
        <*> Concurrently (whenEnabled (enabled "copyedit") (copyeditPass env isBody base))
  forM_ featured \(edition, report) -> saveStep "feature" edition report
  forM_ ideological \(edition, report) -> saveStep "ideology" edition report
  let afterIdeology = maybe base fst ideological
      withFeatures = afterIdeology{features = maybe afterIdeology.features ((.features) . fst) featured}
      merged = maybe withFeatures (\p -> applyPassages p.replacements withFeatures) firstPass
  say logger "第一轮完成，开始语言编辑的第二遍与配图"
  (secondPass, pictured) <-
    concurrently
      (whenEnabled (enabled "copyedit") (copyeditPass env (not . isBody) merged))
      (whenEnabled env.config.fetchImages (illustrate env.logger env.http directory merged))
  let edited = maybe merged (\p -> applyPassages p.replacements merged) secondPass
      copyedit = copyeditReport (catMaybes [firstPass, secondPass]) <$ firstPass
      final = maybe edited (`withImagesOf` edited) pictured
      reports = map snd (catMaybes [featured, ideological]) <> catMaybes [copyedit]
  forM_ copyedit (saveStep "copyedit" edited)
  pure final{colophon = final.colophon <> concatMap colophonLines reports}
 where
  logger = within "流水线" env.logger
  whenEnabled :: Bool -> IO a -> IO (Maybe a)
  whenEnabled on action = if on then Just <$> action else pure Nothing
  feature = case pending of
    Just job -> do
      (draft, (written, report)) <- wait job
      pure (base{features = map (relink draft base) written.features}, report)
    Nothing -> runFeature env base
  -- 语言编辑第一遍改的段落：稿件的正文与标题，不含编者按。
  isBody ref = any (`T.isPrefixOf` ref) ["A", "R"] && not (".note" `T.isSuffixOf` ref)
  saveStep name edition report = do
    writeJson (directory </> ("edition." <> T.unpack name <> ".json")) edition
    writeJson (directory </> ("step." <> T.unpack name <> ".json")) report
    say logger report.summary
  colophonLines report =
    [report.summary <> "词元：输入约 " <> tshow report.inputTokens <> "，输出约 " <> tshow report.outputTokens <> "。"]
      <> ["（" <> report.step <> " 的问题记录：" <> T.intercalate "；" report.problems <> "）" | not (null report.problems)]

{- | 深度报道提前开始时，相关稿件的编号来自临时拼出的版面；按它们出自的分区稿件，
换成正式版面里的编号。
-}
relink :: Edition -> Edition -> Feature -> Feature
relink draft final feature = feature{related = nubText (concatMap translate feature.related)}
 where
  draftRefs = Map.fromList [(a.articleId, a.refs) | a <- allArticles draft]
  translate identifier = case Map.lookup identifier draftRefs of
    Nothing -> []
    Just refs -> [a.articleId | a <- allArticles final, any (`elem` refs) a.refs]

-- | 把配图从配过图的版本搬到改过文字的版本：稿件按编号，深度报道按先后。
withImagesOf :: Edition -> Edition -> Edition
withImagesOf pictured edited =
  (overArticles (\a -> setArticleImage (Map.findWithDefault Nothing a.articleId images) a) edited)
    { features = [maybe f (\p -> setFeatureImage p.image f) (lookup i pictures) | (i, f) <- zip [0 :: Int ..] edited.features]
    }
 where
  images = Map.fromList [(a.articleId, a.image) | a <- allArticles pictured]
  pictures = zip [0 ..] pictured.features

nubText :: [Text] -> [Text]
nubText = foldr (\x acc -> if x `elem` acc then acc else x : acc) []
