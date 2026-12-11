{- | 流水线：主编交版之后，按配置的顺序在基础信息（'Edition'）上依次运行各步。

每一步之后写出这一步的结果 @edition.<步骤>.json@ 与记录 @step.<步骤>.json@，
并把一句话的记录追加进“本期说明”。单独重跑某一步时，用前一步的结果作输入即可。
-}
module Aya.Pipeline (
  runPipeline,
  stepNames,
) where

import Aya.Edition (Edition (..))
import Aya.Json (writeJson)
import Aya.Log (say)
import Aya.Runtime
import Aya.Steps.Copyedit (runCopyedit)
import Aya.Steps.Feature (runFeature)
import Aya.Steps.Ideology (runIdeology)
import Control.Monad (foldM)
import Data.Text (Text)
import Data.Text qualified as T
import System.FilePath ((</>))

-- | 步骤名与中文名。
stepNames :: [(Text, Text)]
stepNames = [("feature", "深度报道"), ("ideology", "编辑部理念"), ("copyedit", "语言编辑")]

runPipeline :: Env -> FilePath -> [Text] -> Edition -> IO Edition
runPipeline env directory steps start = do
  case [s | s <- steps, s `notElem` map fst stepNames] of
    [] -> pure ()
    unknown -> fail ("未知的流水线步骤：" <> T.unpack (T.intercalate "、" unknown) <> "；可用的有 " <> T.unpack (T.intercalate "、" (map fst stepNames)))
  foldM step start steps
 where
  step edition name = do
    say ("流水线：开始" <> maybe name id (lookup name stepNames) <> "（" <> name <> "）")
    (next, report) <- case name of
      "feature" -> runFeature env edition
      "ideology" -> runIdeology env edition
      "copyedit" -> runCopyedit env edition
      other -> fail ("未知的流水线步骤：" <> T.unpack other)
    let noted =
          next
            { colophon =
                next.colophon
                  <> [report.summary <> "词元：输入约 " <> tshow report.inputTokens <> "，输出约 " <> tshow report.outputTokens <> "。"]
                  <> ["（" <> name <> " 的问题记录：" <> T.intercalate "；" report.problems <> "）" | not (null report.problems)]
            }
    writeJson (directory </> ("edition." <> T.unpack name <> ".json")) noted
    writeJson (directory </> ("step." <> T.unpack name <> ".json")) report
    say ("流水线：" <> report.summary)
    pure noted
