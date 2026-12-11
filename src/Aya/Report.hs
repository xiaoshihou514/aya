{- | 把一期日报渲染成 Markdown。

链接与原标题都由程序按条目编号填入，模型只写中文标题、摘要与各家媒体的角度，
所以日报里不会出现模型编造的链接。
-}
module Aya.Report (
  ReportMeta (..),
  renderReport,
) where

import Aya.Agents (DeskReport (..), EditorReport (..))
import Aya.Collect (Collection (..), SourceStat (..))
import Aya.Time (eastAsia)
import Aya.Types
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time

data ReportMeta = ReportMeta
  { collection :: Collection
  , itemsById :: Map.Map Text Item
  , deskReports :: [DeskReport]
  , editorReport :: EditorReport
  , usedFallbackEdition :: Bool
  , finishedAt :: UTCTime
  }

renderReport :: ReportMeta -> Edition -> Text
renderReport meta edition =
  T.unlines $
    [ "# 文々。新聞 · 东亚版"
    , ""
    , "**" <> longDate meta.collection.editionDay <> "** · 主编：射命丸文"
    , ""
    ]
      <> quote ("编者按：" <> T.strip edition.editorial)
      <> section "今日头条" edition.headlines
      <> concat [section s.desk s.stories | s <- edition.sections, not (null s.stories)]
      <> section "外部视角" edition.outsideView
      <> colophon meta
 where
  quote text = map ("> " <>) (T.lines text) <> [""]
  section _ [] = []
  section heading stories = ("## " <> heading) : "" : concatMap (story meta) stories

story :: ReportMeta -> Story -> [Text]
story meta s =
  ["### " <> T.strip s.title, "", T.strip s.summary, ""]
    <> mapMaybe sourceLine s.sources
    <> [""]
 where
  sourceLine ref = do
    item <- Map.lookup ref.itemId meta.itemsById
    let note = if T.null (T.strip ref.note) then "" else "：" <> T.strip ref.note
    pure ("- **" <> item.sourceName <> "** [" <> escape item.title <> "](" <> item.url <> ")" <> note)
  escape = T.replace "[" "［" . T.replace "]" "］"

colophon :: ReportMeta -> [Text]
colophon meta =
  [ "---"
  , ""
  , "### 本期说明"
  , ""
  , "- 采集：主体源 " <> count core <> " 个（失败 " <> count (failed core) <> " 个），外围源 " <> count outer <> " 个（失败 " <> count (failed outer) <> " 个）；时间窗内标题 "
      <> tshow (sum (map (.fresh) stats)) <> " 条，交给编辑 " <> tshow (sum (map (.kept) stats)) <> " 条（外围源按关键词预筛）。"
  , "- 分区编辑：" <> T.intercalate "；" [deskLabel r | r <- meta.deskReports] <> "。"
  , "- 主编：" <> editorLabel <> "。"
  , "- 词元用量：输入约 " <> tshow inputTotal <> "，输出约 " <> tshow outputTotal <> "。"
  ]
    <> [ "- 备用模型与问题记录：" <> T.intercalate "；" problems <> "。" | not (null problems) ]
    <> [ "- 未能抓取：" <> T.intercalate "、" [s.name <> "（" <> maybe "" id s.failure <> "）" | s <- stats, isJust s.failure] <> "。" | any (isJust . (.failure)) stats ]
    <> [ "- 生成时间：" <> T.pack (formatTime defaultTimeLocale "%Y-%m-%d %H:%M" (utcToLocalTime eastAsia meta.finishedAt)) <> "（东八区）。" ]
 where
  stats = meta.collection.stats
  core = [s | s <- stats, s.ring == Core]
  outer = [s | s <- stats, s.ring == Outer]
  failed = filter (isJust . (.failure))
  count = tshow . length
  deskLabel r =
    r.desk <> (if T.null r.part then "" else "（" <> r.part <> "）") <> " " <> tshow r.headlineCount <> " 条标题→" <> tshow (length r.stories) <> " 条稿件，" <> r.model
  editorLabel
    | meta.usedFallbackEdition = "未能完成，按分区稿件直接拼版"
    | otherwise = meta.editorReport.model
  problems = nub (concatMap (.problems) meta.deskReports <> meta.editorReport.problems)
  inputTotal = sum (map (.inputTokens) meta.deskReports) + meta.editorReport.inputTokens
  outputTotal = sum (map (.outputTokens) meta.deskReports) + meta.editorReport.outputTokens

longDate :: Day -> Text
longDate day =
  T.pack (formatTime defaultTimeLocale "%Y年%-m月%-d日" day) <> "（" <> weekday <> "）"
 where
  weekday = case dayOfWeek day of
    Monday -> "星期一"
    Tuesday -> "星期二"
    Wednesday -> "星期三"
    Thursday -> "星期四"
    Friday -> "星期五"
    Saturday -> "星期六"
    Sunday -> "星期日"

tshow :: (Show a) => a -> Text
tshow = T.pack . show
