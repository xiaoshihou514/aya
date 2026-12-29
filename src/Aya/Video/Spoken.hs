{- |
口播稿的写法检查：用户禁止的标点与句式，以及从参考作者的口播稿量出来的几条（问句、短句、口头禅）。
只看文字，不登录远程。写法的正面说明在 @prompts/播音稿规范.md@。

参考的十篇稿子共约 5.5 万字：没有一个冒号和破折号，“却”约五千字一个，问句约七百字一个，
八个字以下的短句不到一成，一句话的中位长度约三十字。
-}
module Aya.Video.Spoken (
  lineProblems,
  markProblems,
  patternProblems,
  passageProblems,
  questionProblems,
  plainSpoken,
  wholeSentences,
) where

import Data.Char (isDigit, isSpace)
import Data.Text (Text)
import Data.Text qualified as T

-- | 一句配音里不许出现的标点、套话与句式。
lineProblems :: Text -> [Text]
lineProblems t =
  markProblems t
    <> [ quoted t <> "：不用“" <> w <> "”，这是套话，直接把事情说出来" | w <- stock, w `T.isInfixOf` t ]
    <> patternProblems t

-- | 冒号与破折号：引语也不例外。
markProblems :: Text -> [Text]
markProblems t =
  [ quoted t <> "：口播稿不许用冒号，改成逗号，或者改写成完整的句子（“他说，……”“这份文件规定……”；比例说“20万分之一”）" | T.any (`elem` colons) t ]
    <> [ quoted t <> "：口播稿不许用破折号，改成逗号，或者拆成两句" | hasDash t ]

{- | 不许用的句式，口播稿与屏幕标题都查：

* “……，某某了，某某却……”以及一切靠“却”转折的句子；
* “要……，先把……分清楚（弄清）”；
* “……，为什么某某却（还、仍）……”。
-}
patternProblems :: Text -> [Text]
patternProblems t =
  [ quoted c <> "：不许用“却”转折（“某某了，某某却……”“为什么某某却……”都禁止），用“但是”“不过”把两件事连成一句平常的话，或者只说后一件事" | c <- pieces, "却" `T.isInfixOf` c ]
    <> [ quoted c <> "：不许用“要……，先把……分清楚（弄清）”这类句式，直接讲那件事" | c <- pieces, sortsOut c ]
    <> [ quoted c <> "：不许用“……，为什么某某还（仍、却）……”这类设问，直接说出原因" | c <- pieces, wonders c ]
 where
  pieces = clauses t
  sortsOut c = case T.breakOn "先" c of
    (_, rest) -> not (T.null rest) && any (`T.isInfixOf` rest) ["分清", "弄清", "理清", "搞清", "厘清", "说清", "讲清", "看清", "认清", "弄明白", "搞明白", "想明白", "弄懂", "搞懂"]
  wonders c =
    or
      [ any (`T.isInfixOf` T.take 18 rest) ["还", "仍", "反而", "偏偏", "就是"]
      | w <- ["为什么", "为何", "怎么", "凭什么"]
      , let (_, rest) = T.breakOn w c
      , not (T.null rest)
      ]

{- | 连着的一段口播稿（一条稿件、一个部分；引语除外）读起来碎不碎：一句话的平均字数、八个字以下的短句。
每个元素是一个镜头里的几句，一句话可以在逗号处分成两行。
-}
passageProblems :: Text -> [[Text]] -> [Text]
passageProblems label scenes =
  [ label <> "平均一句只有 " <> shown average <> " 字，读起来是碎的（参考的稿子约 30 字一句，至少要 " <> shown leastAverage <> " 字）：把前后有关系的短句用“因为、所以、但是、后来、而且”连成一句，太长的一步放不下就在逗号处分成两行、后一行写下一个 step"
  | n >= 4
  , average < leastAverage
  ]
    <> [ label <> "有 " <> shown (length short) <> " 个八个字以下的短句（" <> T.intercalate "、" (map quoted (take 4 short)) <> "），最多 " <> shown shortLimit <> " 个：并进前后的句子里"
       | length short > shortLimit
       ]
 where
  sentences = concatMap wholeSentences scenes
  n = length sentences
  average = sum (map T.length sentences) `div` max 1 n
  short = [s | s <- sentences, T.length (T.filter (`notElem` ("，。！？、“”" :: String)) s) <= 8]
  shortLimit = max 1 (n `div` 10)
  leastAverage = 22

-- | 问句的个数上限。
questionProblems :: Text -> Int -> [Text] -> [Text]
questionProblems label most ls =
  [ label <> "有 " <> shown n <> " 个问句，" <> (if most == 0 then "这里不用问句" else "最多 " <> shown most <> " 个") <> "：不要自问自答，把答案直接说出来"
  | n > most
  ]
 where
  n = T.count "？" (T.concat ls)

-- | 几行连起来，按句号、问号、叹号断成整句。
wholeSentences :: [Text] -> [Text]
wholeSentences = filter (not . T.null . T.filter (`notElem` ("”。！？" :: String))) . go . T.concat . map T.strip
 where
  go t
    | T.null t = []
    | otherwise =
        let (before, after) = T.break (`elem` stops) t
            (marks, rest) = T.span (`elem` ("”。！？" :: String)) after
         in (before <> marks) : go rest
  stops = "。！？" :: String

{- | 兜底：出片前把漏网的冒号与破折号换掉。撰稿交稿时已经退回过，这里管的是没有经过检查的句子
（退路里照读的报纸原文、引语）。数字之间的冒号是比例或比分，读“比”。
-}
plainSpoken :: Text -> Text
plainSpoken t0 = tidy (go Nothing (T.unpack (T.replace "--" "，" t0)))
 where
  go _ [] = []
  go before (c : cs)
    | c `elem` colons, maybe False isDigit before, next : _ <- cs, isDigit next = '比' : go (Just '比') cs
    | c `elem` colons || c `elem` dashes = '，' : go (Just '，') cs
    | otherwise = c : go (Just c) cs
  -- 换出来的逗号不和别的标点叠在一起。
  tidy = T.pack . dropLead . squeeze . filter (not . isSpace')
  dropLead = dropWhile (== '，')
  squeeze (a : b : rest)
    | a == '，', b `elem` ("，。！？；、" :: String) = squeeze (b : rest)
    | a `elem` ("。！？；、" :: String), b == '，' = squeeze (a : rest)
  squeeze (a : rest) = a : squeeze rest
  squeeze [] = []
  isSpace' c = isSpace c && c /= ' '

--------------------------------------------------------------------------------
-- 辅助
--------------------------------------------------------------------------------

colons, dashes :: [Char]
colons = "：:︰∶"
dashes = "—–―─﹣－"

hasDash :: Text -> Bool
hasDash t = T.any (`elem` dashes) t || "--" `T.isInfixOf` t

-- | 参考的稿子里几乎没有、我们的稿子里反复出现的套话。
stock :: [Text]
stock =
  ["说白了", "结果呢", "问题来了", "谁也没想到", "谁能想到", "接下来要看", "接下来看", "拭目以待", "归根结底", "归根到底", "这就意味着", "答案是", "答案在", "答案就", "答案得", "绕不开", "一道坎", "悬而未决", "不只是", "不仅仅是", "更是", "值得关注", "敲响警钟", "敲响了警钟"]

-- | 按逗号、句号、问号等断开的小句。
clauses :: Text -> [Text]
clauses = filter (not . T.null) . map T.strip . T.split (`elem` ("，。！？；：" :: String))

quoted :: Text -> Text
quoted t = "“" <> (if T.length t > 24 then T.take 24 t <> "…" else t) <> "”"

shown :: Int -> Text
shown = T.pack . show
