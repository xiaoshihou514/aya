{- | 找实拍（第三版画面方案的 SP 组）：给一条稿件或深度报告的一部分找新闻视频，取片、切镜头，
交给看图的模型逐个镜头判断，能用的镜头写进工作台（'Studio' 的 @clips@），素材登记为 @vid-序号@。

片源由真真的 @find-videos@ 决定：原文网页自己的视频、央视《新闻联播》的分条视频（中国大陆的稿件按标题
与日期匹配）。这两样都不够时，按资料照片的检索词到维基共享资源找视频，当作地点与背景的资料画面
（真真按日期标“资料画面”）。取片是 @fetch-video@：下载、切镜头、关键帧、文字识别与镜头联络表都在远程机器上做。
撰稿只看得到每个镜头的文字说明（'clipLine'），选镜头时写片段编号与镜头编号，镜头类型由程序按看图的
判断填（'fillCuts'）。
-}
module Aya.Video.Footage (
  Want (..),
  gatherClips,
) where

import Aya.Http (Http)
import Aya.Log (say, warn)
import Aya.Search (CommonsFile (..), CommonsVideo (..), searchCommonsVideos)
import Aya.Runtime (tshow)
import Aya.Video.Shots
import Aya.Video.Zz qualified as Zz
import Control.Concurrent.Async (forConcurrently)
import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foldable (toList)
import Data.IORef
import Data.List (nubBy, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | 找实拍的请求。
data Want = Want
  { label :: Text
  -- ^ 写日志用的名称（稿件编号或“第 2 部分”）。
  , pages :: [(Text, Text)]
  -- ^ 原文网页与媒体名。
  , titles :: [Text]
  -- ^ 中文标题（本报标题、中文原文网页的标题）：按它们与节目日期匹配央视《新闻联播》的分条视频。
  , context :: Text
  -- ^ 给看图的模型的说明：这条稿件讲什么。
  , limit :: Int
  -- ^ 最多取几段。
  , broll :: [Text]
  -- ^ 到维基共享资源找资料画面的检索词（地点、场景）；新闻视频不够 @limit@ 段时才找。
  }

-- | @find-videos@ 的一个候选。
data Candidate = Candidate
  { url :: Text
  , page :: Text
  , from :: Text
  , title :: Text
  , credit :: Text
  , date :: Text
  , duration :: Maybe Double
  , height :: Maybe Double
  , license :: Text
  , lang :: Text
  }

{- | 找片、取片、看片。返回看过、至少有一个能用的镜头的片段（已登记进工作台）。
-}
gatherClips :: Http -> Studio -> Want -> IO [Clip]
gatherClips http studio want
  | want.limit <= 0 || (null want.pages && null want.titles && null want.broll) = pure []
  | otherwise = do
      let day = T.pack (show studio.day)
          requests =
            [object ["url" .= u, "media" .= m, "date" .= day, "max" .= (3 :: Int)] | (u, m) <- take 2 want.pages]
              <> [object ["title" .= t, "date" .= day, "max" .= (2 :: Int)] | t <- take 3 want.titles]
      found <- concat <$> forConcurrently requests \request -> do
        reply <- Zz.call studio.zz "find-videos" request
        pure case reply of
          Right v | Zz.isOk v -> [c | o <- objects "videos" v, Just c <- [candidate o]]
          _ -> []
      let candidates = take (want.limit + 1) (nubBy (\a b -> a.url == b.url) (sortOn preference found))
      fetched <- catMaybes <$> forConcurrently candidates (fetchOne studio want)
      let kept = take want.limit [c | c <- fetched, not (null (usableShots c))]
      if null candidates
        then pure ()
        else say studio.logger ("实拍·" <> want.label <> "：候选 " <> tshow (length candidates) <> " 段，取到 " <> tshow (length fetched) <> " 段，可用 " <> tshow (length kept) <> " 段")
      extra <- if length kept >= want.limit then pure [] else commonsClips http studio want (want.limit - length kept)
      let all' = kept <> extra
      mapM_ (\c -> modifyIORef' studio.clips (Map.insert c.key c)) all'
      pure all'
 where
  -- 原文网页自己的视频在前，清晰的在前。
  preference c = (if c.from == "page" then 0 else 1 :: Int, maybe 1 (\h -> if h >= 720 then 0 else 1 :: Int) c.height)

{- | 维基共享资源上的资料画面：每个检索词取最相关的一段，看片时告诉模型这是地点与背景画面、不是当天的现场。
-}
commonsClips :: Http -> Studio -> Want -> Int -> IO [Clip]
commonsClips http studio want n
  | n <= 0 || null want.broll = pure []
  | otherwise = do
      -- 共享资源的检索常答“忙”，排队要等：资料画面只按第一个检索词找一次。
      found <- fmap concat . mapM search $ take 1 want.broll
      let picked = take (n + 1) (nubBy (\(_, a) (_, b) -> a.url == b.url) found)
      fetched <- catMaybes <$> forConcurrently picked \(q, v) ->
        fetchOne
          studio
          want{context = want.context <> "（这段是维基共享资源上的资料画面，检索“" <> q <> "”得到，" <> clipText 60 v.file.description <> "。用作这条的地点与背景画面，不是当天的现场：画面确实是这个地方或这类场景的按 scene 算，别的地方、别的事物算 unrelated）"}
          Candidate
            { url = v.url
            , page = v.file.page
            , from = "commons"
            , title = T.replace "_" " " (fromMaybe v.file.title (T.stripPrefix "File:" v.file.title))
            , credit = "维基共享资源：" <> (if T.null v.file.artist then "佚名" else clipText 24 v.file.artist)
            , date = v.date
            , duration = Just v.duration
            , height = Just (fromIntegral v.file.height)
            , license = v.file.license
            , lang = ""
            }
      let kept = take n [c | c <- fetched, not (null (usableShots c))]
      say studio.logger ("实拍·" <> want.label <> "：维基共享资源的资料画面候选 " <> tshow (length picked) <> " 段，可用 " <> tshow (length kept) <> " 段")
      pure kept
 where
  search q = do
    hits <- searchCommonsVideos http 2 q
    case hits of
      Left why -> warn studio.logger ("实拍·" <> want.label <> "：维基共享资源检索视频“" <> q <> "”没有做成：" <> why) >> pure []
      Right vs -> pure [(q, v) | v <- vs]
  clipText k t = if T.length t > k then T.take k t <> "…" else t

candidate :: Value -> Maybe Candidate
candidate o = do
  url <- Zz.textField "url" o
  pure
    Candidate
      { url
      , page = fromMaybe url (Zz.textField "page" o)
      , from = fromMaybe "" (Zz.textField "from" o)
      , title = fromMaybe "" (Zz.textField "title" o)
      , credit = fromMaybe "" (Zz.textField "credit" o)
      , date = fromMaybe "" (Zz.textField "date" o)
      , duration = Zz.numberField "duration" o
      , height = Zz.numberField "height" o
      , license = fromMaybe "" (Zz.textField "license" o)
      , lang = fromMaybe "" (Zz.textField "lang" o)
      }

{- | 取一段并看片。长视频只取前四分钟（真真一次最多取五分钟）。同一个文件以前登记过的沿用原来的编号。
-}
fetchOne :: Studio -> Want -> Candidate -> IO (Maybe Clip)
fetchOne studio want c = do
  let request window =
        object $
          ["url" .= c.url, "page" .= c.page, "media" .= (if T.null c.credit then "原文网页" else c.credit)]
            <> ["title" .= c.title | not (T.null c.title)]
            <> ["date" .= c.date | validDate c.date]
            <> ["license" .= c.license | not (T.null c.license)]
            <> ["lang" .= c.lang | not (T.null c.lang)]
            <> (if window then ["start" .= (0 :: Double), "end" .= (240 :: Double)] else [])
      long = maybe False (> 290) c.duration
  first <- Zz.callWithin 300 studio.zz "fetch-video" (request long)
  -- 不知道时长的长视频会超出上限：只取前四分钟再试一次。
  reply <- case first of
    Right v | not long, not (Zz.isOk v), any ("start" `T.isInfixOf`) (Zz.problemsOf v) -> Zz.callWithin 300 studio.zz "fetch-video" (request True)
    _ -> pure first
  case reply of
    Left why -> warn studio.logger ("实拍·" <> want.label <> "：取片没有做成（" <> c.url <> "）：" <> why) >> pure Nothing
    Right v | not (Zz.isOk v) -> warn studio.logger ("实拍·" <> want.label <> "：取片没有做成（" <> c.url <> "）：" <> T.intercalate "；" (Zz.problemsOf v)) >> pure Nothing
    Right v -> case field "asset" v of
      Just (Object asset) -> do
        let file = case KeyMap.lookup "file" asset of
              Just (String f) -> f
              _ -> ""
            asset' = Object (if maybe True (== String "") (KeyMap.lookup "credit" asset) then KeyMap.insert "credit" (String (if T.null c.credit then "原文网页" else c.credit)) asset else asset)
        n <- atomicModifyIORef' studio.counter \k -> (k + 1, k + 1)
        let candidateKey = "vid-" <> tshow n
        key <- atomicModifyIORef' studio.assets \known ->
          case [k | (k, Object a) <- Map.toList known, KeyMap.lookup "file" a == Just (String file)] of
            k : _ -> (known, k)
            [] -> (Map.insert candidateKey asset' known, candidateKey)
        let clip0 =
              Clip
                { key
                , title = fromMaybe c.title (Zz.textField "title" v)
                , credit = case KeyMap.lookup "credit" asset of
                    Just (String t) | not (T.null t) -> t
                    _ -> c.credit
                , date = c.date
                , width = maybe 0 round (Zz.numberField "width" v)
                , height = maybe 0 round (Zz.numberField "height" v)
                , duration = fromMaybe 0 (Zz.numberField "duration" v)
                , shots = [s | o <- objects "shots" v, Just s <- [shotOf o]]
                , sheets = [t | String t <- maybe [] toList (arrayField "sheets" v)]
                }
        views <- studio.vet want.context clip0
        pure case views of
          Nothing -> Nothing
          Just m -> Just clip0{shots = [s{view = Map.lookup s.n m} | s <- clip0.shots]}
      _ -> pure Nothing
 where
  validDate d = T.length d == 10 && T.index d 4 == '-'

shotOf :: Value -> Maybe ClipShot
shotOf o = do
  n <- round <$> Zz.numberField "n" o
  start <- Zz.numberField "start" o
  end <- Zz.numberField "end" o
  pure ClipShot{n, start, end, flags = [t | String t <- maybe [] toList (arrayField "flags" o)], view = Nothing}

field :: Text -> Value -> Maybe Value
field key = \case
  Object o -> KeyMap.lookup (Key.fromText key) o
  _ -> Nothing

arrayField :: Text -> Value -> Maybe Array
arrayField key v = case field key v of
  Just (Array xs) -> Just xs
  _ -> Nothing

objects :: Text -> Value -> [Value]
objects key v = maybe [] toList (arrayField key v)
