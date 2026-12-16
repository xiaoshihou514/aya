{- | 视频两个节目共用的部件：分镜脚本的类型与 JSON（真真的分镜格式第 1 版）、撰稿交来的“镜头”、
交稿时的检查，以及包装真真工具（@check_speech@、@find_images@、@make_chart@、@preview_scene@）的陆吾工具。

撰稿智能体交的是镜头：画面模板、模板数据与逐句配音。程序把它们拼进一份只有片头、这些镜头与片尾的
小分镜，一次登录里交给 @zz@ 做三件事：校验分镜（模板字段、字数、步数、素材、画面节奏，F2）、
出处检查（句中的数字、数字卡与引语卡的原文片段，G 组）与逐句的播音稿检查（@check-speech@）。
模板的字段与上限只写在真真的模板目录里（V1），这里不重复，提示词里的模板说明也取自它。
-}
module Aya.Video.Shots (
  -- * 分镜
  Line (..),
  Scene (..),
  Storyboard (..),
  storyboardJson,
  withAssets,
  withScenes,
  sceneJson,
  scene,
  setItem,
  setPriority,
  setReserve,
  setMinSeconds,
  setMotion,
  like,
  imageAsset,
  referencedAssets,

  -- * 节目
  Made (..),

  -- * 镜头
  ShotInput (..),
  LineInput (..),
  shotScene,
  shotSchema,

  -- * 工作台
  Studio (..),
  newStudio,
  addAsset,
  addSources,
  catalogFor,

  -- * 检查
  Checked (..),
  Doubt (..),
  checkScenes,
  validateBoard,
  relocate,
  broadcastProblems,

  -- * 工具
  checkSpeechTool,
  findImagesTool,
  makeChartTool,
  previewTool,

  -- * 辅助
  pacingLimit,
  modelCredit,
  sceneSeconds,
  digitsIn,
  clip,
) where

import Aya.Log (Log)
import Aya.Runtime (StepReport (..), compiled, textResult, tshow)
import Aya.Video.Zz (Zz)
import Aya.Video.Zz qualified as Zz
import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isDigit)
import Data.Foldable (toList)
import Data.IORef
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day)
import Data.Vector qualified as V
import Luwu qualified as L
import Luwu.Agent.Tool qualified as LT
import Luwu.Schema.Builders qualified as S

--------------------------------------------------------------------------------
-- 分镜
--------------------------------------------------------------------------------

-- | 一句配音：角色、显示文字（字幕）、第几步、出处编号、句后停顿。
data Line = Line
  { voice :: Text
  , text :: Text
  , step :: Int
  , refs :: [Text]
  , pause :: Maybe Double
  }
  deriving stock (Show, Eq)

-- | 一个画面。
data Scene = Scene
  { sceneId :: Text
  , template :: Text
  , payload :: Value
  -- ^ 模板数据（@data@）。
  , steps :: Int
  , sentences :: [Line]
  , motion :: Maybe Text
  , minSeconds :: Maybe Double
  , priority :: Int
  -- ^ 时长超了先删数字大的；0 不删。
  , item :: Maybe Text
  -- ^ 同一条稿件的几个画面写同一个值。
  , reserve :: Bool
  -- ^ 候补：时长不够时才用。
  }
  deriving stock (Show)

-- | 默认设置的画面。
scene :: Text -> Text -> Value -> [Line] -> Scene
scene sceneId template payload sentences =
  Scene
    { sceneId
    , template
    , payload
    , steps = maximum (1 : map (.step) sentences)
    , sentences
    , motion = Nothing
    , minSeconds = Nothing
    , priority = 0
    , item = Nothing
    , reserve = False
    }

-- | 同一条稿件的几个画面写同一个值。
setItem :: Text -> Scene -> Scene
setItem i s = s{item = Just i}

-- | 时长超了先删数字大的。
setPriority :: Int -> Scene -> Scene
setPriority p s = s{priority = p}

-- | 候补：时长不够时才用。
setReserve :: Scene -> Scene
setReserve s = s{reserve = True}

setMinSeconds :: Double -> Scene -> Scene
setMinSeconds m s = s{minSeconds = Just m}

setMotion :: Maybe Text -> Scene -> Scene
setMotion m s = s{motion = m}

-- | 改过句子的画面保留原画面的运镜、最短时长、优先级与稿件标记。
like :: Scene -> Scene -> Scene
like new old = new{motion = old.motion, minSeconds = old.minSeconds, priority = old.priority, item = old.item, reserve = old.reserve}

data Storyboard = Storyboard
  { boardId :: Text
  , title :: Text
  , date :: Text
  , program :: Text
  , target :: Double
  -- ^ 目标秒数。
  , tolerance :: Double
  , adjustSpeed :: Bool
  , maxScene :: Double
  , chapters :: [(Text, Text)]
  -- ^ 章名与第一个画面的编号。
  , assets :: Map.Map Text Value
  , scenes :: [Scene]
  }

withAssets :: Map.Map Text Value -> Storyboard -> Storyboard
withAssets known sb = rebuild known sb.scenes sb

withScenes :: [Scene] -> Storyboard -> Storyboard
withScenes scenes sb = rebuild sb.assets scenes sb

rebuild :: Map.Map Text Value -> [Scene] -> Storyboard -> Storyboard
rebuild assets scenes sb =
  Storyboard
    { boardId = sb.boardId
    , title = sb.title
    , date = sb.date
    , program = sb.program
    , target = sb.target
    , tolerance = sb.tolerance
    , adjustSpeed = sb.adjustSpeed
    , maxScene = sb.maxScene
    , chapters = sb.chapters
    , assets
    , scenes
    }

storyboardJson :: Storyboard -> Value
storyboardJson sb =
  object
    [ "version" .= (1 :: Int)
    , "id" .= sb.boardId
    , "title" .= sb.title
    , "date" .= sb.date
    , "program" .= sb.program
    , "target" .= object ["seconds" .= sb.target, "tolerance" .= sb.tolerance, "adjust_speed" .= sb.adjustSpeed]
    , "pacing" .= object ["max_scene_seconds" .= sb.maxScene]
    , "chapters" .= [object ["title" .= t, "start" .= s] | (t, s) <- sb.chapters, s `elem` map (.sceneId) sb.scenes]
    , "assets" .= Map.restrictKeys sb.assets (referencedAssets sb.assets sb.scenes)
    , "scenes" .= map sceneJson sb.scenes
    ]

sceneJson :: Scene -> Value
sceneJson s =
  object $
    [ "id" .= s.sceneId
    , "template" .= s.template
    , "data" .= s.payload
    , "lines" .= map lineJson s.sentences
    ]
      <> ["steps" .= s.steps | s.steps > 1]
      <> ["motion" .= m | Just m <- [s.motion]]
      <> ["min_seconds" .= m | Just m <- [s.minSeconds]]
      <> ["priority" .= s.priority | s.priority > 0]
      <> ["item" .= i | Just i <- [s.item]]
      <> ["reserve" .= True | s.reserve]
 where
  lineJson l =
    object $
      ["voice" .= l.voice, "text" .= l.text, "step" .= l.step]
        <> ["refs" .= l.refs | not (null l.refs)]
        <> ["pause" .= p | Just p <- [l.pause]]

-- | 图片素材：文件（相对于远程工作目录，或远程的绝对路径）与署名。
imageAsset :: Text -> Text -> Value
imageAsset file credit = object ["kind" .= ("image" :: Text), "file" .= file, "credit" .= credit]

-- | 画面数据里引用到的素材编号（数据里的字符串恰好是某个素材编号）。
referencedAssets :: Map.Map Text Value -> [Scene] -> Set.Set Text
referencedAssets known scenes = Set.fromList [t | t <- concatMap (strings . (.payload)) scenes, Map.member t known]
 where
  strings = \case
    String t -> [t]
    Array xs -> concatMap strings (toList xs)
    Object o -> concatMap strings (KeyMap.elems o)
    _ -> []

--------------------------------------------------------------------------------
-- 节目
--------------------------------------------------------------------------------

-- | 一个节目做出来的东西：分镜（没能做成时为空）、各智能体的记录、说明，以及另存的中间结果。
data Made = Made
  { board :: Maybe Storyboard
  , reports :: [StepReport]
  , notes :: [Text]
  , extras :: [(FilePath, Value)]
  -- ^ 文件名与内容，写进 @video/<节目>/@。
  }

--------------------------------------------------------------------------------
-- 镜头
--------------------------------------------------------------------------------

-- | 撰稿交来的一个镜头。
data ShotInput = ShotInput
  { shotTemplate :: Text
  , shotData :: Value
  , shotMotion :: Maybe Text
  , shotLines :: [LineInput]
  }

data LineInput = LineInput
  { lineText :: Text
  , lineVoice :: Maybe Text
  , lineStep :: Maybe Int
  , lineRefs :: [Text]
  }

instance FromJSON ShotInput where
  parseJSON = withObject "镜头" \o ->
    ShotInput
      <$> o .: "template"
      <*> o .:? "data" .!= Object mempty
      <*> o .:? "motion"
      <*> o .: "lines"

instance FromJSON LineInput where
  parseJSON = \case
    String t -> pure (LineInput t Nothing Nothing [])
    value ->
      withObject
        "句子"
        ( \o ->
            LineInput
              <$> o .: "text"
              <*> o .:? "voice"
              <*> o .:? "step"
              <*> (o .:? "refs" >>= maybe (pure []) refList)
        )
        value
   where
    refList = \case
      String t -> pure [t]
      other -> parseJSON other

{- | 镜头变成画面。没写步号的句子沿用上一句的步号；没写角色的用节目的默认角色；
@extraRefs@ 加在每一句的出处上（简报的句子都出自所配的稿件）。
-}
shotScene :: Text -> [Text] -> Text -> ShotInput -> Scene
shotScene defaultVoice extraRefs sceneId shot =
  (scene sceneId shot.shotTemplate shot.shotData sentences){motion = shot.shotMotion}
 where
  sentences = go 1 shot.shotLines
  go _ [] = []
  go current (l : rest) =
    let k = maybe current (max 1) l.lineStep
     in Line{voice = fromMaybe defaultVoice l.lineVoice, text = T.strip l.lineText, step = k, refs = nub (l.lineRefs <> extraRefs), pause = Nothing} : go k rest

-- | 镜头的参数模式。@templates@ 是可用的模板，@voices@ 是可用的角色。
shotSchema :: [Text] -> [Text] -> Bool -> Value
shotSchema templates voices withRefs =
  S.obj
    [ ("template", S.Required (S.enumOf (map String templates) (note "画面模板名，字段见系统提示里的模板目录")))
    , ("data", S.Required (S.obj [] S.defaultObjectOptions{S.objAnnotations = note "模板数据：按模板目录写字段；素材字段写素材编号", S.open = Just True}))
    , ("motion", S.Optional (S.enumOf (map String ["none", "push-in", "pull-out", "pan-left", "pan-right"]) (note "运镜，一般不写，用模板的默认值")))
    , ("lines", S.Required (S.arr lineSchema S.defaultArrOptions{S.arrAnnotations = note "这个画面的配音，按先后", S.minItems = Just 1}))
    ]
    S.defaultObjectOptions
 where
  note text = S.defaultAnnotations{S.description = Just text}
  lineSchema =
    S.obj
      ( [ ("text", S.Required (S.strDesc "一句配音（字幕显示的文字，数字写阿拉伯数字）"))
        , ("voice", S.Optional (S.enumOf (map String voices) (note ("角色，默认 " <> headOr "anchor" voices))))
        , ("step", S.Optional (S.int S.defaultNumberOptions{S.numberAnnotations = note "从第几步开始显示（逐项出现的模板用），默认沿用上一句", S.minimum = Just 1, S.maximum = Just 10}))
        ]
          <> [("refs", S.Optional (S.arr (S.strDesc "材料编号") S.defaultArrOptions{S.arrAnnotations = note "支持这句话的材料编号；含数字、日期、人名、引语的句子必须写"})) | withRefs]
      )
      S.defaultObjectOptions

--------------------------------------------------------------------------------
-- 工作台
--------------------------------------------------------------------------------

{- | 一个节目的工作台：远程的 zz、模板目录（Markdown）、真真的工具说明，以及已知的素材与原文。
素材与原文在撰稿过程中会增加（找到的图、做好的图表、新读的网页）。
-}
data Studio = Studio
  { zz :: Zz
  , catalog :: Text
  , tools :: Map.Map Text (Text, Value)
  -- ^ 真真的工具：说明与参数模式（@zz schema@）。
  , assets :: IORef (Map.Map Text Value)
  , sources :: IORef (Map.Map Text Text)
  -- ^ 出处编号到原文。
  , day :: Day
  , counter :: IORef Int
  , guide :: Text
  -- ^ 播音稿规范全文。
  , logger :: Log
  }

newStudio :: Zz -> Text -> Map.Map Text (Text, Value) -> Day -> Text -> Log -> Map.Map Text Value -> Map.Map Text Text -> IO Studio
newStudio zz catalog tools day guide logger assets0 sources0 = do
  assets <- newIORef assets0
  sources <- newIORef sources0
  counter <- newIORef 0
  pure Studio{zz, catalog, tools, assets, sources, day, counter, guide, logger}

addAsset :: Studio -> Text -> Value -> IO ()
addAsset studio key value = modifyIORef' studio.assets (Map.insert key value)

addSources :: Studio -> Map.Map Text Text -> IO ()
addSources studio new = modifyIORef' studio.sources (`Map.union` new)

-- | 模板目录里这几个模板的说明（连同开头的通则）。
catalogFor :: Text -> [Text] -> Text
catalogFor markdown wanted = T.intercalate "\n" (preamble <> concat [body | (name, body) <- sections, name `elem` wanted])
 where
  (preamble, rest) = break isHeading (T.lines markdown)
  isHeading l = "### `" `T.isPrefixOf` l
  sections = split rest
  split [] = []
  split (h : ls) =
    let (body, more) = break isHeading ls
     in (T.takeWhile (/= '`') (T.drop 5 h), h : body) : split more

--------------------------------------------------------------------------------
-- 检查
--------------------------------------------------------------------------------

-- | 句中数字在原文里找不到相符的：深度报告不直接退回，交给核查。
data Doubt = Doubt
  { sceneId :: Text
  , text :: Text
  , reason :: Text
  }
  deriving stock (Show)

data Checked = Checked
  { problems :: [Text]
  -- ^ 必须改的。
  , doubts :: [Doubt]
  , seconds :: Map.Map Text Double
  -- ^ 每个画面的估计秒数（各句之和）。
  , warnings :: [Text]
  }

{- | 检查一组画面：拼成只有片头、这些画面与片尾的小分镜，一次登录里校验、查出处、逐句查播音稿。
@strict@ 为真时，句中数字对不上原文也算问题（简报）；否则记为存疑（深度报告，交给核查）。
数字卡、引语卡、大事记与各方说法的原文片段对不上的，一律算问题。
-}
checkScenes :: Studio -> Double -> Bool -> [Scene] -> IO Checked
checkScenes studio maxScene strict scenes = do
  known <- readIORef studio.assets
  texts <- readIORef studio.sources
  let mini =
        Storyboard
          { boardId = "check"
          , title = "检查"
          , date = "2026-01-01"
          , program = "检查"
          , target = 60
          , tolerance = 0.5
          , adjustSpeed = False
          , maxScene
          , chapters = []
          , assets = known
          , scenes = bookend "_open" "opening" (object ["program" .= ("检查" :: Text)]) : scenes <> [bookend "_end" "outro" (object ["text" .= ("完" :: Text)])]
          }
      board = storyboardJson mini
      -- 只有片头片尾的分镜：两者估计秒数之差就是这些画面在成片里大约占的秒数（含句间与画面间的停顿）。
      bare = storyboardJson (withScenes [s | s <- mini.scenes, s.sceneId `elem` ["_open", "_end"]] mini)
      used = nub (concatMap (concatMap (.refs) . (.sentences)) scenes)
      wanted = Map.restrictKeys texts (Set.fromList used)
      unknownRefs = [r | r <- used, not (Map.member r texts)]
      allLines = [(s.sceneId, j, l) | s <- scenes, (j, l) <- zip [1 :: Int ..] s.sentences]
      requests =
        [("validate", object ["storyboard" .= board]), ("validate", object ["storyboard" .= bare])]
          <> [("evidence", object ["storyboard" .= board, "sources" .= wanted]) | not (Map.null wanted)]
          <> [("check-speech", object ["text" .= l.text, "voice" .= l.voice]) | (_, _, l) <- allLines]
  replies <- Zz.batch studio.zz requests
  let (validated, rest0) = splitAt 1 replies
      (bareValidated, rest) = splitAt 1 rest0
      (evidenced, speeches) = if Map.null wanted then ([], rest) else splitAt 1 rest
      ids = "_open" : map (.sceneId) scenes <> ["_end"]
      located = relocate ids
      validateProblems = case validated of
        [Right v] | Zz.isOk v -> []
        [Right v] -> map located (Zz.problemsOf v)
        [Left why] -> ["校验没有做成：" <> why]
        _ -> []
      evidenceResults = case evidenced of
        [Right v] -> resultsOf v
        _ -> []
      mismatches = [(where', kind, t, reason) | r <- evidenceResults, Just "mismatch" <- [field "verdict" r], let where' = located (fromMaybe "" (field "where" r)), let kind = fromMaybe "" (field "kind" r), let t = fromMaybe "" (field "text" r), let reason = fromMaybe "" (field "reason" r)]
      evidenceProblems =
        [ where' <> "：“" <> clip 30 t <> "”与原文不符：" <> reason
        | (where', kind, t, reason) <- mismatches
        , strict || kind /= "sentence"
        ]
      doubts =
        [ Doubt{sceneId = sceneOf where', text = t, reason}
        | not strict
        , (where', kind, t, reason) <- mismatches
        , kind == "sentence"
        ]
      evidenceFailure = case evidenced of
        [Left why] -> ["出处检查没有做成：" <> why]
        _ -> []
      speechResults = zip allLines speeches
      speechProblems =
        concat
          [ case reply of
              Right v -> ["镜头“" <> sid <> "”第 " <> tshow j <> " 句“" <> clip 24 l.text <> "”：" <> dropSentenceTag p | p <- Zz.problemsOf v]
              Left why -> ["播音稿检查没有做成：" <> why]
          | ((sid, j, l), reply) <- speechResults
          ]
      warnings =
        concat
          [ ["镜头“" <> sid <> "”第 " <> tshow j <> " 句：" <> dropSentenceTag w | w <- listField "warnings" v]
          | ((sid, j, _), Right v) <- speechResults
          ]
      raw = Map.fromListWith (+) [(sid, fromMaybe (estimate l.text) (Zz.numberField "seconds" v)) | ((sid, _, l), Right v) <- speechResults]
      -- 逐句的秒数不含句间停顿与画面的最短时长，按 zz 对整组画面的估计等比放大。
      estimated = case (validated, bareValidated) of
        ([Right v], [Right b]) -> (-) <$> Zz.numberField "estimated_seconds" v <*> Zz.numberField "estimated_seconds" b
        _ -> Nothing
      ratio = case estimated of
        Just e | sum raw > 0, e > 0 -> max 1 (e / sum raw)
        _ -> 1.1
      seconds = Map.map (* ratio) raw
      refProblems = ["出处编号“" <> r <> "”不是已知的材料（见材料表）" | r <- unknownRefs]
  pure
    Checked
      { problems = nub (refProblems <> validateProblems <> evidenceFailure <> evidenceProblems <> speechProblems <> concatMap broadcastProblems [l.text | s <- scenes, l <- s.sentences])
      , doubts
      , seconds
      , warnings
      }
 where
  bookend sid template payload = scene sid template payload [Line{voice = "anchor", text = "本节目由人工智能生成。", step = 1, refs = [], pause = Nothing}]
  resultsOf = \case
    Object o | Just (Array xs) <- KeyMap.lookup "results" o -> toList xs
    _ -> []
  field key = \case
    Object o | Just (String t) <- KeyMap.lookup (Key.fromText key) o -> Just t
    _ -> Nothing
  listField key = \case
    Object o | Just (Array xs) <- KeyMap.lookup (Key.fromText key) o -> [t | String t <- toList xs]
    _ -> []
  sceneOf where' = T.takeWhile (/= '”') (T.drop 1 (snd (T.breakOn "“" where')))
  dropSentenceTag p = fromMaybe p (T.stripPrefix "第1句：" p)
  estimate t = fromIntegral (T.length t) / 4.2

{- | 把问题里的“scenes[3]”换成画面编号（“镜头“A05-1””），模型看得懂指的是哪个镜头。
-}
relocate :: [Text] -> Text -> Text
relocate ids = go
 where
  go t = case T.breakOn "scenes[" t of
    (before, after)
      | T.null after -> before
      | otherwise ->
          let digits = T.takeWhile isDigit (T.drop 7 after)
              rest = T.drop (7 + T.length digits) after
           in case (T.stripPrefix "]" rest, readIndex digits) of
                (Just rest', Just k) | k < length ids -> before <> "镜头“" <> (ids !! k) <> "”" <> go (dropParen rest')
                _ -> before <> "scenes[" <> go (T.drop 7 after)
  readIndex d = if T.null d then Nothing else Just (read (T.unpack d) :: Int)
  -- zz 有时在位置后面括注画面编号，例如“scenes[1].lines[0]（s02）”，换成编号后就多余了。
  dropParen r = case T.stripPrefix "（" r of
    Just inner | (_, close) <- T.breakOn "）" inner, not (T.null close), T.length (fst (T.breakOn "）" inner)) < 40 -> T.drop 1 close
    _ -> r

-- | 校验整部分镜。返回估计秒数与问题。
validateBoard :: Studio -> Storyboard -> IO (Maybe Double, [Text], [Text])
validateBoard studio sb = do
  reply <- Zz.call studio.zz "validate" (object ["storyboard" .= storyboardJson sb])
  pure case reply of
    Left why -> (Nothing, ["校验没有做成：" <> why], [])
    Right v ->
      ( Zz.numberField "estimated_seconds" v
      , if Zz.isOk v then [] else map (relocate (map (.sceneId) sb.scenes)) (Zz.problemsOf v)
      , case v of
          Object o | Just (Array xs) <- KeyMap.lookup "warnings" o -> [t | String t <- toList xs]
          _ -> []
      )

-- | 播音稿里不该有的印刷用语与转述套话（真真的 check-speech 之外，本报的要求）。
broadcastProblems :: Text -> [Text]
broadcastProblems t =
  [ "“" <> clip 24 t <> "”：不用“" <> w <> "”，播音稿要直接说出来" | w <- ["上图", "下图", "如下", "上述", "见表", "如图"], w `T.isInfixOf` t ]
    <> [ "“" <> clip 24 t <> "”：不写“" <> w <> "”，交代一次来源后直接说行为主体" | w <- ["报道说", "消息说", "报道称", "据悉", "众所周知", "值得注意的是"], w `T.isInfixOf` t ]
    <> [ "“" <> clip 24 t <> "”：不用口语词“" <> w <> "”" | w <- ["啥", "没准", "咋", "搞"], w `T.isInfixOf` t ]
    <> [ "“" <> clip 24 t <> "”：字幕里不能有链接" | any (`T.isInfixOf` t) ["http://", "https://", "www."] ]

--------------------------------------------------------------------------------
-- 工具
--------------------------------------------------------------------------------

-- | 真真的工具说明与参数模式；没有时用占位。
zzTool :: Studio -> Text -> (Text, Value)
zzTool studio name = Map.findWithDefault ("（真真没有提供这个工具的说明）", object ["type" .= ("object" :: Text)]) name studio.tools

-- | 播音稿检查。
checkSpeechTool :: Studio -> Text -> LT.SomeTool
checkSpeechTool studio defaultVoice =
  compiled $
    L.agentTool "check_speech" description (L.jsonParams parameters) \_ (params :: Value) _ _ -> do
      let request = case params of
            Object o | not (KeyMap.member "voice" o) -> Object (KeyMap.insert "voice" (String defaultVoice) o)
            other -> other
      reply <- Zz.call studio.zz "check-speech" request
      pure case reply of
        Left why -> LT.errorToolResult ("检查没有做成：" <> why)
        Right v | not (Zz.isOk v) -> LT.errorToolResult (T.unlines (Zz.problemsOf v))
        Right v ->
          textResult . T.unlines $
            ["约 " <> maybe "?" (T.pack . show . round1) (Zz.numberField "seconds" v) <> " 秒。"]
              <> case Zz.problemsOf v of
                [] -> ["没有必须改的问题。"]
                ps -> "必须改：" : map ("- " <>) ps
              <> case listOf "warnings" v of
                [] -> []
                ws -> "提醒：" : map ("- " <>) ws
              <> ["配音读作：" <> s | Just s <- [Zz.textField "speech" v]]
 where
  (description, parameters) = zzTool studio "check_speech"

-- | 从原文网页里找图，找到的图登记为素材，编号形如 web-3。
findImagesTool :: Studio -> IORef Int -> LT.SomeTool
findImagesTool studio budget =
  compiled $
    L.agentTool "find_images" (description <> " 每次运行有次数上限。") (L.jsonParams parameters) \_ (params :: Value) _ _ -> do
      left <- atomicModifyIORef' budget \n -> (n - 1, n)
      if left <= 0
        then pure (LT.errorToolResult "找图的次数已经用完，用已有的图或文字卡。")
        else do
          let request = case params of
                Object o -> Object (KeyMap.insert "date" (toJSON (show studio.day)) (KeyMap.insert "max" (Number (fromIntegral (maxImages o))) o))
                other -> other
          reply <- Zz.call studio.zz "find-images" request
          case reply of
            Left why -> pure (LT.errorToolResult ("找图没有做成：" <> why))
            Right v | not (Zz.isOk v) -> pure (LT.errorToolResult (T.unlines (Zz.problemsOf v)))
            Right v -> do
              found <- mapM register (objectsOf "images" v)
              pure . textResult . T.unlines $
                (if null found then ["没有找到可用的图。"] else "找到的图（在画面的图片字段里写编号）：" : found)
                  <> ["没用上的：" <> T.intercalate "；" ns | let ns = listOf "notes" v, not (null ns)]
 where
  (description, fullParameters) = zzTool studio "find_images"
  -- 文章日期由程序填（当期的日期），不让模型写。
  parameters = withoutProperty "date" fullParameters
  maxImages o = case KeyMap.lookup "max" o of
    Just (Number n) -> max 1 (min 4 (round n)) :: Int
    _ -> 3
  register image = do
    n <- atomicModifyIORef' studio.counter \k -> (k + 1, k + 1)
    let key = "web-" <> tshow n
        file = fromMaybe "" (Zz.textField "file" image)
        credit = fromMaybe "原文网页" (Zz.textField "credit" image)
        size = maybe "" (\w -> tshow (round w :: Int)) (Zz.numberField "width" image) <> "×" <> maybe "" (\h -> tshow (round h :: Int)) (Zz.numberField "height" image)
    addAsset studio key (imageAsset file credit)
    pure ("- " <> key <> "：" <> size <> "，署名 " <> credit)

-- | 做图表：当场核对出处，合格的登记为素材。
makeChartTool :: Studio -> IORef Int -> LT.SomeTool
makeChartTool studio budget =
  compiled $
    L.agentTool "make_chart" (description <> " 每次运行有次数上限，不合格的不算次数。") (L.jsonParams parameters) \_ (params :: Value) _ _ -> do
      left <- readIORef budget
      if left <= 0
        then pure (LT.errorToolResult "做图表的次数已经用完，改用数字卡（figures）。")
        else do
          texts <- readIORef studio.sources
          let wanted = [s | p <- objectsOf "points" params, Just s <- [Zz.textField "source" p]]
              missing = [s | s <- nub wanted, not (Map.member s texts)]
              request = case params of
                Object o -> Object (KeyMap.insert "sources" (toJSON (Map.restrictKeys texts (Set.fromList wanted))) o)
                other -> other
          if not (null missing)
            then pure (LT.errorToolResult ("这些出处编号没有原文：" <> T.intercalate "、" missing <> "。source 写材料表里的编号，先用 read_page 读过的网页才有原文。"))
            else do
              reply <- Zz.call studio.zz "make-chart" request
              case reply of
                Left why -> pure (LT.errorToolResult ("图表没有做成：" <> why))
                Right v | not (Zz.isOk v) -> pure (LT.errorToolResult ("图表没有通过核对：\n" <> T.unlines (map ("- " <>) (Zz.problemsOf v))))
                Right v -> case (Zz.textField "id" v, fieldOf "asset" v) of
                  (Just key, Just asset) -> do
                    atomicModifyIORef' budget \n -> (n - 1, ())
                    addAsset studio key asset
                    pure (textResult ("图表已通过核对，素材编号 " <> key <> "：在 chart 模板的 chart 字段里写这个编号。"))
                  _ -> pure (LT.errorToolResult "图表没有返回素材编号。")
 where
  (description, parameters) = zzTool studio "make_chart"

-- | 预览一个画面，只报告文字是否放得下（反代未必转发图片）。
previewTool :: Studio -> IORef Int -> LT.SomeTool
previewTool studio budget =
  compiled $
    L.agentTool "preview_scene" ("按模板与数据渲染一个画面，报告文字是否放得下（到最小字号仍放不下的字段）。每次运行有次数上限。") (L.jsonParams parameters) \_ (params :: Value) _ _ -> do
      left <- atomicModifyIORef' budget \n -> (n - 1, n)
      if left <= 0
        then pure (LT.errorToolResult "预览的次数已经用完。")
        else do
          known <- readIORef studio.assets
          let payload = fromMaybe (Object mempty) (fieldOf "data" params)
              probe = scene "preview" "anchor" payload []
              request = case params of
                Object o -> Object (KeyMap.insert "assets" (toJSON (Map.restrictKeys known (referencedAssets known [probe]))) (KeyMap.delete "assets" o))
                other -> other
          reply <- Zz.call studio.zz "preview" request
          pure case reply of
            Left why -> LT.errorToolResult ("预览没有做成：" <> why)
            Right v | not (Zz.isOk v) -> LT.errorToolResult (T.unlines (Zz.problemsOf v))
            Right v ->
              textResult case fieldOf "overflowed" v of
                Just (Bool True) -> "文字放不下（已缩到最小字号）：" <> T.intercalate "；" (listOf "overflow" v) <> "。请删短这些字段。"
                _ -> "画面渲染正常，文字都放得下。"
 where
  (_, parameters) = zzTool studio "preview_scene"

--------------------------------------------------------------------------------
-- 辅助
--------------------------------------------------------------------------------

-- | 从参数模式里去掉一个属性（连同 required 里的它）。
withoutProperty :: Text -> Value -> Value
withoutProperty name = \case
  Object o ->
    Object
      ( adjust "properties" (\case Object ps -> Object (KeyMap.delete (Key.fromText name) ps); other -> other)
          . adjust "required" (\case Array rs -> Array (V.filter (/= String name) rs); other -> other)
          $ o
      )
  other -> other
 where
  adjust key f o = maybe o (\v -> KeyMap.insert key (f v) o) (KeyMap.lookup key o)

{- | 检查与成片用的画面节奏上限：比提示词里给的上限宽一成。秒数是按字数估计的，
差零点几秒就退回只会让撰稿反复删字。
-}
pacingLimit :: Double -> Double
pacingLimit configured = configured * 1.1

-- | 片尾说明里的“撰稿：模型”：去掉提供商前缀，几个模型用顿号连起来，不超过 40 字。
modelCredit :: [StepReport] -> Text
modelCredit reports = clip 40 ("撰稿：" <> T.intercalate "、" (nub [short r.model | r <- reports, not (T.null r.model)]))
 where
  short = T.takeWhileEnd (\c -> c /= ':' && c /= '/')

-- | 每个画面的估计秒数之和。
sceneSeconds :: Checked -> [Scene] -> Double
sceneSeconds checked scenes = sum [Map.findWithDefault 0 s.sceneId checked.seconds | s <- scenes]

-- | 文字里有没有阿拉伯数字或汉字数字（粗查，用来决定哪些句子要带出处、要核查）。
digitsIn :: Text -> Bool
digitsIn = T.any (\c -> isDigit c || c `elem` ("〇一二三四五六七八九十百千万亿两" :: String))

clip :: Int -> Text -> Text
clip n t = if T.length t > n then T.take n t <> "…" else t

round1 :: Double -> Double
round1 x = fromIntegral (round (x * 10) :: Int) / 10

objectsOf :: Text -> Value -> [Value]
objectsOf key = \case
  Object o | Just (Array xs) <- KeyMap.lookup (Key.fromText key) o -> toList xs
  _ -> []

listOf :: Text -> Value -> [Text]
listOf key v = [t | String t <- objectsOf key v]

fieldOf :: Text -> Value -> Maybe Value
fieldOf key = \case
  Object o -> KeyMap.lookup (Key.fromText key) o
  _ -> Nothing

headOr :: a -> [a] -> a
headOr fallback = \case
  x : _ -> x
  [] -> fallback

