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
  storyboardFromJson,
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
  Clip (..),
  ClipShot (..),
  ShotView (..),
  usableShots,
  clipLine,
  stockClip,
  fillCuts,
  sourceCardProblems,
  citeOriginals,
  screened,
  commonsPhotos,
  addAsset,
  addSources,
  catalogFor,

  -- * 检查
  Checked (..),
  Doubt (..),
  Hint (..),
  Validated (..),
  checkScenes,
  validateBoard,
  hintsOf,
  returnedHints,
  targetLines,
  relocate,
  broadcastProblems,
  visualTemplates,
  visualScene,

  -- * 找图
  Found (..),
  findImages,
  foundLine,

  -- * 工具
  checkSpeechTool,
  findImagesTool,
  makeChartTool,
  makeMapTool,
  previewTool,
  locateTool,

  -- * 辅助
  pacingLimit,
  boardLimit,
  textRuns,
  textRunProblems,
  hintLine,
  limitImageUses,
  rescueKeywords,
  plainNarration,
  returnedHint,
  positionalHints,
  staticLimit,
  modelCredit,
  sceneSeconds,
  digitsIn,
  clip,
  fitText,
  payloadStrings,
) where

import Aya.Http (Http)
import Aya.Log (Log)
import Aya.Search (CommonsFile (..), searchCommons)
import Aya.Runtime (StepReport (..), arrayOf, choice, compiled, objectOf, stringField, textResult, tshow)
import Aya.Video.Spoken (lineProblems, markProblems, patternProblems, plainSpoken)
import Aya.Video.Zz (Zz)
import Aya.Video.Zz qualified as Zz
import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (parseMaybe)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isDigit, isSpace)
import Data.Foldable (toList)
import Data.IORef
import Control.Monad (forM)
import Data.List (mapAccumL, nub, partition)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Read qualified as TR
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
    , "scenes" .= zipWith opening (Nothing : map Just sb.scenes) sb.scenes
    ]
 where
  -- 照片接照片默认硬切；进入新的一章时硬切太突然（真真的 hard_cuts 也算它），改成叠化。
  starts = map snd sb.chapters
  opening prev s = case (prev, sceneJson s) of
    (Just p, Object o)
      | s.sceneId `elem` starts && all (`elem` visualTemplates) [p.template, s.template] ->
          Object (KeyMap.insert "transition" (String "dissolve") o)
    (_, v) -> v

{- | 读回 'storyboardJson' 写出的分镜（重新出片前补做看图校对用）。只认它写的字段；
画面的 @transition@ 不读，写出时按章节重新加。
-}
storyboardFromJson :: Value -> Maybe Storyboard
storyboardFromJson = parseMaybe \v -> flip (withObject "分镜") v \o -> do
  target <- o .: "target"
  pacing <- o .:? "pacing" .!= KeyMap.empty
  chapters <- o .:? "chapters" .!= []
  scenes <- o .: "scenes"
  Storyboard
    <$> o .: "id"
    <*> o .:? "title" .!= ""
    <*> o .:? "date" .!= ""
    <*> o .:? "program" .!= ""
    <*> target .: "seconds"
    <*> target .:? "tolerance" .!= 0
    <*> target .:? "adjust_speed" .!= False
    <*> (pacing .:? "max_scene_seconds" .!= 0)
    <*> mapM (withObject "章" \c -> (,) <$> c .: "title" <*> c .: "start") chapters
    <*> o .:? "assets" .!= Map.empty
    <*> mapM sceneOf scenes
 where
  sceneOf = withObject "画面" \o -> do
    sentences <- mapM lineOf =<< o .: "lines"
    Scene
      <$> o .: "id"
      <*> o .: "template"
      <*> o .:? "data" .!= Null
      <*> o .:? "steps" .!= maximum (1 : map (.step) sentences)
      <*> pure sentences
      <*> o .:? "motion"
      <*> o .:? "min_seconds"
      <*> o .:? "priority" .!= 0
      <*> o .:? "item"
      <*> o .:? "reserve" .!= False
  lineOf = withObject "配音" \o ->
    Line <$> o .: "voice" <*> o .: "text" <*> o .:? "step" .!= 1 <*> o .:? "refs" .!= [] <*> o .:? "pause"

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
  , linePoint :: Maybe Text
  -- ^ 这句的要点（上画面的大字），只有统稿的冷开场与结尾用。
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
    String t -> pure (LineInput t Nothing Nothing [] Nothing)
    value ->
      withObject
        "句子"
        ( \o ->
            LineInput
              <$> o .: "text"
              <*> o .:? "voice"
              <*> o .:? "step"
              <*> (o .:? "refs" >>= maybe (pure []) refList)
              <*> o .:? "point"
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
    , ("motion", S.Optional (S.enumOf (map String ["none", "push-in", "pull-out", "pan-left", "pan-right", "parallax"]) (note "运镜，一般不写，用模板的默认值；story 的横幅照片有前景与背景层次时可写 parallax（景深视差），人像特写不用")))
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
  , screen :: Map.Map Text Value -> [Text] -> IO (Map.Map Text (Bool, Text))
  -- ^ 撰稿之前的看图预审：素材登记与候选配图的编号，返回每张看成了的图能不能播、图里是什么。
  , banned :: IORef (Set.Set Text)
  -- ^ 预审判为不能播的图：撰稿再找图时也不列出。
  , vet :: Text -> Clip -> IO (Maybe (Map.Map Int ShotView))
  -- ^ 看实拍的镜头联络表：稿件或部分的说明、片段，返回每个镜头的判断；没有能看图的模型时为空。
  , clips :: IORef (Map.Map Text Clip)
  -- ^ 取到并看过的实拍片段（素材编号形如 vid-1）。
  }

newStudio :: Zz -> Text -> Map.Map Text (Text, Value) -> Day -> Text -> Log -> (Map.Map Text Value -> [Text] -> IO (Map.Map Text (Bool, Text))) -> (Text -> Clip -> IO (Maybe (Map.Map Int ShotView))) -> Map.Map Text Value -> Map.Map Text Text -> IO Studio
newStudio zz catalog tools day guide logger screen vet assets0 sources0 = do
  assets <- newIORef assets0
  sources <- newIORef sources0
  counter <- newIORef 0
  banned <- newIORef Set.empty
  clips <- newIORef Map.empty
  pure Studio{zz, catalog, tools, assets, sources, day, counter, guide, logger, screen, banned, vet, clips}

{- | 看图的模型对实拍里一个镜头的判断：类型（@scene@ 现场、@interview@ 人物采访，其余的不能用：
@studio@ 演播室、@reporter@ 记者出镜、@graphics@ 图表包装、@reject@ 不合出版规范、@unrelated@ 与稿件无关）
与画面里是什么。
-}
data ShotView = ShotView
  { kind :: Text
  , description :: Text
  }
  deriving stock (Show)

-- | 镜头表里的一个镜头（@zz fetch-video@ 的 @shots@），看过联络表以后带上判断。
data ClipShot = ClipShot
  { n :: Int
  , start :: Double
  , end :: Double
  , flags :: [Text]
  , view :: Maybe ShotView
  }
  deriving stock (Show)

-- | 一段取到的实拍：素材编号、说明、尺寸与镜头表。@sheets@ 是远程的镜头联络表。
data Clip = Clip
  { key :: Text
  , title :: Text
  , credit :: Text
  , date :: Text
  , width :: Int
  , height :: Int
  , duration :: Double
  , shots :: [ClipShot]
  , sheets :: [Text]
  }
  deriving stock (Show)

-- | 能用的镜头：看过、是现场或人物采访、不太短。
usableShots :: Clip -> [ClipShot]
usableShots c = [s | s <- c.shots, Just v <- [s.view], v.kind `elem` ["scene", "interview"], s.end - s.start >= 1.2]

-- | 给撰稿看的一段说明：编号、来源、尺寸，以及每个能用的镜头（编号、起止、类型、画面里是什么）。
clipLine :: Clip -> Text
clipLine c =
  c.key <> "：" <> c.credit <> (if T.null c.date then "" else "，" <> c.date) <> "，" <> tshow c.width <> "×" <> tshow c.height
    <> (if c.height < 720 then "（低清，只能用 tv 小电视）" else "")
    <> (if T.null c.title then "" else "，“" <> clip 40 c.title <> "”")
    <> "。能用的镜头："
    <> T.intercalate "；" [tshow s.n <> "（" <> secs s.start <> "～" <> secs s.end <> " 秒，" <> kindName v.kind <> "：" <> clip 40 v.description <> flagged s <> "）" | s <- take 14 (usableShots c), Just v <- [s.view]]
 where
  secs x = tshow (fromIntegral (round (x * 10) :: Int) / (10 :: Double))
  kindName = \case
    "interview" -> "采访"
    _ -> "现场"
  flagged s = (if null s.flags then "" else "，" <> T.intercalate "、" s.flags) <> (if s.end - s.start >= 12 then "，长镜头：可以用 in、out（片段里的秒数）截出几段分开用" else "")

{- | 检查并补全实拍画面（@footage@、@tv@）的镜头：素材必须是 @allowed@ 里的片段、镜头必须是看过判为能用的，
@type@ 按看图的判断填（撰稿不用写）；低清片段只能放进 @tv@。返回改过的画面数据与问题。
-}
fillCuts :: Map.Map Text Clip -> Set.Set Text -> Text -> Value -> (Value, [Text])
fillCuts known allowed template payload
  | template `notElem` footageTemplates = (payload, [])
  | otherwise = case payload of
      Object o | Just (Array cuts) <- KeyMap.lookup "cuts" o ->
        let results = map fix (toList cuts)
         in (Object (KeyMap.insert "cuts" (Array (V.fromList (map fst results))) o), concatMap snd results)
      _ -> (payload, [template <> " 画面要写 cuts（镜头列表）"])
 where
  fix = \case
    Object c ->
      let clipKey = case KeyMap.lookup "clip" c of
            Just (String t) -> t
            _ -> ""
          shotNo = case KeyMap.lookup "shot" c of
            Just (Number x) -> round x :: Int
            _ -> 0
       in case Map.lookup clipKey known of
            Nothing -> (Object c, ["没有实拍素材“" <> clipKey <> "”：clip 写可用实拍里列出的编号"])
            Just found
              | Set.notMember clipKey allowed -> (Object c, ["实拍 " <> clipKey <> " 不是给这条稿件（这一部分）的，换用列给你的实拍"])
              | template == "footage" && found.height < 720 -> (Object c, ["实拍 " <> clipKey <> " 只有 " <> tshow found.height <> " 像素高，只能用 tv（小电视），不能用 footage"])
              | otherwise -> case [s | s <- usableShots found, s.n == shotNo] of
                  s : _ | Just v <- s.view -> (Object (KeyMap.insert "type" (String v.kind) c), [])
                  _ -> (Object c, ["实拍 " <> clipKey <> " 的镜头 " <> tshow shotNo <> " 不能用（不在能用的镜头里：演播室、记者出镜、图表包装、与稿件无关或太短），只选列出的镜头"])
    other -> (other, ["cuts 的每一项是 {clip, shot}"])

{- | 原文卡的出处：把摘录了的原文（@(出处编号, 原文)@ 里含有某一段的）补进这个画面每句配音的出处，
真真核对原文片段时只查画面各句写了的出处。
-}
citeOriginals :: [(Text, Text)] -> Scene -> Scene
citeOriginals originals s
  | s.template /= "source-card" || null cited = s
  | otherwise = s{sentences = [l{refs = nub (l.refs <> cited)} | l <- s.sentences]}
 where
  cited = [k | (k, t) <- originals, let h = squashText t, any (\p -> let q = squashText p in not (T.null q) && q `T.isInfixOf` h) (cardParagraphs s)]

cardParagraphs :: Scene -> [Text]
cardParagraphs s = case s.payload of
  Object o | Just (Array ps) <- KeyMap.lookup "paragraphs" o -> [t | String t <- toList ps]
  _ -> []

-- | 去掉空白、全角字母数字按半角算，用来逐字比对原文。
squashText :: Text -> Text
squashText = T.map halfWidth . T.filter (not . isSpace)
 where
  halfWidth c
    | c >= '\xFF01' && c <= '\xFF5E' = toEnum (fromEnum c - 0xFEE0)
    | c == '\x3000' = ' '
    | otherwise = c

{- | 原文卡（@source-card@）的原文必须逐字摘自原文：每一段（去掉空白、全角字母数字按半角算）都要出现在
@texts@ 里某一份原文中。不是原文卡的画面不查。
-}
sourceCardProblems :: [Text] -> Scene -> [Text]
sourceCardProblems texts s
  | s.template /= "source-card" = []
  | null texts = ["镜头“" <> s.sceneId <> "”：这里没有可以摘录的原文，不能用 source-card"]
  | otherwise =
      [ "镜头“" <> s.sceneId <> "”：原文卡的段落“" <> clip 30 p <> "”在原文里找不到，必须逐字摘录（不翻译、不改写、不拼接）"
      | p <- paragraphs
      , let k = squash p
      , not (T.null k)
      , not (any (k `T.isInfixOf`) haystacks)
      ]
 where
  haystacks = map squashText texts
  paragraphs = cardParagraphs s
  squash = squashText

{- | 把候选配图交给看图预审：返回筛图的函数，不能播的去掉，能播的说明后面写上图里是什么。
看不成的图原样留着（出片前的看图校对还会再看）。
-}
screened :: Studio -> [Text] -> IO ((Text, Text) -> Maybe (Text, Text))
screened studio keys = do
  known <- readIORef studio.assets
  verdicts <- studio.screen known keys
  modifyIORef' studio.banned (Set.union (Map.keysSet (Map.filter (not . fst) verdicts)))
  pure \(k, line) -> case Map.lookup k verdicts of
    Just (False, _) -> Nothing
    Just (True, d) | not (T.null d) -> Just (k, line <> "；图里是：" <> d)
    _ -> Just (k, line)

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
  -- ^ 播音稿的提醒与不退回的质量提示。
  , returnedLint :: [Hint]
  -- ^ 作为问题退回的质量提示（已写进 @problems@，文字见 'hintLine'）。
  }

-- | 真真的质量提示（R2）：代码、画面编号与中文说明。
data Hint = Hint
  { code :: Text
  , sceneId :: Text
  , message :: Text
  }

hintsOf :: Value -> [Hint]
hintsOf v =
  [ Hint{code, sceneId = fromMaybe "" (Zz.textField "scene" h), message = fromMaybe "" (Zz.textField "message" h)}
  | h <- objectsOf "hints" v
  , Just code <- [Zz.textField "code" h]
  ]

{- | 交稿检查时退回给撰稿的提示代码。小图（@image-small@）只作提醒：撰稿多半没有别的图可换。
实拍不在开头（@footage-first@）也只作提醒：新闻视频放在开头由 aya 自己查，维基共享资源的资料画面放在中间是对的。
模板连用（@template-run@）只有连着的是文字卡时才退回（见 'checkScenes'）：连着几条照片新闻是常态，
连着一分钟的文字卡不行。
-}
returnedHints :: [Text]
returnedHints = ["figure-is-date", "timeline-short", "voices-single", "anchor-empty", "anchor-repeat", "lower-third-label", "image-repeat-60s", "static-card", "footage-caption", "footage-held"]

-- | 维基共享资源上的资料画面（不是新闻视频）：不要求放在一条新闻的第一个画面。
stockClip :: Clip -> Bool
stockClip c = "维基共享资源" `T.isPrefixOf` c.credit

-- | 非文字画面的模板（与真真的节奏指标相同）。
visualTemplates :: [Text]
visualTemplates = ["story", "teasers", "front-page", "map", "chart", "diagram", "footage", "tv", "montage", "collage", "satellite", "source-card", "keyword"]

-- | 会动的真实画面：实拍、照片连切、剪报拼贴，以及照片画面（真真按运镜另算景深视差与细节推近）。
footageTemplates :: [Text]
footageTemplates = ["footage", "tv"]

visualScene :: Scene -> Bool
visualScene s = s.template `elem` visualTemplates || (s.template == "person" && isJust (Zz.textField "image" s.payload))

-- | 文字卡一步超过这么多秒算静止（真真的 static-card）。
staticLimit :: Double
staticLimit = 12

{- | 连续的文字画面（不是照片、图表之类，见 'visualTemplates'）：每段的秒数与起止画面，按先后。
@seconds@ 是 'Checked' 里各画面的估计秒数。
-}
textRuns :: Map.Map Text Double -> [Scene] -> [(Double, Text, Text)]
textRuns seconds scenes =
  [ (sum [Map.findWithDefault 0 x.sceneId seconds | x <- toList g], (NE.head g).sceneId, (NE.last g).sceneId)
  | g <- NE.groupBy (\a b -> isText a == isText b) scenes
  , isText (NE.head g)
  ]
 where
  isText = not . visualScene

{- | 连续文字画面超过 @limit@ 秒的地方，写成退回撰稿的问题。
-}
textRunProblems :: Double -> Map.Map Text Double -> [Scene] -> [Text]
textRunProblems limit seconds scenes =
  [ "从镜头“" <> a <> "”到“" <> b <> "”连续约 " <> tshow (round x :: Int) <> " 秒都是文字画面（不超过 " <> tshow (round limit :: Int) <> " 秒）：中间换成照片或图表，或把照片画面挪到中间"
  | (x, a, b) <- textRuns seconds scenes
  , x > limit
  ]

{- | 这条质量提示要不要退回撰稿（@templates@：画面编号到模板）。代码在 'returnedHints' 里的退回，另外：
静止画面只超出零点几秒的不退回（秒数是估计的，为这点差别重写一轮不值得）；同一模板连用只有连着的是
文字卡时才退回。
-}
returnedHint :: Map.Map Text Text -> Hint -> Bool
returnedHint templates h
  | h.code == "static-card" = any (> staticLimit + 0.5) (secondsIn h.message)
  | h.code == "template-run" = maybe False (`notElem` visualTemplates) (Map.lookup h.sceneId templates)
  | otherwise = h.code `elem` returnedHints

{- | 与画面先后有关的质量提示：只交了一部分画面时，前后的画面不是成片里的样子，要按整部分镜算。
-}
positionalHints :: [Text]
positionalHints = ["template-run", "image-repeat-60s", "anchor-repeat"]

{- | 关键词卡要叠在实拍、照片或卫星影像上。前面的照片在看图校对或限次时换成了主持卡（或撰稿本来就没放对）时，
这张关键词卡改成主持卡，配音原样保留：定稿校验不通过时会整张去掉画面，连同这几句配音一起丢掉。
-}
rescueKeywords :: Storyboard -> Storyboard
rescueKeywords sb = withScenes (snd (mapAccumL fix ("要点", Nothing) sb.scenes)) sb
 where
  under = ["story", "footage", "tv", "montage", "collage", "satellite"]
  fix (section, prev) s =
    let section' = fromMaybe section (sectionOf s)
        orphan = s.template == "keyword" && maybe True (`notElem` under) prev
        s'
          | orphan = s{template = "anchor", payload = object ["section" .= fitText 10 section', "text" .= fitText 60 (keywordText s)], steps = 1, motion = Nothing}
          | otherwise = s
     in ((section', Just s.template), s')
  keywordText s = case s.payload of
    Object o | Just (String t) <- KeyMap.lookup "text" o, not (T.null t) -> t
    _ -> T.concat (take 1 [l.text | l <- s.sentences])
  sectionOf s = case s.payload of
    Object o
      | s.template == "segment", Just (String n) <- KeyMap.lookup "name" o -> Just n
      | s.template == "chapter", Just (String n) <- KeyMap.lookup "title" o -> Just n
      | s.template == "anchor", Just (String n) <- KeyMap.lookup "section" o, not (T.null n) -> Just n
    _ -> Nothing

{- | 同一张图全片最多用两次（真真的规定）。按先后数，照片画面里超出的图去掉（主图超出时由这个画面的下一张
图接替）；画面只剩超出的图时原样留着，交给校验。别的模板用到的图只计数。
-}
limitImageUses :: Storyboard -> Storyboard
limitImageUses sb = withScenes (snd (mapAccumL fix Map.empty sb.scenes)) sb
 where
  isAsset t = Map.member t sb.assets
  countIn c ts = foldr (\t -> Map.insertWith (+) t (1 :: Int)) c ts
  fix counts s = case s.payload of
    Object o
      | s.template == "story"
      , Just (String main) <- KeyMap.lookup "image" o ->
          let extraObjects = [x | Just (Array xs) <- [KeyMap.lookup "images" o], x <- toList xs]
              imageOf = \case
                Object x | Just (String t) <- KeyMap.lookup "image" x -> Just t
                _ -> Nothing
              wanted = main : [t | Just t <- map imageOf extraObjects]
              keep _ [] = []
              keep c (t : ts)
                | Map.findWithDefault 0 t c >= 2 = keep c ts
                | otherwise = t : keep (Map.insertWith (+) t 1 c) ts
              kept = keep counts wanted
           in case kept of
                first : rest
                  | kept /= wanted ->
                      let extras = [x | x <- extraObjects, Just t <- [imageOf x], t `elem` rest]
                          o' = KeyMap.insert "image" (String first) (if null extras then KeyMap.delete "images" o else KeyMap.insert "images" (Array (V.fromList extras)) o)
                       in (countIn counts kept, s{payload = Object o'})
                _ -> (countIn counts (filter isAsset (payloadStrings s.payload)), s)
    _ -> (countIn counts (filter isAsset (payloadStrings s.payload)), s)

-- | 一条质量提示写成问题：“镜头“A05-1”：……”。
hintLine :: Hint -> Text
hintLine h = "镜头“" <> h.sceneId <> "”：" <> h.message

-- | 提示里“约 12.3 秒”这样的秒数；“超过 12 秒”的上限不算。
secondsIn :: Text -> [Double]
secondsIn message =
  [ x
  | piece <- drop 1 (T.splitOn "约 " message)
  , let (number, rest) = T.breakOn " 秒" piece
  , not (T.null rest)
  , Right (x, "") <- [TR.double number]
  ]

-- | 整部分镜的校验结果。
data Validated = Validated
  { estimated :: Maybe Double
  , problems :: [Text]
  , warnings :: [Text]
  , hints :: [Hint]
  , metrics :: Maybe Value
  -- ^ 按估计时长算的节奏指标（R3）。
  }

-- | 节奏指标里没有达到的目标，写成中文。
targetLines :: Value -> [Text]
targetLines metrics =
  [ name m <> " " <> shown v <> "（目标 " <> op <> " " <> shown g <> "）"
  | t <- objectsOf "targets" metrics
  , fieldOf "passed" t == Just (Bool False)
  , Just m <- [Zz.textField "metric" t]
  , let op = fromMaybe "" (Zz.textField "op" t)
  , Just v <- [Zz.numberField "value" t]
  , Just g <- [Zz.numberField "goal" t]
  ]
 where
  name = \case
    "visual_share" -> "非文字画面占比"
    "photos" -> "照片数"
    "items_without_visual" -> "没有照片或图表的稿件"
    "longest_text_run" -> "最长的连续文字卡段（秒）"
    "static_share" -> "静止画面占比"
    "image_repeats" -> "60 秒内重复用图"
    "hard_cuts" -> "硬切"
    "live_share" -> "会动的真实画面占比"
    "footage_share" -> "实拍占比"
    "text_share" -> "纯文字画面占比"
    "families" -> "画面族数"
    "footage_unlabelled" -> "没有署名的实拍镜头"
    "caption_seconds" -> "露出外文字幕的秒数"
    other -> other
  shown x = if x == fromIntegral (round x :: Int) then tshow (round x :: Int) else tshow (fromIntegral (round (x * 100) :: Int) / (100 :: Double))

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
      -- 人物卡、对比与关系图上的数字：真真查整部分镜时不看这几个字段，这里逐条送去查。
      claims = [(s.sceneId, t, rs) | s <- scenes, let rs = nub (concatMap (.refs) s.sentences), t <- cardClaims s]
      -- 关系图的格子随节点数变窄，字数不超上限也可能放不下，成片检查会因此不合格：先画一遍看看。
      diagrams = [s | s <- scenes, s.template == "diagram"]
      checkClaims = not (null claims) && not (Map.null wanted)
      requests =
        [("validate", object ["storyboard" .= board]), ("validate", object ["storyboard" .= bare])]
          <> [("evidence", object ["storyboard" .= board, "sources" .= wanted]) | not (Map.null wanted)]
          <> [("evidence", object ["items" .= [object ["kind" .= ("sentence" :: Text), "text" .= t, "refs" .= rs] | (_, t, rs) <- claims], "sources" .= wanted]) | checkClaims]
          <> [("check-speech", object ["text" .= l.text, "voice" .= l.voice]) | (_, _, l) <- allLines]
          <> [("preview", object ["template" .= s.template, "data" .= s.payload, "steps" .= s.steps]) | s <- diagrams]
  replies <- Zz.batch studio.zz requests
  let (validated, rest0) = splitAt 1 replies
      (bareValidated, rest) = splitAt 1 rest0
      (evidenced, rest1) = if Map.null wanted then ([], rest) else splitAt 1 rest
      (claimed, rest2) = if checkClaims then splitAt 1 rest1 else ([], rest1)
      (speeches, previews) = splitAt (length allLines) rest2
      clipped = [ "画面 " <> s.sceneId <> " 的文字放不下，会被截断：" <> T.intercalate "、" (nub (listOf "overflow" v)) <> "。请写短" | (s, Right v) <- zip diagrams previews, fieldOf "overflowed" v == Just (Bool True) ]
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
      evidenceFailure = nub [reason | Left why <- evidenced <> claimed, let reason = "出处检查没有做成：" <> why]
      claimProblems =
        [ "镜头“" <> sid <> "”画面上的“" <> clip 30 t <> "”与原文不符：" <> fromMaybe "" (field "reason" v)
        | [Right reply] <- [claimed]
        , ((sid, t, _), v) <- zip claims (resultsOf reply)
        , field "verdict" v == Just "mismatch"
        ]
          <> nub ["镜头“" <> sid <> "”画面上有数字，要在这个画面各句的 refs 里写出处" | (sid, _, []) <- claims]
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
      -- 质量提示（R2）：只看交来的这些画面，片头片尾是凑数的。
      templates = Map.fromList [(s.sceneId, s.template) | s <- scenes]
      lint = case validated of
        [Right v] | Zz.isOk v -> [h | h <- hintsOf v, Map.member h.sceneId templates]
        _ -> []
      returned = returnedHint templates
      hintText h = hintLine h <> oneStep h
      oneStep h = case Map.lookup h.sceneId templates of
        Just t | h.code == "static-card", t `elem` ["anchor", "quote", "chapter"] -> "（" <> t <> " 只有一步，不能分步：删短配音，或拆成要点不同的两张卡，或改用照片、数字卡、大事记）"
        _ -> ""
  pure
    Checked
      { problems = nub (refProblems <> validateProblems <> clipped <> evidenceFailure <> evidenceProblems <> claimProblems <> speechProblems <> [hintText h | h <- lint, returned h] <> concatMap broadcastProblems [l.text | s <- scenes, l <- s.sentences] <> concatMap narrationProblems scenes)
      , doubts
      , seconds
      , warnings = warnings <> [hintText h | h <- lint, not (returned h)]
      , returnedLint = [h | h <- lint, returned h]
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

{- | 人物卡、对比与关系图上含数字的文字（对比的一格连同这一行比的是什么）。
-}
cardClaims :: Scene -> [Text]
cardClaims s = filter (T.any isDigit) case s.template of
  "person" -> catMaybes [Zz.textField "identity" s.payload, Zz.textField "life" s.payload] <> listOf "points" s.payload
  "compare" -> [fromMaybe "" (Zz.textField "label" row) <> cell | row <- objectsOf "rows" s.payload, cell <- listOf "cells" row]
  "diagram" -> mapMaybe (Zz.textField "detail") (objectsOf "nodes" s.payload) <> mapMaybe (Zz.textField "label") (objectsOf "edges" s.payload)
  _ -> []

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

-- | 校验整部分镜：估计秒数、问题、警告、质量提示与节奏指标。
validateBoard :: Studio -> Storyboard -> IO Validated
validateBoard studio sb = do
  reply <- Zz.call studio.zz "validate" (object ["storyboard" .= storyboardJson sb])
  pure case reply of
    Left why -> Validated{estimated = Nothing, problems = ["校验没有做成：" <> why], warnings = [], hints = [], metrics = Nothing}
    Right v ->
      Validated
        { estimated = Zz.numberField "estimated_seconds" v
        , problems = if Zz.isOk v then [] else map (relocate (map (.sceneId) sb.scenes)) (Zz.problemsOf v)
        , warnings = listOf "warnings" v
        , hints = hintsOf v
        , metrics = fieldOf "metrics" v
        }

{- | 一个画面的口播稿：禁用的标点、套话与句式（引语只查标点），一句话要在这个画面里说完；
画面上的标题与要点同样不许用禁用的句式。照抄原文的画面（原文卡、引语卡）不查。
-}
narrationProblems :: Scene -> [Text]
narrationProblems s =
  [ "镜头“" <> s.sceneId <> "”：" <> p
  | p <-
      concat [if l.voice == "quote" then markProblems l.text else lineProblems l.text | l <- s.sentences]
        <> ["最后一句“" <> clip 24 l.text <> "”没有说完：长句可以在逗号处分成几行、分几步，但要在同一个镜头里用句号收住" | l : _ <- [reverse s.sentences], not (ended l.text)]
        <> ["画面上的" <> p | s.template `notElem` ["source-card", "quote"], t <- mapMaybe (`Zz.textField` s.payload) ["title", "text", "question"] <> listOf "points" s.payload, p <- patternProblems t]
  ]
 where
  ended t = maybe False (\(_, c) -> c `elem` ("。！？”" :: String)) (T.unsnoc (T.strip t))

{- | 出片前整理口播稿：没有经过检查的句子（退路里照读的原文、核查改写的句子）里的冒号与破折号换掉；
一句话在逗号处分成两行的，两行之间不另加停顿。配音逐行合成，每行末尾自带约半秒，正好是逗号的停顿；
再加句间停顿就有近一秒，听着像两句。
-}
plainNarration :: Storyboard -> Storyboard
plainNarration sb = withScenes [s{sentences = joined [plain l | l <- s.sentences]} | s <- sb.scenes] sb
 where
  plain l = Line{voice = l.voice, text = plainSpoken l.text, step = l.step, refs = l.refs, pause = l.pause}
  joined (l : rest@(next : _))
    | "，" `T.isSuffixOf` l.text, l.voice == next.voice = Line{voice = l.voice, text = l.text, step = l.step, refs = l.refs, pause = Just (fromMaybe 0 l.pause)} : joined rest
    | otherwise = l : joined rest
  joined ls = ls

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
              <> case Zz.problemsOf v <> maybe [] lineProblems (Zz.textField "text" request) of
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
          outcome <- findImages studio request
          barred <- readIORef studio.banned
          pure case outcome of
            Left why -> LT.errorToolResult ("找图没有做成：" <> why)
            Right (found0, notes) ->
              let (blocked, found) = partition ((`Set.member` barred) . (.key)) found0
               in textResult . T.unlines $
                    (if null found then ["没有找到可用的图。"] else "找到的图（在画面的图片字段里写编号）：" : map (("- " <>) . foundLine) found)
                      <> ["没用上的：" <> T.intercalate "；" notes | not (null notes)]
                      <> ["另有 " <> tshow (length blocked) <> " 张看图预审判为不能播（别家台标、截图等），没有列出" | not (null blocked)]
 where
  (description, fullParameters) = zzTool studio "find_images"
  -- 文章日期由程序填（当期的日期），不让模型写。
  parameters = withoutProperty "date" fullParameters
  maxImages o = case KeyMap.lookup "max" o of
    Just (Number n) -> max 1 (min 4 (round n)) :: Int
    _ -> 3

{- | 到维基共享资源检索资料照片（@limit@ 张），登记成素材。说明写文件名与文件说明（图里是什么），
署名写作者与许可。台湾当局官方的照片、地图、旗帜在检索时就筛掉了（'searchCommons'）。
-}
commonsPhotos :: Http -> Studio -> Int -> Text -> IO (Either Text [Found])
commonsPhotos http studio limit query = do
  hits <- searchCommons http limit query
  case hits of
    Left why -> pure (Left why)
    Right files -> Right . concat <$> forM files \file -> do
      outcome <- findImages studio (object ["url" .= file.page, "media" .= credit file, "max" .= (1 :: Int)])
      -- 文件页的“说明”多半是缩略图的版本说明；撰稿要看的是文件名与文件说明（图里是什么）。
      pure (either (const []) (\(fs, _) -> [Found{key = f.key, url = f.url, credit = f.credit, width = f.width, height = f.height, caption = about file, small = f.small, fresh = f.fresh} | f <- fs, f.fresh]) outcome)
 where
  about file =
    let name = T.strip (T.replace "_" " " (fst (T.breakOnEnd "." (fromMaybe file.title (T.stripPrefix "File:" file.title)))))
        named = T.dropWhileEnd (== '.') name
     in fitText 80 (named <> (if T.null file.description then "" else "；" <> file.description))
  -- 署名里不能有链接（真真的规定）：作者一栏是链接或网址时只写许可。
  credit file =
    let artist = if any (`T.isInfixOf` T.toLower file.artist) ["http", "www.", ".com", ".org", "/"] then "" else file.artist
     in fitText 40 ("维基共享资源：" <> (if T.null artist then "" else fitText 16 artist <> "，") <> file.license)

-- | 找到并登记成素材的一张图。
data Found = Found
  { key :: Text
  , url :: Text
  -- ^ 图片的原地址。
  , credit :: Text
  , width :: Int
  , height :: Int
  , caption :: Text
  , small :: Bool
  -- ^ 原图宽不到 800 像素，铺满画面会发虚。
  , fresh :: Bool
  -- ^ 这次新登记的；假的是以前从别的网页找到过的同一张图。
  }

{- | 从一个网页找图（@zz find-images@），把图登记成素材（编号 web-序号）。同一个文件只登记一次：
真真按感知散列把转载的同一张图合并成同一个文件，以前登记过的返回原来的编号（@fresh@ 为假）。
返回找到的图与没用上的图的说明。
-}
findImages :: Studio -> Value -> IO (Either Text ([Found], [Text]))
findImages studio request = do
  reply <- Zz.call studio.zz "find-images" request
  case reply of
    Left why -> pure (Left why)
    Right v | not (Zz.isOk v) -> pure (Left (T.intercalate "；" (Zz.problemsOf v)))
    Right v -> do
      let images = [(file, image) | image <- objectsOf "images" v, Just file <- [Zz.textField "file" image]]
          (maps, photos) = partition (looksLikeMap . snd) images
      found <- mapM (register (Zz.textField "credit" v)) photos
      pure (Right (found, listOf "notes" v <> ["看起来是地图或旗帜，不用：" <> fromMaybe "" (Zz.textField "url" image) | (_, image) <- maps]))
 where
  -- 地图要按中国大陆的标准审过才能用（真真的 map 模板经人确认后才启用），网页上的地图一律不用；旗帜、徽章也不是新闻照片。
  looksLikeMap image =
    let address = T.toLower (fromMaybe "" (Zz.textField "url" image))
        caption = T.toLower (fromMaybe "" (Zz.textField "caption" image))
     in any (`T.isInfixOf` address) ["map.", "map_", "map-", "_map", "-map", "/map", "%20map", "karte", "locator", "orthographic", "projection", ".svg", "flag_of", "flag-of", "coat_of_arms", "emblem"]
          || any (`T.isInfixOf` caption) ["地图", "示意图", "map of", " map", "locator"]
  register fallback (file, image) = do
    n <- atomicModifyIORef' studio.counter \k -> (k + 1, k + 1)
    let credit = fromMaybe (fromMaybe "原文网页" fallback) (Zz.textField "credit" image)
        candidate = "web-" <> tshow n
        sameFile a = Zz.textField "file" a == Just file
    (key, fresh) <- atomicModifyIORef' studio.assets \known ->
      case [k | (k, a) <- Map.toList known, sameFile a] of
        k : _ -> (known, (k, False))
        [] -> (Map.insert candidate (imageAsset file credit) known, (candidate, True))
    pure
      Found
        { key
        , url = fromMaybe "" (Zz.textField "url" image)
        , credit
        , width = maybe 0 round (Zz.numberField "width" image)
        , height = maybe 0 round (Zz.numberField "height" image)
        , caption = fromMaybe "" (Zz.textField "caption" image)
        , small = fieldOf "small" image == Just (Bool True)
        , fresh
        }

-- | 给撰稿看的一行：编号、尺寸、署名、说明。
foundLine :: Found -> Text
foundLine f =
  f.key <> "：" <> tshow f.width <> "×" <> tshow f.height <> "，署名 " <> f.credit
    <> (if T.null f.caption then "" else "，说明：" <> clip 50 f.caption)
    <> (if f.small then "（小图，铺满画面会发虚，尽量不用）" else "")
    <> (if f.fresh then "" else "（以前找到过的同一张图）")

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

{- | 做地图素材（地图由真真的程序逐条核对领土、断续线与称谓，通过的视野才能用）。
地名逐个查地名库，并要落在这个视野里；着色的地区与视野交给真真预览一遍，有问题就退回，合格的登记为素材。
-}
makeMapTool :: Studio -> IORef Int -> LT.SomeTool
makeMapTool studio budget =
  compiled $
    L.agentTool "make_map" "做一张地图素材，返回素材编号，写进 map 模板的 map 字段。地名先用 locate 查过更稳妥。每次运行有次数上限，不合格的不算次数。" (L.jsonParams parameters) \_ (params :: Value) _ _ -> do
      left <- readIORef budget
      let view = fromMaybe "" (Zz.textField "view" params)
          highlight = nub (listOf "highlight" params)
          pins = nub (listOf "pins" params)
      if left <= 0
        then pure (LT.errorToolResult "做地图的次数已经用完，交代地点改用 satellite 或文字卡。")
        else do
          located <- forM pins \p -> (,) p <$> Zz.call studio.zz "locate" (object ["place" .= p, "view" .= view])
          let bad =
                [ case r of
                    Left why -> p <> "：没有查成（" <> why <> "）"
                    Right v
                      | not (Zz.isOk v) -> p <> "：地名库里查不到，换用附近的城市、省会或首都"
                      | otherwise -> p <> "：不在“" <> view <> "”这个视野里，换一个视野或地名"
                | (p, r) <- located
                , case r of
                    Right v -> not (Zz.isOk v) || fieldOf "in_view" v == Just (Bool False)
                    Left _ -> True
                ]
          if not (null bad)
            then pure (LT.errorToolResult ("地图没有做成：\n" <> T.unlines (map ("- " <>) bad)))
            else do
              n <- atomicModifyIORef' studio.counter \k -> (k + 1, k + 1)
              let key = "map-" <> tshow n
                  asset = object (["kind" .= ("map" :: Text), "view" .= view] <> ["highlight" .= highlight | not (null highlight)] <> ["pins" .= pins | not (null pins)])
              reply <- Zz.call studio.zz "preview" (object ["template" .= ("map" :: Text), "data" .= object ["map" .= key], "assets" .= object [Key.fromText key .= asset]])
              case reply of
                Left why -> pure (LT.errorToolResult ("地图没有做成：" <> why))
                Right v | not (Zz.isOk v) -> pure (LT.errorToolResult ("地图没有通过核对：\n" <> T.unlines (map ("- " <>) (Zz.problemsOf v))))
                Right _ -> do
                  atomicModifyIORef' budget \b -> (b - 1, ())
                  addAsset studio key asset
                  pure . textResult $
                    "地图做好了，素材编号 " <> key <> "：在 map 模板的 map 字段里写这个编号。"
                      <> (if null pins then "没有标地名，只用一步。" else "标了 " <> tshow (length pins) <> " 个地名（" <> T.intercalate "、" pins <> "），逐个出现：可以分 1 到 " <> tshow (length pins) <> " 步，讲到哪个地名，那一步就标出它。")
 where
  parameters =
    objectOf
      [ ("view", S.Required (choice mapViews "地图视野：讲一国用这个国家的视野，讲几国用地区的视野"))
      , ("highlight", S.Optional (arrayOf (stringField "国家或地区的中文简称，例如“吉尔吉斯斯坦”“中国台湾”") 0 "着色的国家或地区，最多 4 个"))
      , ("pins", S.Optional (arrayOf (stringField "地名库里的地名，例如“比什凯克”") 0 "要标的地点，最多 4 个，按讲到的次序排"))
      ]

-- | 真真的九个地图视野。
mapViews :: [Text]
mapViews = ["中亚", "东亚", "东南亚", "日本", "朝鲜半岛", "中国", "欧洲", "亚太", "世界"]

-- | 查地名库（卫星影像与地图的地名要查得到）：查不到时列出相近的地名。
locateTool :: Studio -> LT.SomeTool
locateTool studio =
  compiled $
    L.agentTool "locate" description (L.jsonParams parameters) \_ (params :: Value) _ _ -> do
      reply <- Zz.call studio.zz "locate" params
      pure case reply of
        Left why -> LT.errorToolResult ("没有查成：" <> why)
        Right v
          | Zz.isOk v -> textResult ("查得到：" <> fromMaybe "" (Zz.textField "name" v) <> "（" <> fromMaybe "" (Zz.textField "country" v) <> "）")
          | otherwise -> textResult ("查不到。" <> case listOf "suggestions" v of
              [] -> "换用附近的城市、省会或首都。"
              xs -> "相近的有：" <> T.intercalate "、" xs <> "。")
 where
  (description, parameters) = zzTool studio "locate"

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
              -- 关系图不写步数时，真真按模板的上限（10 步）预览，节点少就报错：按节点数补上。
              withSteps o
                | Zz.textField "template" params == Just "diagram", not (KeyMap.member "steps" o) = KeyMap.insert "steps" (toJSON (diagramSteps payload)) o
                | otherwise = o
              request = case params of
                Object o -> Object (KeyMap.insert "assets" (toJSON (Map.restrictKeys known (referencedAssets known [probe]))) (withSteps (KeyMap.delete "assets" o)))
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
  diagramSteps payload = max 1 case listOf "focus" payload of
    [] -> length (objectsOf "nodes" payload)
    focus -> length focus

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

{- | 整部分镜的画面节奏上限：再宽一些。交稿时已经按 'pacingLimit' 查过；拼成整部以后停顿随前后画面变化，
估计的秒数会差零点几秒，定稿时为这点差别删掉整个画面不值得。
-}
boardLimit :: Double -> Double
boardLimit configured = configured * 1.25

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

-- | 截到不超过 @n@ 个字（连同省略号），用于有字数上限的画面字段。
fitText :: Int -> Text -> Text
fitText n t = if T.length t > n then T.take (n - 1) t <> "…" else t

-- | 画面数据里的全部字符串（找用到的素材编号）。
payloadStrings :: Value -> [Text]
payloadStrings = \case
  String t -> [t]
  Array xs -> concatMap payloadStrings (toList xs)
  Object o -> concatMap payloadStrings (KeyMap.elems o)
  _ -> []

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

