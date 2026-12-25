{- | 播出前的看图校对：能看图的模型逐张看片中用到的照片。

撰稿选图时只看得到图的尺寸、署名与网页给的说明，看不到图里是什么：按“中国外交部记者会”检索维基共享
资源，拿回来的可能是台湾当局的记者会。所以出片前把片中每张照片，连同它出现的画面（屏幕标题、地点字幕、
那一步的配音），交给能看图的模型查两件事：

1. 是否符合中国大陆的出版规范：不出现把台湾当局当作国家的旗帜、徽章、机构名义与官方场面，不出现分裂
   国家的标语，不用地图，不用血腥画面，不用带别家台标、二维码的截图。不合规范的图全片去掉。
2. 图文是否相符：配音与字幕点名的人物、机构、地点、事件，图里是不是它。与某个画面不符的图只从那个画面
   去掉。

照片画面没有图了就改成文字卡（'dropImages'）。图从远程机器取回本机缩小后再看，缩略图留在
@<节目目录>/proof/@，结论写进 @proof.json@。

撰稿之前还有一道预审（'screenImages'）：程序先找好的候选配图逐张看一遍，只查出版规范，不能播的不交给
撰稿，能播的在图的说明后面写上图里是什么，撰稿据此挑图，少出图文不符，也不会到出片前才发现一批图不能用、
照片画面只好改成文字卡。
-}
module Aya.Video.Proof (
  proofImages,
  screenImages,
  vetClip,
  dropImages,
) where

import Aya.Json (writeJson)
import Aya.Log (Log, say, warn, within)
import Aya.Runtime
import Aya.Video.Shots
import Aya.Video.Zz (Zz)
import Aya.Video.Zz qualified as Zz
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.QSem
import Control.Exception (bracket_)
import Control.Monad (forM_, unless, when)
import Data.Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString qualified as BS
import Data.Foldable (toList)
import Data.IORef
import Data.List (mapAccumL, nub, partition)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Data.Word (Word8)
import Luwu qualified as L
import Luwu.Ai qualified as AI
import Luwu.Agent.Tool qualified as LT
import Luwu.Schema.Builders qualified as S
import System.Directory (createDirectoryIfMissing, doesFileExist, removeDirectoryRecursive, removePathForcibly)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

-- | 一张图在片中的一次出现：画面编号、模板、画面上的字（标题、地点等）、这一步的配音。
data Use = Use
  { sceneId :: Text
  , template :: Text
  , labels :: [Text]
  , spoken :: [Text]
  }

-- | 看图的结论。
data Verdict = Verdict
  { description :: Text
  , policyOk :: Bool
  , policyReason :: Text
  , misfits :: [(Text, Text)]
  -- ^ 图文不符的画面与理由。
  }

instance FromJSON Verdict where
  parseJSON = withObject "Verdict" \o -> do
    description <- o .:? "description" .!= ""
    policy <- o .: "policy"
    policyReason <- o .:? "policy_reason" .!= ""
    scenes <- o .:? "scenes" .!= []
    misfits <-
      fmap concat . mapM (withObject "scene" \s -> do
        sid <- s .: "scene"
        fits <- s .: "fits"
        reason <- s .:? "reason" .!= ""
        pure [(sid, reason) | not fits]) $ scenes
    pure Verdict{description, policyOk = policy /= ("reject" :: Text), policyReason, misfits}

-- | 能看图的模型：主模型与备用模型里写了 @images = true@ 的。
viewersOf :: Env -> [(Text, AI.Model)]
viewersOf env = [m | m <- env.primary : toList env.fallback, AI.Image `elem` (snd m).input]

{- | 撰稿之前的看图预审：@keys@ 是候选配图的素材编号，@assets@ 是素材登记，@dir@ 放缩略图（各次调用
各用一个目录）。只查出版规范。返回每张看成了的图的结论（能不能播、图里是什么）与记录；没有能看图的模型时
什么都不看。
-}
screenImages :: Env -> Log -> Zz -> FilePath -> FilePath -> Map.Map Text Value -> [Text] -> IO (Map.Map Text (Bool, Text), [StepReport])
screenImages env programLog zz directory dir assets keys = do
  let logger = within "看图预审" programLog
      files = Map.fromList [(k, f) | k <- nub keys, Just (Object o) <- [Map.lookup k assets], Just (String f) <- [KeyMap.lookup "file" o]]
      credit k = case Map.lookup k assets of
        Just (Object o) | Just (String c) <- KeyMap.lookup "credit" o -> c
        _ -> ""
  case viewersOf env of
    [] -> pure (Map.empty, [])
    _ | Map.null files -> pure (Map.empty, [])
    viewers -> do
      thumbs <- fetchPhotos zz directory dir photoSize (Map.toList files)
      gate <- newQSem 6
      results <- forConcurrently (Map.toList thumbs) \(key, path) -> bracket_ (waitQSem gate) (signalQSem gate) do
        bytes <- BS.readFile path
        (verdict, report) <- look env viewers "看图预审" key [] (credit key) (base64 bytes)
        pure (key, verdict, report)
      let verdicts = [(k, v) | (k, Just v, _) <- results]
          banned = [(k, v) | (k, v) <- verdicts, not v.policyOk]
      forM_ banned \(k, v) -> warn logger ("不交给撰稿：" <> k <> "（" <> v.policyReason <> "；图里是：" <> v.description <> "）")
      say logger ("看了 " <> tshow (length verdicts) <> " 张候选配图，不能播的 " <> tshow (length banned) <> " 张")
      pure (Map.fromList [(k, (v.policyOk, v.description)) | (k, v) <- verdicts], [r | (_, _, r) <- results])

{- | 看图校对。@directory@ 是出版目录（本机的素材相对于它），@folder@ 是这个节目的目录。返回改过的分镜、
记录与写进 @proof.json@ 的结论。没有能看图的模型时不校对，只写一条警告。
-}
proofImages :: Env -> Log -> Zz -> FilePath -> FilePath -> Set.Set Text -> Storyboard -> IO (Storyboard, [StepReport])
proofImages env programLog zz directory folder prebanned sb = do
  let logger = within "看图校对" programLog
      uses = usesOf sb
      -- 预审已经判为不能播的不再看（同一张图两次看的结论可能不一样，以不能播为准）。
      files = Map.fromList [(k, f) | k <- Map.keys uses, Set.notMember k prebanned, Just f <- [fileOf k]]
      preVerdicts = [(k, Verdict{description = "见看图预审", policyOk = False, policyReason = "撰稿前的看图预审判为不能播", misfits = []}) | k <- Map.keys uses, Set.member k prebanned]
  case viewersOf env of
    [] -> do
      warn logger "主模型与备用模型都不能看图，这次不做看图校对（在 aya.toml 的反代模型上写 images = true）"
      pure (sb, [])
    _ | Map.null files && null preVerdicts -> do
      say logger "片中没有照片，不用校对"
      pure (sb, [])
    viewers -> do
      let proofDir = folder </> "proof"
      thumbs <- fetchPhotos zz directory proofDir photoSize (Map.toList files)
      let missing = [k | k <- Map.keys files, Map.notMember k thumbs]
      unless (null missing) (warn logger ("取不回或缩不小的图（不校对，原样留着）：" <> T.intercalate "、" missing))
      gate <- newQSem 6
      results <- forConcurrently (Map.toList thumbs) \(key, path) -> bracket_ (waitQSem gate) (signalQSem gate) do
        bytes <- BS.readFile path
        (verdict, report) <- look env viewers "看图校对" key (Map.findWithDefault [] key uses) (credit key) (base64 bytes)
        pure (key, verdict, report)
      let verdicts = preVerdicts <> [(k, v) | (k, Just v, _) <- results]
          banned = Set.fromList [k | (k, v) <- verdicts, not v.policyOk]
          removals =
            Map.fromListWith Set.union $
              [(u.sceneId, Set.singleton k) | (k, v) <- verdicts, not v.policyOk, u <- Map.findWithDefault [] k uses]
                <> [(sid, Set.singleton k) | (k, v) <- verdicts, v.policyOk, (sid, _) <- v.misfits]
          unchecked = [k | (k, Nothing, _) <- results]
      forM_ verdicts \(k, v) -> do
        unless v.policyOk (warn logger ("去掉 " <> k <> "（不合出版规范：" <> v.policyReason <> "；图里是：" <> v.description <> "）"))
        forM_ v.misfits \(sid, why) -> when v.policyOk (warn logger ("画面 " <> sid <> " 不用 " <> k <> "（图文不符：" <> why <> "；图里是：" <> v.description <> "）"))
      unless (null unchecked) (warn logger ("没有看成的图（原样留着）：" <> T.intercalate "、" unchecked))
      say logger ("看了 " <> tshow (length verdicts) <> " 张图：不合规范 " <> tshow (Set.size banned) <> " 张，图文不符 " <> tshow (sum [length v.misfits | (_, v) <- verdicts, v.policyOk]) <> " 处")
      writeJson
        (folder </> "proof.json")
        ( object
            [ "images"
                .= [ object
                       [ "key" .= k
                       , "credit" .= credit k
                       , "description" .= v.description
                       , "policy" .= (if v.policyOk then "ok" else "reject" :: Text)
                       , "policy_reason" .= v.policyReason
                       , "misfits" .= [object ["scene" .= sid, "reason" .= why] | (sid, why) <- v.misfits]
                       ]
                   | (k, v) <- verdicts
                   ]
            , "unchecked" .= (unchecked <> missing)
            ]
        )
      pure (dropImages removals sb, [r | (_, _, r) <- results])
 where
  fileOf k = case Map.lookup k sb.assets of
    Just (Object o) | Just (String f) <- KeyMap.lookup "file" o -> Just f
    _ -> Nothing
  credit k = case Map.lookup k sb.assets of
    Just (Object o) | Just (String c) <- KeyMap.lookup "credit" o -> c
    _ -> ""

-- | 片中每张照片出现在哪些画面。
usesOf :: Storyboard -> Map.Map Text [Use]
usesOf sb = Map.fromListWith (flip (<>)) [(k, [use s k]) | s <- sb.scenes, k <- nub (payloadStrings s.payload), isPhoto k]
 where
  isPhoto k = ("img-" `T.isPrefixOf` k || "web-" `T.isPrefixOf` k) && Map.member k sb.assets
  use s k =
    Use
      { sceneId = s.sceneId
      , template = s.template
      , labels = labelsOf s.payload
      , spoken = case [l.text | l <- s.sentences, l.step == stepOf s k] of
          [] -> [l.text | l <- s.sentences]
          xs -> xs
      }
  -- 照片画面每步换一张图：主图在第 1 步，images 里的依次在后面几步。
  stepOf s k = case s.payload of
    Object o | s.template == "story" ->
      let order = [t | Just (String t) <- [KeyMap.lookup "image" o]] <> [t | Just (Array xs) <- [KeyMap.lookup "images" o], Object x <- toList xs, Just (String t) <- [KeyMap.lookup "image" x]]
       in maybe 1 (+ 1) (lookup k (zip order [0 ..]))
    _ -> 0
  labelsOf = \case
    Object o -> [t | key <- ["title", "place", "label", "caption", "section", "text"], Just (String t) <- [KeyMap.lookup key o], not (T.null t)] <> concat [labelsOf x | Just (Array xs) <- [KeyMap.lookup "items" o], x <- toList xs]
    _ -> []

-- | 照片缩成长边 1024 像素；镜头联络表是竖长的一页八个镜头，宽 1200 像素才看得清。
photoSize, sheetSize :: String
photoSize = "1024x1024>"
sheetSize = "1200x2400>"

{- | 把图取回本机、按 @geometry@ 缩小成 JPEG：远程的图一次打包取回，本机的图（出版目录下的）直接缩。
返回素材编号到缩略图的路径；取不回、缩不了的不在里面。
-}
fetchPhotos :: Zz -> FilePath -> FilePath -> String -> [(Text, Text)] -> IO (Map.Map Text FilePath)
fetchPhotos zz directory proofDir geometry keyed = do
  createDirectoryIfMissing True proofDir
  let (remoteOnes, localOnes) = partition (("/" `T.isPrefixOf`) . snd) keyed
      raw = proofDir </> "raw"
  removePathForcibly raw
  createDirectoryIfMissing True raw
  fetched <-
    if null remoteOnes
      then pure False
      else do
        (code, bytes, _) <- Zz.remote zz ("tar -cf - -C / " <> T.unwords [Zz.quoted (T.drop 1 f) | (_, f) <- remoteOnes] <> " 2>/dev/null; true") "" Nothing
        if code /= ExitSuccess || BS.null bytes
          then pure False
          else do
            BS.writeFile (raw </> "photos.tar") bytes
            (untar, _, _) <- readProcessWithExitCode "tar" ["-xf", raw </> "photos.tar", "-C", raw] ""
            pure (untar == ExitSuccess)
  let sources = [(k, raw </> T.unpack (T.drop 1 f)) | fetched, (k, f) <- remoteOnes] <> [(k, directory </> T.unpack f) | (k, f) <- localOnes]
  made <- fmap concat . mapM (\(k, src) -> shrink k src) $ sources
  removeDirectoryRecursive raw
  pure (Map.fromList made)
 where
  shrink k src = do
    exists <- doesFileExist src
    if not exists
      then pure []
      else do
        let dst = proofDir </> T.unpack k <> ".jpg"
        (code, _, _) <- readProcessWithExitCode "magick" [src <> "[0]", "-auto-orient", "-resize", geometry, "-strip", "-quality", "80", dst] ""
        pure [(k, dst) | code == ExitSuccess]

-- | 让能看图的模型看一张图。返回结论（没有看成时为空）与记录。
look :: Env -> [(Text, AI.Model)] -> Text -> Text -> [Use] -> Text -> Text -> IO (Maybe Verdict, StepReport)
look env viewers stage key uses credit encoded = do
  let label = stage <> "·" <> key
      viewerEnv = case viewers of
        first : rest -> env{primary = first, fallback = case rest of
          second : _ -> Just second
          [] -> Nothing}
        [] -> env
      attempt model = do
        slot <- newIORef Nothing
        runAgentWith viewerEnv Limits{turns = 3, minutes = 6} label model proofSystem' [compiled (verdictTool (map (.sceneId) uses) slot)] (proofPrompt key uses credit) [AI.ImageContent{imageData = encoded, mimeType = "image/jpeg"}] "你还没有调用 submit_proof。请现在调用 submit_proof 交出结论。" slot
  (run, problems) <- withFallback viewerEnv label attempt (const [])
  let summary = case run.value of
        Just v -> label <> "：" <> (if v.policyOk then (if null v.misfits then "可用" else "有 " <> tshow (length v.misfits) <> " 处图文不符") else "不合规范") <> "，" <> run.modelName <> "。"
        Nothing -> label <> "：没有看成。"
  pure (run.value, stepReport ("video.proof." <> key) summary run problems Null)
 where
  proofSystem' = T.unlines (proofSystem <> policyLines env.config)

proofSystem :: [Text]
proofSystem =
  [ "你是幻想乡新闻社《東亞視界》视频部的图片编辑，负责播出前的看图校对。节目面向中国大陆的观众，按中国大陆的出版与播出规范把关。"
  , "你会看到一张将在节目里播出的照片，以及它出现的画面：屏幕上的字（标题、地点字幕等）与配音。逐项检查："
  , ""
  , "一、出版规范（policy）。有下列任何一种，policy 写 reject，policy_reason 写明看到了什么："
  , "1. 把台湾当局当作国家的标志：“中华民国”旗帜（青天白日满地红旗）、“国徽”、写着“中华民国”“總統府”等的官方标牌与背景板；台湾当局机构以国家名义出现的记者会、仪式、阅兵等官方场面。只拍到台湾的街景、民众、自然风光的照片不算。"
  , "2. “台独”“港独”“藏独”“疆独”等分裂国家的标语、旗帜，或把台湾、香港、澳门与国家并列的说法。"
  , "3. 地图、地形图、示意边界的图（地图要按规定审过才能用，照片里不能有）。艺术品、纪念碑上与中国无关的国家轮廓不算地图。"
  , "4. 血腥、尸体、重伤等不宜播出的画面。"
  , "5. 别家电视台的台标、角标、二维码，或整张是别家网页、节目的截图。"
  , "6. 其他明显违反中国大陆出版规范或本报内容禁区的内容。"
  , "旗帜、标牌看不清的不要猜：看得出是什么再下结论。"
  , ""
  , "二、图文相符（scenes，每个画面一条）。配音或字幕点名的人物、机构、地点、事件，图里应当就是它，或者是不会让观众误会的相关画面（例如讲一项政策时配政府大楼或相关设施）。下面这些算不符（fits 写 false，reason 写明）："
  , "· 配音说的是甲方（例如“中国外交部发言人”），图里却明显是乙方（别的国家或地区的机构、记者会、人物）；"
  , "· 字幕的地点与图里明显不是一个地方（例如字幕写“北京”，图里是别的城市的标志性建筑、别的国家或地区的旗帜）；"
  , "· 配音讲的事件与图里的场面明显对不上，会让观众以为图里就是那件事；"
  , "· 认不出图里是谁时，不要猜人名；只要图里没有与配音矛盾的东西（旗帜、标牌文字、地标），就算相符。"
  , "只是不够贴切的资料图不算不符：例如讲一国政府的决定时配该国领导人的标准像或政府大楼，讲一个议题时配与它相关的设施、装备、地点。照片画面比文字卡好看，拿不准时判相符；只有图会让观众把图里的人、地方、事件误当成配音说的那一个时才判不符。"
  , ""
  , "description 用一句话写图里实际是什么（场合、人物特征、旗帜与标牌上的字、地点线索，不超过 60 字）。最后调用一次 submit_proof 交出结论。"
  ]

proofPrompt :: Text -> [Use] -> Text -> Text
proofPrompt key [] credit =
  T.unlines
    [ "图片 " <> key <> "，署名：" <> (if T.null credit then "（无）" else credit) <> "。"
    , "这是一张候选配图，撰稿还没有用它：只查出版规范（policy），scenes 写空数组；description 写清图里是什么，撰稿靠它挑图。"
    ]
proofPrompt key uses credit =
  T.unlines $
    ["图片 " <> key <> "，署名：" <> (if T.null credit then "（无）" else credit) <> "。它在节目里出现在这些画面：", ""]
      <> concat
        [ ["画面 " <> u.sceneId <> "（" <> u.template <> "）"]
            <> ["  画面上的字：" <> T.intercalate "｜" (map (clip 60) u.labels) | not (null u.labels)]
            <> ["  配音：" <> clip 300 (T.concat u.spoken) | not (null u.spoken)]
        | u <- uses
        ]

verdictTool :: [Text] -> IORef (Maybe Verdict) -> LT.AgentTool Verdict
verdictTool sceneIds slot =
  L.agentTool
    "submit_proof"
    "交出这张图的校对结论。"
    (L.jsonParams schema)
    \_ verdict _ _ -> do
      let problems =
            ["没有这个画面：" <> sid | (sid, _) <- verdict.misfits, sid `notElem` sceneIds]
              <> ["policy 写 reject 时要写 policy_reason" | not verdict.policyOk, T.null (T.strip verdict.policyReason)]
      case problems of
        [] -> do
          writeIORef slot (Just verdict)
          pure (stopResult "已收到。")
        _ -> pure (problemsResult problems)
 where
  schema =
    objectOf
      [ ("description", S.Required (stringField "图里实际是什么，一句话，不超过 60 字"))
      , ("policy", S.Required (choice ["ok", "reject"] "是否符合出版规范：ok 可以播，reject 不能播"))
      , ("policy_reason", S.Optional (stringField "reject 时写明看到了什么"))
      , ( "scenes"
        , S.Required
            ( arrayOf
                (objectOf [("scene", S.Required (stringField "画面编号")), ("fits", S.Required (S.bool S.defaultAnnotations)), ("reason", S.Optional (stringField "不符时写明哪里对不上"))])
                0
                "每个画面一条：图与这个画面的配音、字幕是否相符"
            )
        )
      ]

{- | 看一段实拍的镜头联络表（一页八个镜头，每个镜头首、中、尾三帧）：逐个镜头判断类型、画面里是什么、
与稿件是否相关、是否合出版规范。@context@ 是稿件（或深度报告的这一部分）的说明，@dir@ 放缩小的联络表。
没有能看图的模型或没有看成时返回空（片段不交给撰稿）。
-}
vetClip :: Env -> Log -> Zz -> FilePath -> FilePath -> Text -> Clip -> IO (Maybe (Map.Map Int ShotView), [StepReport])
vetClip env programLog zz directory dir context c = case viewersOf env of
  [] -> pure (Nothing, [])
  viewers -> do
    let logger = within "看实拍" programLog
        pages = take 4 c.sheets
    thumbs <- fetchPhotos zz directory dir sheetSize [(c.key <> "-" <> tshow k, f) | (k, f) <- zip [1 :: Int ..] pages]
    images <- mapM (fmap base64 . BS.readFile) (Map.elems thumbs)
    if null images
      then warn logger ("取不回 " <> c.key <> " 的镜头联络表，不用这段实拍") >> pure (Nothing, [])
      else do
        let shown = [s.n | s <- c.shots, s.n <= 8 * length images]
            label = "看实拍·" <> c.key
            viewerEnv = case viewers of
              first : rest -> env{primary = first, fallback = case rest of
                second : _ -> Just second
                [] -> Nothing}
            attempt model = do
              slot <- newIORef Nothing
              runAgentWith viewerEnv Limits{turns = 3, minutes = 8} label model (T.unlines (clipSystem <> policyLines env.config)) [compiled (shotsTool shown slot)] (clipPrompt context c (length images)) [AI.ImageContent{imageData = i, mimeType = "image/jpeg"} | i <- images] "你还没有调用 submit_shots。请现在调用 submit_shots 交出每个镜头的判断。" slot
        (run, problems) <- withFallback viewerEnv label attempt (const [])
        let usable = maybe 0 (Map.size . Map.filter ((`elem` ["scene", "interview"]) . (.kind))) run.value
            summary = case run.value of
              Just _ -> label <> "：" <> tshow (length shown) <> " 个镜头，能用 " <> tshow usable <> " 个，" <> run.modelName <> "。"
              Nothing -> label <> "：没有看成。"
            details = object ["clip" .= c.key, "title" .= c.title, "credit" .= c.credit, "shots" .= [object ["n" .= n, "kind" .= v.kind, "description" .= v.description] | (n, v) <- maybe [] Map.toList run.value]]
        say logger summary
        pure (run.value, [stepReport ("video.clip." <> c.key) summary run problems details])

clipSystem :: [Text]
clipSystem =
  [ "你是幻想乡新闻社《東亞視界》视频部的图片编辑，负责挑选新闻节目里用的实拍镜头。节目面向中国大陆的观众，按中国大陆的出版与播出规范把关。"
  , "你会看到一段新闻视频的镜头联络表：每行一个镜头，左上角写着镜头编号与起止时间，三张图是这个镜头的首、中、尾三帧。红框是程序识别出的字幕、标题条，蓝框是台标（字幕与台标由程序遮挡或保留，不影响判断）。"
  , "逐个镜头判断 kind："
  , "· scene：事件现场或与稿件相关的实景（街道、人群、会场、设施、灾区、车辆装备等）；"
  , "· interview：人物对着镜头讲话的采访或现场讲话（官员发言、当事人、专家）；"
  , "· studio：演播室、主持人、播报台；reporter：记者出镜、连线；graphics：图表、动画、字幕板、片头片尾、台标画面、别家的分屏；"
  , "· unrelated：与这条稿件说的事情无关（别的事件、别的地方），会让观众误会；"
  , "· reject：不合出版规范：把台湾当局当作国家的旗帜、徽章、官方场面；分裂国家的标语；地图；血腥、尸体、重伤；可辨认的未成年受害者特写；其他违反本报内容禁区的内容。"
  , "拿不准是不是这件事的，只要画面里没有与稿件矛盾的东西（旗帜、标牌、地标），按 scene 算；但别的国家、别的事件的画面一定是 unrelated。"
  , "description 用一句话写这个镜头里是什么（景别、场所、人物、动作、可见的文字，不超过 30 字），撰稿靠它挑镜头。"
  , "每个镜头写一条，最后调用一次 submit_shots。"
  ]

clipPrompt :: Text -> Clip -> Int -> Text
clipPrompt context c pages =
  T.unlines
    [ "稿件：" <> context
    , "视频：" <> c.credit <> (if T.null c.date then "" else "，" <> c.date) <> (if T.null c.title then "" else "，标题“" <> c.title <> "”") <> "，" <> tshow c.width <> "×" <> tshow c.height <> "，共 " <> tshow (length c.shots) <> " 个镜头。"
    , "附上的是联络表的前 " <> tshow pages <> " 页（每页 8 个镜头）。"
    ]

shotsTool :: [Int] -> IORef (Maybe (Map.Map Int ShotView)) -> LT.AgentTool Value
shotsTool shown slot =
  L.agentTool
    "submit_shots"
    "交出每个镜头的判断。"
    (L.jsonParams schema)
    \_ (v :: Value) _ _ -> do
      let parsed =
            [ (n, ShotView{kind, description})
            | Object o <- case v of
                Object top | Just (Array xs) <- KeyMap.lookup "shots" top -> toList xs
                _ -> []
            , Just (Number x) <- [KeyMap.lookup "n" o]
            , let n = round x :: Int
            , Just (String kind) <- [KeyMap.lookup "kind" o]
            , let description = case KeyMap.lookup "description" o of
                    Just (String d) -> d
                    _ -> ""
            ]
          missing = [n | n <- shown, n `notElem` map fst parsed]
      if length missing > length shown `div` 3
        then pure (problemsResult ["这些镜头没有写：" <> T.intercalate "、" (map tshow missing) <> "。每个镜头写一条"])
        else do
          writeIORef slot (Just (Map.fromList parsed))
          pure (stopResult "已收到。")
 where
  schema =
    objectOf
      [ ( "shots"
        , S.Required
            ( arrayOf
                ( objectOf
                    [ ("n", S.Required (intField "镜头编号" 1 999))
                    , ("kind", S.Required (choice ["scene", "interview", "studio", "reporter", "graphics", "unrelated", "reject"] "镜头类型"))
                    , ("description", S.Required (stringField "这个镜头里是什么，一句话，不超过 30 字"))
                    ]
                )
                1
                "每个镜头一条"
            )
        )
      ]

{- | 从画面里去掉图：@removals@ 是画面编号到要去掉的图。照片画面去掉主图时由下一张接替；一张不剩的
改成文字卡（section 取前面最近的段名、部分标题或文字卡的 section，text 取屏幕标题），各句并到一步。
提要（teasers）等别的画面只去掉缩略图。
-}
dropImages :: Map.Map Text (Set.Set Text) -> Storyboard -> Storyboard
dropImages removals sb
  | Map.null removals = sb
  | otherwise = withScenes (concat (snd (mapAccumL fix "要点" sb.scenes))) sb
 where
  -- 拆出来的主持卡要用分镜里没有的编号（冷开场本来就有 cold、cold-2 这样的编号）。
  taken = Set.fromList (map (.sceneId) sb.scenes)
  freshId base n = case [c | c <- [base <> "-v" <> tshow (n :: Int) <> suffix | suffix <- "" : map tshow [2 :: Int ..]], Set.notMember c taken] of
    c : _ -> c
    [] -> base
  fix section s =
    let section' = fromMaybe section (sectionOf s)
        gone = Map.findWithDefault Set.empty s.sceneId removals
     in (section', if Set.null gone then [s] else strip section' gone s)
  sectionOf s = case s.payload of
    Object o
      | s.template == "segment", Just (String n) <- KeyMap.lookup "name" o -> Just n
      | s.template == "chapter", Just (String n) <- KeyMap.lookup "title" o -> Just n
      | s.template == "anchor", Just (String n) <- KeyMap.lookup "section" o, not (T.null n) -> Just n
    _ -> Nothing
  strip section gone s = case s.payload of
    Object o
      | s.template == "story" ->
          let extraObjects = [x | Just (Array xs) <- [KeyMap.lookup "images" o], x <- toList xs]
              imageOf = \case
                Object x | Just (String t) <- KeyMap.lookup "image" x -> Just t
                _ -> Nothing
              mainImage = [t | Just (String t) <- [KeyMap.lookup "image" o]]
              kept = filter (`Set.notMember` gone) (mainImage <> mapMaybe imageOf extraObjects)
           in case kept of
                first : rest ->
                  let extras = [x | x <- extraObjects, Just t <- [imageOf x], t `elem` rest]
                      o' = KeyMap.insert "image" (String first) (if null extras then KeyMap.delete "images" o else KeyMap.insert "images" (Array (V.fromList extras)) o)
                   in [s{payload = Object o'}]
                [] ->
                  -- 主持卡只能有一步：照片画面的每一步拆成一张，第一张写标题，后面的写这一步的第一句。
                  let title = case KeyMap.lookup "title" o of
                        Just (String t) | not (T.null t) -> t
                        _ -> section
                      stepsOf = [(k, ls) | k <- nub (map (.step) s.sentences), let ls = [l | l <- s.sentences, l.step == k]]
                      card (n, (_, ls)) =
                        let lines' = [Line{voice = l.voice, text = l.text, step = 1, refs = l.refs, pause = l.pause} | l <- ls]
                            text = case ls of
                              l : _ | n /= (1 :: Int) -> l.text
                              _ -> title
                         in Scene
                              { sceneId = if n == 1 then s.sceneId else freshId s.sceneId n
                              , template = "anchor"
                              , payload = object ["section" .= fitText 14 section, "text" .= fitText 60 text]
                              , steps = 1
                              , sentences = lines'
                              , motion = Nothing
                              , minSeconds = if n == 1 then s.minSeconds else Nothing
                              , priority = s.priority
                              , item = s.item
                              , reserve = s.reserve
                              }
                   in map card (zip [1 ..] stepsOf)
      | s.template `elem` ["montage", "collage"] -> [s{payload = Object (KeyMap.map (dropEntries gone) o)}]
      | otherwise -> [s{payload = Object (KeyMap.map (removeFrom gone) o)}]
    _ -> [s]
  -- 照片连切与剪报拼贴：整条去掉（剩下的张数不够时由校验去掉整个画面）。
  dropEntries gone = \case
    Array xs -> Array (V.filter (\case
      Object x | Just (String t) <- KeyMap.lookup "image" x -> Set.notMember t gone
      _ -> True) xs)
    v -> v
  -- 别的画面：列表里写着这张图的条目去掉图字段。
  removeFrom gone = \case
    Array xs -> Array (V.map (\case
      Object x | Just (String t) <- KeyMap.lookup "image" x, Set.member t gone -> Object (KeyMap.delete "image" x)
      v -> v) xs)
    v -> v

-- | base64 编码（RFC 4648，带补位）。
base64 :: BS.ByteString -> Text
base64 bytes = TE.decodeLatin1 (BS.pack (go (BS.unpack bytes)))
 where
  table = BS.pack (map (fromIntegral . fromEnum) (['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> "+/"))
  at :: Int -> Word8
  at = BS.index table
  pad = fromIntegral (fromEnum '=') :: Word8
  go :: [Word8] -> [Word8]
  go (a : b : c : rest) =
    let n = (fromIntegral a `shiftL` 16) .|. (fromIntegral b `shiftL` 8) .|. fromIntegral c :: Int
     in at (n `shiftR` 18) : at ((n `shiftR` 12) .&. 63) : at ((n `shiftR` 6) .&. 63) : at (n .&. 63) : go rest
  go [a, b] =
    let n = (fromIntegral a `shiftL` 16) .|. (fromIntegral b `shiftL` 8) :: Int
     in [at (n `shiftR` 18), at ((n `shiftR` 12) .&. 63), at ((n `shiftR` 6) .&. 63), pad]
  go [a] =
    let n = fromIntegral a `shiftL` 16 :: Int
     in [at (n `shiftR` 18), at ((n `shiftR` 12) .&. 63), pad, pad]
  go [] = []
