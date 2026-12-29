{- | 视频（@aya video@）：出完报纸以后，用一期的产物做新闻简报与深度报告（需求文档《视频需求》）。

1. 读出版目录里的 @edition.json@；头版输出成 PNG；配图与头版传到远程工作目录。
2. 两个节目并行，各自一个工作台（素材、原文互不相干）：简报见 "Aya.Video.Briefing"，
   深度报告见 "Aya.Video.Deep"。分镜与中间结果写进 @video/<节目>/@。
3. 出片一次一个（远程机器的处理器与配音进程是共用的）：先整体校验，有问题的画面去掉再校验一次；
   出片后取回成片、字幕、封面与章节到出版目录（@briefing.mp4@、@deep.mp4@ 等），
   成片检查、时间线与出片记录放进 @video/<节目>/@。
4. 记录写进 @step.video.json@。任何一个节目没有出片时返回假（命令以非零状态退出）。
-}
module Aya.Video (
  VideoOptions (..),
  runVideo,
  speechHealth,
) where

import Aya.Config (BriefingConfig (..), Config (..), DeepConfig (..), VideoConfig (..))
import Aya.Edition
import Aya.Json (writeJson)
import Aya.Log (Log, alert, say, warn, within)
import Aya.Runtime
import Aya.Steps.Common (articleIndex, articleText, stepEnv)
import Aya.Typst (frontPageImage)
import Aya.Video.Briefing (makeBriefing)
import Aya.Video.Deep (makeDeep)
import Aya.Video.Proof (proofImages, screenImages, vetClip)
import Aya.Video.Shots
import Aya.Video.Zz (Zz)
import Aya.Video.Zz qualified as Zz
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.MVar
import Control.Exception (SomeException, displayException, try)
import Control.Monad (forM, forM_, unless, when)
import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foldable (toList)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removeDirectoryRecursive, removePathForcibly)
import System.FilePath (takeFileName, (</>))

data VideoOptions = VideoOptions
  { only :: [Text]
  -- ^ 只做这些节目；空时按配置。
  , draft :: Bool
  -- ^ 草稿：不真的配音（静音或 espeak），只看画面与时长。
  , keepRemote :: Bool
  -- ^ 出完片不清远程工作目录。
  , noRender :: Bool
  -- ^ 只写分镜，不出片。
  , reuseStoryboard :: Bool
  -- ^ 不调用模型：用 @video/<节目>/storyboard.json@ 重新出片。
  , script :: Maybe FilePath
  -- ^ 不调用模型：按这份分镜出片（节目由分镜的 @id@ 决定）。
  , proof :: Bool
  -- ^ 用现成的分镜重新出片时（@reuseStoryboard@、@script@）也先看图校对（要调用能看图的模型）。
  }

-- | 一个节目的结果。
data Outcome = Outcome
  { program :: Text
  , rendered :: Bool
  , summary :: Object
  , reports :: [StepReport]
  }

{- | 做视频。远程目录写不进去就不开工；全部出片后清掉远程目录（草稿、只写分镜与 @--keep@ 的不清，后面还要用）。
有节目没出成时留着素材，好用 @--rerender@ 补做，下一期开工时再清。
-}
runVideo :: Env -> FilePath -> VideoOptions -> IO Bool
runVideo env directory options = do
  let logger = within "视频" env.logger
  scripted <- forM options.script \path -> do
    board <- either (\why -> fail ("读不了分镜 " <> path <> "：" <> why)) pure =<< eitherDecodeFileStrict path
    case board of
      Object o | Just (String program) <- KeyMap.lookup "id" o, program `elem` ["briefing", "deep"] -> pure (program, board)
      _ -> fail ("分镜 " <> path <> " 的 id 应当是 briefing 或 deep")
  let programs = case scripted of
        Just (program, _) -> [program]
        Nothing -> if null options.only then cfg.programs else [p | p <- options.only, p `elem` ["briefing", "deep"]]
  edition :: Edition <- either fail pure =<< eitherDecodeFileStrict (directory </> "edition.json")
  let key = T.pack (show edition.day)
  zz <- Zz.newZz env.logger cfg.zhenzhen cfg.remoteEnv cfg.remoteDir cfg.remoteConcurrency key
  say logger ("远程工作目录：$ZZ_HOME/" <> cfg.remoteDir <> "/" <> key <> "；节目：" <> T.intercalate "、" programs)
  Zz.checkIn zz >>= \case
    Left why -> do
      alert logger ("远程工作目录写不进去，不做视频（多半是共享盘满了）：" <> why)
      pure False
    Right () -> do
      ok <- produce zz logger scripted programs edition
      when (ok && not (options.draft || options.noRender || options.keepRemote)) do
        Zz.cleanUp zz >>= \case
          Left why -> warn logger ("远程工作目录没有清掉：" <> why)
          Right True -> say logger "远程工作目录已清掉"
          Right False -> pure ()
      pure ok
 where
  cfg = env.config.video
  produce zz logger scripted programs edition = do
    -- 素材：配图与头版。
    frontPage <- prepareAssets env zz directory
    catalog <- Zz.call zz "catalog" (object ["format" .= ("markdown" :: Text)])
    schema <- Zz.call zz "schema" (object [])
    guide <- readGuide env
    case (catalog, schema) of
      (Right c, Right s) | Just markdown <- Zz.textField "markdown" c -> do
        let tools = toolTable s
        renderLock <- newMVar ()
        outcomes <- forConcurrently programs \program -> do
          result <- try (runProgram env zz directory options (snd <$> scripted) edition markdown tools guide frontPage renderLock program)
          case result of
            Right outcome -> pure outcome
            Left (problem :: SomeException) -> do
              alert logger (program <> " 没有做成：" <> T.pack (displayException problem))
              pure Outcome{program, rendered = False, summary = KeyMap.fromList ["error" .= T.pack (displayException problem)], reports = []}
        -- 只做了一部分节目时，保留记录里其他节目的部分。
        (keptPrograms, keptReports) <- previousRecord (directory </> "step.video.json") programs
        writeJson
          (directory </> "step.video.json")
          ( object
              [ "programs" .= (keptPrograms <> [Object (KeyMap.insert "program" (String o.program) o.summary) | o <- outcomes])
              , "reports" .= (keptReports <> map toJSON (concatMap (.reports) outcomes))
              ]
          )
        let failed = [o.program | o <- outcomes, not o.rendered, not options.noRender, not (skipped o)]
        unless (null failed) (alert logger ("没有出片的节目：" <> T.intercalate "、" failed))
        pure (null failed)
      _ -> do
        -- zz 答了 ok 为假（例如远程的 zz 与配置对不上）时，把它的问题写出来，不留空白的原因。
        let why = \case
              Left problem -> [problem]
              Right v
                | Zz.isOk v -> []
                | otherwise -> case Zz.problemsOf v of
                    [] -> ["zz 答了失败，没有说明"]
                    ps -> ps
            reasons = concatMap why [catalog, schema]
        alert logger ("取不到真真的模板目录或工具说明：" <> (if null reasons then "结果里没有模板目录" else T.intercalate "；" reasons))
        pure False
  skipped o = KeyMap.lookup "skipped" o.summary == Just (Bool True)

-- | 上一次的视频记录里，不属于这几个节目的部分。
previousRecord :: FilePath -> [Text] -> IO ([Value], [Value])
previousRecord path programs = do
  exists <- doesFileExist path
  decoded <- if exists then eitherDecodeFileStrict path else pure (Left "")
  pure case decoded of
    Right (Object o) ->
      ( [p | Just (Array ps) <- [KeyMap.lookup "programs" o], p@(Object po) <- toList ps, maybe True (`notElem` map String programs) (KeyMap.lookup "program" po)]
      , [r | Just (Array rs) <- [KeyMap.lookup "reports" o], r@(Object ro) <- toList rs, not (any (\p -> maybe False (isOf p) (KeyMap.lookup "step" ro)) programs)]
      )
    _ -> ([], [])
 where
  isOf p = \case
    String step -> ("video." <> p <> ".") `T.isPrefixOf` step || step == "video." <> p
    _ -> False

-- | 把配图（@images/@）与头版（@video/frontpage.png@）传到远程工作目录。返回头版是否就绪。
prepareAssets :: Env -> Zz -> FilePath -> IO Bool
prepareAssets env zz directory = do
  let logger = within "视频" env.logger
  hasImages <- doesDirectoryExist (directory </> "images")
  when hasImages do
    pushed <- Zz.push zz (directory </> "images/") "images/"
    either (\why -> warn logger ("配图没有传上去：" <> why)) (const (pure ())) pushed
  page <- frontPageImage env.config.templateFile directory ("video" </> "frontpage.png")
  case page of
    Left why -> do
      warn logger ("头版图片没有做成，简报不放头版：" <> why)
      pure False
    Right path -> do
      pushed <- Zz.push zz path "frontpage.png"
      case pushed of
        Left why -> warn logger ("头版图片没有传上去：" <> why) >> pure False
        Right () -> pure True

-- | 播音稿规范；没有时为空（只用写作规范）。
readGuide :: Env -> IO Text
readGuide env = do
  let path = env.config.video.styleFile
  exists <- doesFileExist path
  if exists then TIO.readFile path else pure ""

-- | 真真的工具说明：名称到（说明，参数模式）。
toolTable :: Value -> Map.Map Text (Text, Value)
toolTable = \case
  Object o | Just (Array tools) <- KeyMap.lookup "tools" o ->
    Map.fromList
      [ (name, (description, parameters))
      | Object t <- toList tools
      , Just (String name) <- [KeyMap.lookup "name" t]
      , let description = case KeyMap.lookup "description" t of
              Just (String d) -> d
              _ -> ""
            parameters = fromMaybe (object ["type" .= ("object" :: Text)]) (KeyMap.lookup "parameters" t)
      ]
  _ -> Map.empty

runProgram :: Env -> Zz -> FilePath -> VideoOptions -> Maybe Value -> Edition -> Text -> Map.Map Text (Text, Value) -> Text -> Bool -> MVar () -> Text -> IO Outcome
runProgram base zz directory options given edition catalog tools guide frontPage renderLock program = do
  let cfg = base.config.video
      logger = within (label program) base.logger
      folder = directory </> "video" </> T.unpack program
  createDirectoryIfMissing True folder
  removePathForcibly (folder </> "screen")
  removePathForcibly (folder </> "clips")
  screenReports <- newIORef []
  prebanned <- newIORef Set.empty
  made <-
    if isJust given
      then pure (Left (fromMaybe Null given))
      else if options.reuseStoryboard
      then do
        saved <- eitherDecodeFileStrict (folder </> "storyboard.json")
        case saved of
          Left why -> fail ("读不了 " <> folder </> "storyboard.json：" <> why)
          Right board -> pure (Left (board :: Value))
      else do
        env <- case program of
          "briefing" -> stepEnv base (orElse cfg.briefing.model cfg.model) (orElse cfg.briefing.thinkingLevel cfg.thinkingLevel)
          _ -> stepEnv base (orElse cfg.deep.model cfg.model) (orElse cfg.deep.thinkingLevel cfg.thinkingLevel)
        -- 看图预审：各次调用的缩略图放在各自的目录里（几批撰稿同时预审）。
        screenCount <- newIORef (0 :: Int)
        let screener assets keys = do
              n <- atomicModifyIORef' screenCount (\c -> (c + 1, c + 1))
              (verdicts, reports) <- screenImages base logger zz directory (folder </> "screen" </> show n) assets keys
              modifyIORef' screenReports (<> reports)
              modifyIORef' prebanned (Set.union (Map.keysSet (Map.filter (not . fst) verdicts)))
              pure verdicts
        -- 看实拍的镜头联络表：各段片子的缩图放在各自的目录里。
        let vetter context c = do
              (views, reports) <- vetClip base logger zz directory (folder </> "clips" </> T.unpack c.key) context c
              modifyIORef' screenReports (<> reports)
              pure views
        studio <- newStudio zz catalog tools edition.day guide logger screener vetter (initialAssets edition program frontPage) (initialSources edition program)
        m <- case program of
          "briefing" -> makeBriefing env studio edition (if frontPage then Just "frontpage" else Nothing)
          _ -> do
            reader <- stepReader env 12000
            trail <- featureTrail directory
            makeDeep env studio reader edition trail
        known <- readIORef studio.assets
        texts <- readIORef studio.sources
        screened' <- readIORef screenReports
        pure (Right (Made{board = withAssets known <$> m.board, reports = m.reports <> screened', notes = m.notes, extras = m.extras}, texts))
  case made of
    Right (m, _) | Nothing <- m.board -> do
      mapM_ (say logger) m.notes
      pure Outcome{program, rendered = False, summary = KeyMap.fromList ["skipped" .= True, "notes" .= m.notes], reports = m.reports}
    _ -> do
      (board0, notes, reports, estimated) <- case made of
        Left board
          | options.proof, Just sb0 <- storyboardFromJson board -> do
              -- 现成的分镜也可以补做看图校对：素材登记都在分镜里。
              (proofed, proofReports) <- proofImages base logger zz directory folder Set.empty sb0
              (sb, metrics) <- finalize zz logger proofed
              pure (sb, [], proofReports, metrics)
          | options.proof -> do
              warn logger "读不懂现成的分镜，没有做看图校对"
              pure (board, [], [], Nothing)
          | otherwise -> pure (board, [], [], Nothing)
        Right (m, texts) -> do
          forM_ m.extras \(name, value) -> writeJson (folder </> name) value
          made' <- maybe (fail "没有分镜") pure m.board
          -- 播出前看图：不合出版规范的图全片去掉，图文不符的从那个画面去掉。
          barred <- readIORef prebanned
          (proofed, proofReports) <- proofImages base logger zz directory folder barred made'
          (sb, metrics) <- finalize zz logger proofed
          recordEvidence zz logger folder sb texts
          pure (sb, m.notes, m.reports <> proofReports, metrics)
      -- 画面风格按配置写进分镜（分镜自己写了的不改），重新出片时也用配置里的风格：节目自己的优先。
      let programLook = case program of
            "briefing" -> cfg.briefing.look
            _ -> cfg.deep.look
          board = case (orElse programLook cfg.look, board0) of
            (Just l, Object o) | not (KeyMap.member "look" o) -> Object (KeyMap.insert "look" (String l) o)
            _ -> board0
      writeJson (folder </> "storyboard.json") board
      mapM_ (say logger) notes
      let planned = KeyMap.fromList (["notes" .= notes] <> ["estimated_metrics" .= v | Just v <- [estimated]])
      if options.noRender
        then pure Outcome{program, rendered = False, summary = KeyMap.insert "storyboard" (toJSON (folder </> "storyboard.json")) planned, reports}
        else do
          outcome <- withMVar renderLock \_ -> do
            first <- renderProgram base zz directory folder options logger program board
            -- 片尾说明放不下（真真另加的署名多了）：去掉本报写的几条说明再出一次，只重编片尾一段。
            case (first, outroNotes board) of
              ((False, record), ours@(_ : _)) | outroTruncated record -> do
                warn logger ("片尾说明放不下，去掉本报写的 " <> tshow (length ours) <> " 条再出片")
                let trimmed = withoutOutroNotes board
                writeJson (folder </> "storyboard.json") trimmed
                renderProgram base zz directory folder options logger program trimmed
              _ -> pure first
          pure Outcome{program, rendered = fst outcome, summary = snd outcome <> planned, reports}
 where
  label = \case
    "briefing" -> "简报"
    _ -> "深度报告"
  orElse a b = maybe b Just a

{- | 定稿后对整部分镜再做一次出处检查，结果写进 @evidence.json@，只作记录：
撰稿交稿时已经逐句查过，深度报告另有核查。
-}
recordEvidence :: Zz -> Log -> FilePath -> Value -> Map.Map Text Text -> IO ()
recordEvidence zz logger folder board texts = do
  let used = Set.fromList [r | Object o <- [board], Just (Array scenes) <- [KeyMap.lookup "scenes" o], Object s <- toList scenes, Just (Array ls) <- [KeyMap.lookup "lines" s], Object l <- toList ls, Just (Array rs) <- [KeyMap.lookup "refs" l], String r <- toList rs]
      wanted = Map.restrictKeys texts used
  unless (Map.null wanted) do
    reply <- Zz.call zz "evidence" (object ["storyboard" .= board, "sources" .= wanted])
    case reply of
      Left why -> warn logger ("全片的出处检查没有做成：" <> why)
      Right v -> do
        writeJson (folder </> "evidence.json") v
        let count k = maybe "?" (T.pack . show . (round :: Double -> Int)) (Zz.numberField k v)
        say logger ("全片的出处检查：不符 " <> count "mismatch" <> " 处，查不到 " <> count "unknown" <> " 处（只作记录，见 evidence.json）")

{- | 定稿：把工作台里登记的素材放进分镜，同一张图超过两次的先从照片画面里去掉（'limitImageUses'），
没叠在照片上的关键词卡改成主持卡（'rescueKeywords'），
整体校验；有问题的画面（片头、片尾除外）去掉再校验一次。
返回分镜与按估计时长算的节奏指标（R3）；没达到目标的指标与质量提示的条数写进日志。
-}
finalize :: Zz -> Log -> Storyboard -> IO (Value, Maybe Value)
finalize zz logger board = do
  let sb0 = plainNarration (rescueKeywords (limitImageUses board))
  (problems0, reply0) <- check sb0
  (sb, reply) <- case problems0 of
    [] -> pure (sb0, reply0)
    problems -> do
      let bad = nub [sid | p <- problems, sid <- scenesIn p, sid `notElem` ["opening", "outro"]]
          sb1 = withScenes [s | s <- sb0.scenes, s.sceneId `notElem` bad] sb0
      warn logger ("分镜没有通过校验，去掉画面 " <> T.intercalate "、" bad <> " 再试：" <> T.intercalate "；" (take 6 problems))
      (remaining, reply1) <- if null bad then pure (problems, reply0) else check sb1
      unless (null remaining) (alert logger ("分镜仍有问题，出片可能失败：" <> T.intercalate "；" (take 6 remaining)))
      pure (sb1, reply1)
  let metrics = reply >>= metricsOf
  forM_ reply (reportQuality logger "分镜（估计）")
  pure (storyboardJson sb, metrics)
 where
  check sb = do
    reply <- Zz.call zz "validate" (object ["storyboard" .= storyboardJson sb])
    pure case reply of
      Left why -> (["校验没有做成：" <> why], Nothing)
      Right v | Zz.isOk v -> ([], Just v)
      Right v -> (relocated sb (Zz.problemsOf v), Just v)
  relocated sb = map (relocate (map (.sceneId) sb.scenes))
  -- 问题里的“镜头“编号””。
  scenesIn p = case T.breakOn "镜头“" p of
    (_, rest) | not (T.null rest) -> let (sid, more) = T.breakOn "”" (T.drop 3 rest) in sid : scenesIn more
    _ -> []

metricsOf :: Value -> Maybe Value
metricsOf = \case
  Object o -> KeyMap.lookup "metrics" o
  _ -> Nothing

-- | 把质量提示（按代码计数）与没达到的节奏目标写进日志。
reportQuality :: Log -> Text -> Value -> IO ()
reportQuality logger label v = do
  let counts = Map.toList (Map.fromListWith (+) [(h.code, 1 :: Int) | h <- hintsOf v])
  unless (null counts) (say logger (label <> "的质量提示：" <> T.intercalate "，" [c <> " " <> tshow n | (c, n) <- counts]))
  forM_ (metricsOf v) \m -> case targetLines m of
    [] -> say logger (label <> "的节奏指标都达到了目标")
    failed -> warn logger (label <> "的节奏指标没达到：" <> T.intercalate "；" failed)

-- | 质量提示按代码计数。
hintCounts :: Value -> Value
hintCounts v = toJSON (Map.fromListWith (+) [(h.code, 1 :: Int) | h <- hintsOf v])

-- | 片尾画面里本报写的说明（@notes@）。
outroNotes :: Value -> [Value]
outroNotes = \case
  Object o | Just (Array scenes) <- KeyMap.lookup "scenes" o ->
    [n | Object sc <- toList scenes, KeyMap.lookup "template" sc == Just (String "outro"), Just (Object d) <- [KeyMap.lookup "data" sc], Just (Array ns) <- [KeyMap.lookup "notes" d], n <- toList ns]
  _ -> []

withoutOutroNotes :: Value -> Value
withoutOutroNotes = \case
  Object o | Just (Array scenes) <- KeyMap.lookup "scenes" o -> Object (KeyMap.insert "scenes" (Array (fmap strip scenes)) o)
  v -> v
 where
  strip = \case
    Object sc
      | KeyMap.lookup "template" sc == Just (String "outro")
      , Just (Object d) <- KeyMap.lookup "data" sc ->
          Object (KeyMap.insert "data" (Object (KeyMap.delete "notes" d)) sc)
    v -> v

-- | 出片失败只是因为片尾的文字放不下。
outroTruncated :: Object -> Bool
outroTruncated record = case [t | Just (Array ps) <- [KeyMap.lookup "problems" record], String t <- toList ps] of
  [] -> False
  ps -> all (\p -> "outro" `T.isInfixOf` p && "截断" `T.isInfixOf` p) ps

-- | 出片并取回。返回是否出片与记录。
renderProgram :: Env -> Zz -> FilePath -> FilePath -> VideoOptions -> Log -> Text -> Value -> IO (Bool, Object)
renderProgram env zz directory folder options logger program board = do
  let cfg = env.config.video
      out = "out/" <> program
      speech =
        if cfg.speechBackend == "command"
          then ["config" .= object ["speech" .= object ["backend" .= ("command" :: Text), "command" .= cfg.speechCommand]]]
          else []
      request = object (["storyboard" .= board, "out" .= out] <> ["draft" .= True | options.draft] <> (if options.draft then [] else speech))
  say logger ("开始出片" <> (if options.draft then "（草稿）" else "") <> "……")
  reply <- Zz.render zz (if program == "briefing" then "简报" else "深度报告") request
  case reply of
    Left why -> do
      alert logger ("出片失败：" <> why)
      pure (False, KeyMap.fromList ["error" .= why])
    Right result -> do
      writeJson (folder </> "render-result.json") result
      let fields = case result of
            Object o -> o
            _ -> KeyMap.empty
          ok = Zz.isOk result
      -- 没出成时远程目录里还是上一次的成片：不取回，免得把旧片当成这一次的放进出版目录。
      fetched <- forM (if ok then ["mp4", "srt", "jpg", "chapters.txt"] else []) \ext -> do
        let name = program <> "." <> ext
        got <- Zz.fetch zz (out <> "/" <> name) directory
        pure (either (Just . ((name <> "：") <>)) (const Nothing) got)
      records <- forM ["check.json", "render.json", "timeline.json"] \name -> do
        got <- Zz.fetch zz (out <> "/work/" <> name) folder
        pure (either (Just . ((name <> "：") <>)) (const Nothing) got)
      let missing = catMaybes (fetched <> records)
          video = directory </> T.unpack program <> ".mp4"
      hasVideo <- doesFileExist video
      unless (null missing) (warn logger ("有的文件没有取回：" <> T.intercalate "；" missing))
      if ok && hasVideo
        then say logger ("成片已写入 " <> T.pack video <> "，时长 " <> maybe "?" (T.pack . show . round1) (Zz.numberField "duration" result) <> " 秒")
        else alert logger ("出片没有完成（" <> fromMaybe "?" (Zz.textField "stage" result) <> "）：" <> T.intercalate "；" (take 6 (Zz.problemsOf result)))
      when ok (reportQuality logger "成片" result)
      -- 联络表（R4）：每个画面每一步一格，取回到 video/<节目>/sheet/，看片之前先过一遍。
      sheet <- if ok then contactSheet zz logger out folder else pure []
      pure
        ( ok && hasVideo
        , KeyMap.fromList
            ( [ "video" .= (if hasVideo then Just video else Nothing)
              , "draft" .= options.draft
              , "hint_counts" .= hintCounts result
              , "sheet" .= sheet
              ]
                <> [(Key.fromText k, v) | k <- ["duration", "scenes", "dropped", "added", "speed", "speech", "check", "warnings", "stage", "problems", "timings", "metrics", "music", "transitions", "subtitles_burned"], Just v <- [KeyMap.lookup (Key.fromText k) fields]]
            )
        )
 where
  round1 :: Double -> Double
  round1 x = fromIntegral (round (x * 10) :: Int) / 10

-- | 出联络表并取回，返回本机的各页 PNG。
contactSheet :: Zz -> Log -> Text -> FilePath -> IO [FilePath]
contactSheet zz logger out folder = do
  reply <- Zz.call zz "sheet" (object ["out" .= out, "dest" .= (out <> "/sheet")])
  case reply of
    Left why -> warn logger ("联络表没有做成：" <> why) >> pure []
    Right v | not (Zz.isOk v) -> warn logger ("联络表没有做成：" <> T.intercalate "；" (Zz.problemsOf v)) >> pure []
    Right v -> do
      let local = folder </> "sheet"
      exists <- doesDirectoryExist local
      when exists (removeDirectoryRecursive local)
      got <- Zz.fetch zz (out <> "/sheet") folder
      case got of
        Left why -> warn logger ("联络表没有取回：" <> why) >> pure []
        Right () -> do
          let pages = [local </> takeFileName (T.unpack p) | String p <- pagesOf v]
          say logger ("联络表 " <> tshow (length pages) <> " 页：" <> T.pack local)
          pure pages
 where
  pagesOf = \case
    Object o | Just (Array ps) <- KeyMap.lookup "pages" o -> toList ps
    _ -> []

-- | 一开始就有的素材：配图（img-稿件编号，深度报道是 img-F1）与头版。
initialAssets :: Edition -> Text -> Bool -> Map.Map Text Value
initialAssets edition program frontPage =
  Map.fromList $
    [ ("img-" <> a.articleId, imageAsset pic.file pic.credit)
    | s <- edition.sections
    , a <- s.articles <> s.reserve
    , Just pic <- [a.image]
    ]
      <> [("img-F1", imageAsset pic.file pic.credit) | f <- take 1 edition.features, Just pic <- [f.image]]
      <> [("frontpage", imageAsset "frontpage.png" "東亞視界") | frontPage, program == "briefing"]

-- | 简报的出处原文：每篇稿件的全文，以及本报评论（O1）。深度报告的材料表另建。
initialSources :: Edition -> Text -> Map.Map Text Text
initialSources edition = \case
  "briefing" ->
    Map.fromList $
      [(key, articleText board a) | (key, (board, a)) <- Map.toList (articleIndex edition)]
        <> [("O1", T.unlines (o.title : o.paragraphs)) | o <- take 1 edition.opinions]
  _ -> Map.empty

-- | 深度报道细读过的地址（@step.feature.json@ 的检索记录）。
featureTrail :: FilePath -> IO [Text]
featureTrail directory = do
  let path = directory </> "step.feature.json"
  exists <- doesFileExist path
  if not exists
    then pure []
    else do
      decoded <- eitherDecodeFileStrict path
      pure case decoded of
        Right (Object o)
          | Just (Object details) <- KeyMap.lookup "details" o
          , Just (Array trail) <- KeyMap.lookup "trail" details ->
              [T.strip address | String line <- toList trail, Just address <- [T.stripPrefix "细读：" line]]
        _ -> []

{- | 检查配音：在远程机器上真的合成一句（@zz health@），主配音与后备配音都查，报告后端、主机、模型与用时。
与出片一样，@speech_backend@ 不是 command 时不指定后端，用真真自己的配置（写了 local 会把主配音硬放到
没有显卡的远程机器上，查出来的不是出片时走的那条路）。
-}
speechHealth :: Config -> Log -> IO Bool
speechHealth config logger = do
  let cfg = config.video
  zz <- Zz.newZz logger cfg.zhenzhen cfg.remoteEnv cfg.remoteDir 1 "health"
  let request =
        object $
          ["which" .= ("all" :: Text)]
            <> ["config" .= object ["speech" .= object ["backend" .= ("command" :: Text), "command" .= cfg.speechCommand]] | cfg.speechBackend == "command"]
  reply <- Zz.call zz "health" request
  let log' = within "配音" logger
  case reply of
    Left why -> alert log' why >> pure False
    Right v | parts@(_ : _) <- partsOf v -> do
      forM_ parts \(name, result) ->
        if Zz.isOk result
          then say log' (name <> "正常：" <> T.intercalate "，" [k <> "：" <> shown | k <- ["backend", "host", "model", "device", "seconds", "load_seconds"], Just shown <- [field k result]])
          else alert log' (name <> "不能用：" <> T.intercalate "；" (Zz.problemsOf result))
      pure (all (Zz.isOk . snd) parts)
    Right v -> alert log' (T.intercalate "；" (Zz.problemsOf v)) >> pure False
 where
  partsOf = \case
    Object o | Just (Array xs) <- KeyMap.lookup "parts" o -> [(name, result) | Object x <- toList xs, Just (String name) <- [KeyMap.lookup "name" x], Just result <- [KeyMap.lookup "result" x]]
    _ -> []
  field k = \case
    Object o -> case KeyMap.lookup (Key.fromText k) o of
      Just (String s) -> Just s
      Just (Number n) -> Just (T.pack (show n))
      _ -> Nothing
    _ -> Nothing
