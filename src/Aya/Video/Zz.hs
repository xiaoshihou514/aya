{- | 调用视频框架“真真”的命令行程序 @zz@（需求 L2）。

@zz@ 的每个命令都是“JSON 进、JSON 出”，在远程机器上运行：经真真仓库的 @scripts/remote@ 登录，
在远程工作目录（@$ZZ_HOME/<remote_dir>/<日期>@）里执行。远程机器、用户名与密钥只写在
@~/.config/zhenzhen/remote.env@ 里，这里不碰。

* 'call' 运行一个命令；'batch' 在一次登录里依次运行几个命令（播音稿检查一次几十句，逐句登录太慢）；
* 'push' 把本机文件传到远程工作目录，'fetch' 取回；
* 'render' 出片，把 @zz@ 的进度逐行写进日志；
* 'checkIn' 开工前确认远程目录写得进去，'cleanUp' 用完删掉。

远程目录默认是真真的；配了 @remote_env@ 时用那份设置里的（经环境变量 @ZZ_REMOTE_ENV@ 交给 @scripts/remote@），
那是 aya 独占的目录，只有这时、并且目录里有标记文件 @.aya-owned@ 才会删东西。

同时发起的连接数有上限（经跳板机，连接太多会被拒）。登录失败（ssh 的退出码 255）时隔几秒重试。
-}
module Aya.Video.Zz (
  Zz (..),
  newZz,
  call,
  callWithin,
  batch,
  push,
  fetch,
  render,
  checkIn,
  cleanUp,
  remote,
  quoted,
  isOk,
  problemsOf,
  textField,
  numberField,
) where

import Aya.Log (Log, say, warn, within)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.QSem
import Control.Exception (SomeException, bracket_, onException, try)
import Data.Aeson (Value (..), eitherDecodeStrict, encode)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.Foldable (toList)
import Data.IORef
import Data.Scientific (toRealFloat)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import System.Directory (getHomeDirectory)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (Handle, hClose, hIsEOF, hSetBinaryMode)
import System.Process

data Zz = Zz
  { script :: FilePath
  -- ^ 真真仓库的 @scripts/remote@。
  , settings :: Maybe FilePath
  -- ^ aya 自己的远程设置（@ZZ_REMOTE_ENV@）；没有时用真真的，远程目录与真真共用。
  , root :: Text
  -- ^ 放各期的目录，例如 @runs/aya@。
  , base :: Text
  -- ^ 本期在远程工作目录下的相对路径，例如 @runs/aya/2026-12-16@。
  , gate :: QSem
  , logger :: Log
  }

-- | @key@ 是本期的目录名（日期）。
newZz :: Log -> FilePath -> Maybe FilePath -> Text -> Int -> Text -> IO Zz
newZz logger zhenzhen remoteEnv remoteDir concurrency key = do
  gate <- newQSem (max 1 concurrency)
  settings <- traverse expandHome remoteEnv
  let root = T.dropWhileEnd (== '/') remoteDir
  pure
    Zz
      { script = zhenzhen </> "scripts" </> "remote"
      , settings
      , root
      , base = root <> "/" <> key
      , gate
      , logger = within "真真" logger
      }
 where
  expandHome = \case
    '~' : '/' : rest -> (</> rest) <$> getHomeDirectory
    path -> pure path

-- | 运行一个命令。返回 @zz@ 的结果（其中 @ok@ 可能为假）；没有拿到 JSON 时返回原因。
call :: Zz -> Text -> Value -> IO (Either Text Value)
call zz command request = do
  (code, out, err) <- remote zz ("zz " <> command) (BL.toStrict (encode request)) Nothing
  pure (decodeResult command code out err)

{- | 同 'call'，超过这么多秒就在远程整组结束（连同它起的下载程序）。取片要用：对方传到一半不再发数据时，
下载会一直挂着，占着一个连接名额，整批稿件跟着等；光结束本机这一头，远程的下载也不会停。
-}
callWithin :: Int -> Zz -> Text -> Value -> IO (Either Text Value)
callWithin seconds zz command request = do
  (code, out, err) <- remote zz ("timeout -k 10 " <> tshow seconds <> " zz " <> command) (BL.toStrict (encode request)) Nothing
  pure case code of
    ExitFailure n | n `elem` [124, 137] -> Left ("超过 " <> tshow seconds <> " 秒没有做完，不等了")
    _ -> decodeResult command code out err

-- | 在一次登录里依次运行几个命令，结果与请求一一对应。
batch :: Zz -> [(Text, Value)] -> IO [Either Text Value]
batch _ [] = pure []
batch zz requests = do
  let input = BS.concat [BL.toStrict (encodeLine command request) | (command, request) <- requests]
      encodeLine command request = BL.fromStrict (encodeUtf8 command) <> "\t" <> encode request <> "\n"
  (code, out, err) <- remote zz loop input Nothing
  let replies = filter (not . BS.null) (BC.lines out)
  pure
    if length replies /= length requests
      then [Left ("批量调用 zz 失败（退出码 " <> codeText code <> "，收到 " <> tshow (length replies) <> " / " <> tshow (length requests) <> " 个结果）：" <> tailText err) | _ <- requests]
      else [either (Left . T.pack) Right (eitherDecodeStrict reply) | reply <- replies]
 where
  -- 每行“命令<TAB>请求”。zz 的问题也是 JSON（ok 为假）；崩溃时没有输出，补一个失败的结果，保持一一对应。
  loop =
    "tab=$(printf '\\t'); while IFS=\"$tab\" read -r cmd req; do "
      <> "out=$(printf '%s' \"$req\" | zz \"$cmd\" 2>/dev/null | tr -d '\\n'); "
      <> "[ -n \"$out\" ] || out='{\"ok\":false,\"problems\":[\"zz 没有返回结果\"]}'; "
      <> "printf '%s\\n' \"$out\"; done"

-- | 把本机的文件或目录传到远程工作目录下的 @target@（目录以斜杠结尾时传其中的内容）。
push :: Zz -> FilePath -> Text -> IO (Either Text ())
push zz local target = do
  let parent = T.pack (takeDirectory (T.unpack (T.dropWhileEnd (== '/') target)))
  (made, _, err0) <- remote zz ("mkdir -p " <> quoted parent) "" Nothing
  case made of
    ExitFailure _ -> pure (Left ("建不了远程目录 " <> parent <> "：" <> tailText err0))
    ExitSuccess -> do
      (code, _, err) <- runScript zz ["push", local, T.unpack (zz.base <> "/" <> target)] "" Nothing
      pure case code of
        ExitSuccess -> Right ()
        ExitFailure _ -> Left ("传不上 " <> T.pack local <> "：" <> tailText err)

-- | 取回远程工作目录下的 @source@，放进本机目录 @local@。
fetch :: Zz -> Text -> FilePath -> IO (Either Text ())
fetch zz source local = do
  (code, _, err) <- runScript zz ["fetch", T.unpack (zz.base <> "/" <> source), local] "" Nothing
  pure case code of
    ExitSuccess -> Right ()
    ExitFailure _ -> Left ("取不回 " <> source <> "：" <> tailText err)

-- | 出片：@zz render@，进度逐行写进日志。
render :: Zz -> Text -> Value -> IO (Either Text Value)
render zz label request = do
  let progress = within label zz.logger
  (code, out, err) <- remote zz "zz render" (BL.toStrict (encode request)) (Just (say progress))
  pure (decodeResult "render" code out err)

{- | 开工前：试写 8 MB，登录不上或写不进去就返回原因，免得撰稿半小时后才发现出不了片。
目录是 aya 独占的时，顺手删掉别的日期里 20 小时没有动过的（没出成片而留下来备补做的）。
-}
checkIn :: Zz -> IO (Either Text ())
checkIn zz = do
  (code, _, err) <- remote zz (prune <> "dd if=/dev/zero of=.write-test bs=1M count=8 conv=fsync status=none; code=$?; rm -f .write-test; exit $code") "" Nothing
  pure case code of
    ExitSuccess -> Right ()
    -- ssh 自己出错（连不上、密钥不认）时退出码是 255。
    ExitFailure 255 -> Left ("登录不上远程机器，不做视频（检查网络与密钥）：" <> tailText err)
    ExitFailure _ -> Left ("远程工作目录写不进去，不做视频（多半是共享盘满了）：" <> tailText err)
 where
  prune = case zz.settings of
    Nothing -> ""
    Just _ ->
      owned <> "for d in \"$ZZ_HOME\"/" <> quoted zz.root <> "/*/; do "
        <> "[ \"$d\" -ef . ] || [ -n \"$(find \"$d\" -mmin -1200 -print -quit)\" ] || rm -rf -- \"$d\"; done; fi; "

{- | 片子取回以后删掉本期的远程目录；没有别的期留在那里时，连缓存（图片、片段、配音）一起删。
只删 aya 独占的目录：与真真共用时什么也不做，返回假。
-}
cleanUp :: Zz -> IO (Either Text Bool)
cleanUp zz = case zz.settings of
  Nothing -> pure (Right False)
  Just _ -> do
    (code, _, err) <- remote zz command "" Nothing
    pure case code of
      ExitSuccess -> Right True
      ExitFailure _ -> Left (tailText err)
 where
  command =
    owned <> "cd \"$ZZ_HOME\" && rm -rf -- " <> quoted zz.base
      <> " && find " <> quoted zz.root <> " -mindepth 1 -maxdepth 1 -type d -empty -delete"
      <> " && { [ -n \"$(ls -A " <> quoted zz.root <> ")\" ] || find cache -mindepth 1 -delete; }; else echo '目录里没有标记文件 .aya-owned，不删' >&2; exit 3; fi"

-- | 只在有标记文件的目录里删东西：设置写错、指到与真真共用的目录时，不会把别人的素材删掉。
owned :: Text
owned = "if [ -e \"$ZZ_HOME/.aya-owned\" ]; then "

--------------------------------------------------------------------------------
-- 结果
--------------------------------------------------------------------------------

isOk :: Value -> Bool
isOk = \case
  Object o -> KeyMap.lookup "ok" o == Just (Bool True)
  _ -> False

-- | 结果里的问题清单（@problems@）。
problemsOf :: Value -> [Text]
problemsOf = \case
  Object o -> case KeyMap.lookup "problems" o of
    Just (Array items) -> [t | String t <- toList items]
    _ -> []
  _ -> []

textField :: Text -> Value -> Maybe Text
textField key = \case
  Object o -> case KeyMap.lookup (Key.fromText key) o of
    Just (String t) -> Just t
    _ -> Nothing
  _ -> Nothing

numberField :: Text -> Value -> Maybe Double
numberField key = \case
  Object o -> case KeyMap.lookup (Key.fromText key) o of
    Just (Number n) -> Just (toRealFloat n)
    _ -> Nothing
  _ -> Nothing

--------------------------------------------------------------------------------
-- 进程
--------------------------------------------------------------------------------

{- | 在远程工作目录里执行一条命令。登录失败时（ssh 的退出码 255）隔 5 秒重试，最多两次。
-}
remote :: Zz -> Text -> BS.ByteString -> Maybe (Text -> IO ()) -> IO (ExitCode, BS.ByteString, Text)
remote zz command input onLine = attempt (2 :: Int)
 where
  directory = "\"$ZZ_HOME\"/" <> quoted zz.base
  -- 命令放进花括号：里面有分号时，目录建不成或进不去也不会在别的目录里接着跑。
  line = "mkdir -p " <> directory <> " && cd " <> directory <> " && { " <> command <> "\n}"
  attempt retries = do
    result@(code, _, err) <- runScript zz ["sh", T.unpack line] input onLine
    case code of
      ExitFailure 255 | retries > 0 -> do
        warn zz.logger ("登录远程机器失败，5 秒后重试：" <> tailText err)
        threadDelay 5_000_000
        attempt (retries - 1)
      _ -> pure result

-- | 运行 @scripts/remote@，受连接数上限约束。标准错误逐行交给 @onLine@（有的话）。
runScript :: Zz -> [String] -> BS.ByteString -> Maybe (Text -> IO ()) -> IO (ExitCode, BS.ByteString, Text)
runScript zz arguments input onLine =
  bracket_ (waitQSem zz.gate) (signalQSem zz.gate) do
    outcome <- try (runBytes zz.settings zz.script arguments input onLine)
    pure case outcome of
      Right result -> result
      Left (problem :: SomeException) -> (ExitFailure 127, "", "运行 " <> T.pack zz.script <> " 失败：" <> tshow problem)

-- | 运行一个程序：写入标准输入，读回标准输出（字节）与标准错误（逐行）。调用方被打断时结束子进程。
runBytes :: Maybe FilePath -> FilePath -> [String] -> BS.ByteString -> Maybe (Text -> IO ()) -> IO (ExitCode, BS.ByteString, Text)
runBytes settings executable arguments input onLine = do
  inherited <- getEnvironment
  let environment = (\path -> ("ZZ_REMOTE_ENV", path) : filter ((/= "ZZ_REMOTE_ENV") . fst) inherited) <$> settings
  (Just hin, Just hout, Just herr, handle) <-
    createProcess (proc executable arguments){env = environment, std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe}
  mapM_ (`hSetBinaryMode` True) [hin, hout, herr]
  ( withAsync (try @SomeException (BS.hPut hin input) >> try @SomeException (hClose hin)) \writer ->
      withAsync (BS.hGetContents hout) \reader ->
        withAsync (readLines herr) \errors -> do
          out <- wait reader
          err <- wait errors
          _ <- wait writer
          code <- waitForProcess handle
          pure (code, out, T.unlines err)
    )
    `onException` (terminateProcess handle >> waitForProcess handle)
 where
  readLines :: Handle -> IO [Text]
  readLines h = do
    collected <- newIORef []
    let go = do
          eof <- hIsEOF h
          if eof
            then pure ()
            else do
              text <- T.stripEnd . decodeUtf8Lenient <$> BC.hGetLine h
              mapM_ ($ text) onLine
              modifyIORef' collected (text :)
              go
    go
    reverse <$> readIORef collected

decodeResult :: Text -> ExitCode -> BS.ByteString -> Text -> Either Text Value
decodeResult command code out err = case eitherDecodeStrict out of
  Right value -> Right value
  Left _ -> Left ("zz " <> command <> " 没有返回 JSON 结果（退出码 " <> codeText code <> "）：" <> tailText err)

-- | 标准错误的最后几行，去掉空行。
tailText :: Text -> Text
tailText err = case filter (not . T.null . T.strip) (T.lines err) of
  [] -> "没有说明"
  ls -> T.intercalate "；" (lastN 4 ls)
 where
  lastN n xs = drop (length xs - n) xs

codeText :: ExitCode -> Text
codeText = \case
  ExitSuccess -> "0"
  ExitFailure n -> tshow n

-- | 放进远程 shell 的单引号字符串。
quoted :: Text -> Text
quoted t = "'" <> T.replace "'" "'\\''" t <> "'"

tshow :: (Show a) => a -> Text
tshow = T.pack . show
