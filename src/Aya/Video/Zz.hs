{- | 调用视频框架“真真”的命令行程序 @zz@（需求 L2）。

@zz@ 的每个命令都是“JSON 进、JSON 出”，在远程机器上运行：经真真仓库的 @scripts/remote@ 登录，
在远程工作目录（@$ZZ_HOME/<remote_dir>/<日期>@）里执行。远程机器、用户名与密钥只写在
@~/.config/zhenzhen/remote.env@ 里，这里不碰。

* 'call' 运行一个命令；'batch' 在一次登录里依次运行几个命令（播音稿检查一次几十句，逐句登录太慢）；
* 'push' 把本机文件传到远程工作目录，'fetch' 取回；
* 'render' 出片，把 @zz@ 的进度逐行写进日志。

同时发起的连接数有上限（经跳板机，连接太多会被拒）。登录失败（ssh 的退出码 255）时隔几秒重试。
-}
module Aya.Video.Zz (
  Zz (..),
  newZz,
  call,
  batch,
  push,
  fetch,
  render,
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
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (Handle, hClose, hIsEOF, hSetBinaryMode)
import System.Process

data Zz = Zz
  { script :: FilePath
  -- ^ 真真仓库的 @scripts/remote@。
  , base :: Text
  -- ^ 本期在远程工作目录下的相对路径，例如 @runs/aya/2026-12-16@。
  , gate :: QSem
  , logger :: Log
  }

-- | @key@ 是本期的目录名（日期）。
newZz :: Log -> FilePath -> Text -> Int -> Text -> IO Zz
newZz logger zhenzhen remoteDir concurrency key = do
  gate <- newQSem (max 1 concurrency)
  pure
    Zz
      { script = zhenzhen </> "scripts" </> "remote"
      , base = T.dropWhileEnd (== '/') remoteDir <> "/" <> key
      , gate
      , logger = within "真真" logger
      }

-- | 运行一个命令。返回 @zz@ 的结果（其中 @ok@ 可能为假）；没有拿到 JSON 时返回原因。
call :: Zz -> Text -> Value -> IO (Either Text Value)
call zz command request = do
  (code, out, err) <- remote zz ("zz " <> command) (BL.toStrict (encode request)) Nothing
  pure (decodeResult command code out err)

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
  line = "mkdir -p " <> directory <> " && cd " <> directory <> " && " <> command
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
    outcome <- try (runBytes zz.script arguments input onLine)
    pure case outcome of
      Right result -> result
      Left (problem :: SomeException) -> (ExitFailure 127, "", "运行 " <> T.pack zz.script <> " 失败：" <> tshow problem)

-- | 运行一个程序：写入标准输入，读回标准输出（字节）与标准错误（逐行）。调用方被打断时结束子进程。
runBytes :: FilePath -> [String] -> BS.ByteString -> Maybe (Text -> IO ()) -> IO (ExitCode, BS.ByteString, Text)
runBytes executable arguments input onLine = do
  (Just hin, Just hout, Just herr, handle) <-
    createProcess (proc executable arguments){std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe}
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
