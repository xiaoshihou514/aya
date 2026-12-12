{- | 运行日志。

日志写成“操作 + 处理者”的形式：业务代码只调用 'say'、'warn'、'alert'，用 'within' 加上
“[日本]”这样的范围；一条记录交给 'Log' 里的处理者，由它决定写到哪里、写成什么样。
换处理者就能换去向，例如测试时用 'collecting' 收进内存，不用改业务代码。

出报时用的处理者（'newRunLog'）每行带上距开始的秒数，同时写到标准错误和输出目录里的
@run.log@。输出目录要等采集完才知道，之前的记录先缓存，'logToFile' 时补写进文件。
多个线程同时写时整行一次写出，不会交错。
-}
module Aya.Log (
  -- * 操作
  Log,
  Severity (..),
  Entry (..),
  say,
  warn,
  alert,
  within,

  -- * 处理者
  Sink,
  newRunLog,
  logToFile,
  collecting,
  silent,
) where

import Control.Concurrent.MVar
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.IORef
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime, defaultTimeLocale, diffUTCTime, formatTime, getCurrentTime, getZonedTime)
import Numeric (showFFloat)
import System.IO (Handle, IOMode (..), hFlush, openFile, stderr)

-- | 记录的轻重：一般进展、需要留意（换模型、工具出错）、失败（没有交稿、排版失败）。
data Severity = Info | Warning | Failure
  deriving stock (Eq, Ord, Show)

data Entry = Entry
  { severity :: Severity
  , scope :: [Text]
  -- ^ 由外到内，例如 ["流水线", "语言编辑·要闻"]。
  , message :: Text
  }
  deriving stock (Show)

-- | 日志：当前的范围，加上处理记录的处理者。
data Log = Log
  { scope :: [Text]
  , handler :: Entry -> IO ()
  }

record :: Severity -> Log -> Text -> IO ()
record severity logger message = logger.handler Entry{severity, scope = logger.scope, message}

say, warn, alert :: Log -> Text -> IO ()
say = record Info
warn = record Warning
alert = record Failure

-- | 进入一个范围：之后的记录都带上这个标签。
within :: Text -> Log -> Log
within label logger = Log{scope = logger.scope <> [label], handler = logger.handler}

--------------------------------------------------------------------------------
-- 处理者
--------------------------------------------------------------------------------

-- | 出报时的处理者的状态：开始时刻、已经写出的行（文件打开前缓存）、文件。
data Sink = Sink
  { started :: UTCTime
  , lock :: MVar ()
  , pending :: IORef [BS.ByteString]
  , file :: IORef (Maybe (FilePath, Handle))
  }

-- | 写到标准错误；'logToFile' 之后同时写进文件。返回日志与用来接上文件的句柄。
newRunLog :: IO (Log, Sink)
newRunLog = do
  started <- getCurrentTime
  sink <- Sink started <$> newMVar () <*> newIORef [] <*> newIORef Nothing
  local <- getZonedTime
  let logger = Log{scope = [], handler = emit sink}
  say logger ("开始运行，本机时间 " <> T.pack (formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S %Z" local))
  pure (logger, sink)

emit :: Sink -> Entry -> IO ()
emit sink entry = do
  now <- getCurrentTime
  let seconds = realToFrac (diffUTCTime now sink.started) :: Double
      line = encodeUtf8 (format seconds entry <> "\n")
  withMVar sink.lock \_ -> do
    BS.hPut stderr line
    readIORef sink.file >>= \case
      Just (_, handle) -> BS.hPut handle line >> hFlush handle
      Nothing -> modifyIORef' sink.pending (line :)

-- | “  123.4s 警告 [日本] read_article 出错：……”。
format :: Double -> Entry -> Text
format seconds entry =
  T.justifyRight 8 ' ' (T.pack (showFFloat (Just 1) seconds "s"))
    <> " "
    <> tag entry.severity
    <> T.concat ["[" <> s <> "] " | s <- entry.scope]
    <> entry.message
 where
  tag = \case
    Info -> ""
    Warning -> "警告 "
    Failure -> "失败 "

-- | 接上日志文件（追加）：先补写之前缓存的记录。已经接上同一个文件时什么也不做。
logToFile :: Sink -> FilePath -> IO ()
logToFile sink path =
  readIORef sink.file >>= \case
    Just (current, _) | current == path -> pure ()
    _ -> do
      handle <- openFile path AppendMode
      withMVar sink.lock \_ -> do
        earlier <- reverse <$> readIORef sink.pending
        forM_ earlier (BS.hPut handle)
        hFlush handle
        writeIORef sink.pending []
        writeIORef sink.file (Just (path, handle))

-- | 收进内存的处理者，测试用。
collecting :: IO (Log, IO [Entry])
collecting = do
  store <- newIORef []
  pure (Log{scope = [], handler = \entry -> atomicModifyIORef' store \xs -> (entry : xs, ())}, reverse <$> readIORef store)

-- | 什么也不写。
silent :: Log
silent = Log{scope = [], handler = const (pure ())}
