-- | 写到标准错误的进度日志。多个线程同时写时整行一次写出，不会交错。
module Aya.Log (say) where

import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import System.IO (stderr)

say :: Text -> IO ()
say line = BS.hPut stderr (encodeUtf8 (line <> "\n"))
