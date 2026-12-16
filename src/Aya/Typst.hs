{- | 用 Typst 排出报纸版式的 PDF。

稿件内容写进 @paper.json@，版式在模板 @templates/paper.typ@ 里，模板用 @json()@ 读取数据。
文字从不拼进 Typst 源码，所以稿件里的 @#@、@*@、@[@ 等字符不会被当成标记。
-}
module Aya.Typst (typesetPaper, frontPageImage) where

import Aya.Paper (Paper)
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (canonicalizePath, copyFile, createDirectoryIfMissing, doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath (joinPath, makeRelative, splitDirectories, takeDirectory, (</>))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)

{- | 在出版目录里写出 @paper.json@，复制模板 @paper.typ@，编译成 @report.pdf@。返回 PDF 路径或失败原因。

模板目录里的图片（报头的图标）不复制：编译时把 Typst 的根目录（@--root@）放宽到出版目录与
模板目录共同的上级目录，再用 @--input assets=…@ 告诉模板到哪里找，每期不必各存一份。
-}
typesetPaper :: FilePath -> FilePath -> Paper -> IO (Either Text FilePath)
typesetPaper template directory paper = do
  BL.writeFile (directory </> "paper.json") (encodePretty paper)
  copyFile template (directory </> "paper.typ")
  -- 根目录与两个目录用同一种写法的路径来比较：都解析成不含符号链接的绝对路径。
  output <- canonicalizePath directory
  assets <- canonicalizePath (takeDirectory template)
  let root = commonAncestor output assets
  typst <- findExecutable "typst"
  case typst of
    Nothing -> pure (Left "找不到 typst 命令，只生成了 paper.json 与 paper.typ")
    Just executable -> do
      (code, _, problems) <-
        readCreateProcessWithExitCode
          (proc executable ["compile", "--root", root, "--input", "assets=" <> rooted root assets, "paper.typ", "report.pdf"]){cwd = Just directory}
          ""
      pure case code of
        ExitSuccess -> Right (directory </> "report.pdf")
        ExitFailure _ -> Left ("typst 编译失败：" <> T.pack problems)

{- | 把已经排好的报纸（出版目录里的 @paper.json@ 与 @paper.typ@）的头版输出成 PNG，供视频的头版画面用。
@output@ 相对于出版目录。
-}
frontPageImage :: FilePath -> FilePath -> FilePath -> IO (Either Text FilePath)
frontPageImage template directory output = do
  built <- doesFileExist (directory </> "paper.typ")
  if not built
    then pure (Left "出版目录里没有 paper.typ，先排版")
    else do
      createDirectoryIfMissing True (takeDirectory (directory </> output))
      root <- commonAncestor <$> canonicalizePath directory <*> canonicalizePath (takeDirectory template)
      assets <- canonicalizePath (takeDirectory template)
      typst <- findExecutable "typst"
      case typst of
        Nothing -> pure (Left "找不到 typst 命令")
        Just executable -> do
          (code, _, problems) <-
            readCreateProcessWithExitCode
              (proc executable ["compile", "--root", root, "--input", "assets=" <> rooted root assets, "--pages", "1", "--ppi", "150", "paper.typ", output]){cwd = Just directory}
              ""
          pure case code of
            ExitSuccess -> Right (directory </> output)
            ExitFailure _ -> Left ("typst 输出头版失败：" <> T.pack problems)

-- | 两个绝对路径共同的上级目录；最不济是文件系统的根。
commonAncestor :: FilePath -> FilePath -> FilePath
commonAncestor a b = joinPath (map fst (takeWhile (uncurry (==)) (zip (splitDirectories a) (splitDirectories b))))

-- | Typst 里以根目录为起点的绝对路径，例如 @/templates@；就是根目录本身时为空，模板在后面接 @/icon.png@。
rooted :: FilePath -> FilePath -> FilePath
rooted root path = case makeRelative root path of
  "." -> ""
  relative -> "/" <> relative
