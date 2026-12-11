{- | 用 Typst 排出报纸版式的 PDF。

稿件内容写进 @paper.json@，版式在模板 @templates/paper.typ@ 里，模板用 @json()@ 读取数据。
文字从不拼进 Typst 源码，所以稿件里的 @#@、@*@、@[@ 等字符不会被当成标记。
-}
module Aya.Typst (typesetPaper) where

import Aya.Paper (Paper)
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (copyFile, findExecutable, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeExtension, (</>))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)

{- | 在出版目录里写出 @paper.json@，复制模板 @paper.typ@ 及模板目录里的图片（例如报头的图标），
编译成 @report.pdf@。返回 PDF 路径或失败原因。
-}
typesetPaper :: FilePath -> FilePath -> Paper -> IO (Either Text FilePath)
typesetPaper template directory paper = do
  BL.writeFile (directory </> "paper.json") (encodePretty paper)
  copyFile template (directory </> "paper.typ")
  assets <- filter ((`elem` [".png", ".jpg", ".jpeg", ".svg"]) . takeExtension) <$> listDirectory (takeDirectory template)
  mapM_ (\asset -> copyFile (takeDirectory template </> asset) (directory </> asset)) assets
  typst <- findExecutable "typst"
  case typst of
    Nothing -> pure (Left "找不到 typst 命令，只生成了 paper.json 与 paper.typ")
    Just executable -> do
      (code, _, problems) <-
        readCreateProcessWithExitCode
          (proc executable ["compile", "paper.typ", "report.pdf"]){cwd = Just directory}
          ""
      pure case code of
        ExitSuccess -> Right (directory </> "report.pdf")
        ExitFailure _ -> Left ("typst 编译失败：" <> T.pack problems)
