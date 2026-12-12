{- | 配图：从稿件引用的原文网页里找一张图，下载到出版目录的 @images/@，交给排版。

找图的顺序：@og:image@、@twitter:image@，再退到正文里的第一张大图（新华网、人民网等没有
@og:image@）。同一张图被几篇稿件引用时多半是网站标志，不用。下载后用 ImageMagick 统一转成
JPEG，长边不超过 1400 像素；宽度不足 400 像素、长宽比过于极端，或灰度熵低于 0.4（大面积纯色，
多半是标志或占位图，地址是散列值时按文件名识别不出来）的丢掉。

每个原文地址的结果缓存在 @images/@ 里（文件名是地址的散列），重新排版时不再下载。
-}
module Aya.Images (illustrate) where

import Aya.Http (Http, fetchBytes, fetchText, resolveUrl)
import Aya.Log (Log, say)
import Aya.Time (dayFromUrl)
import Data.Time (diffDays)
import Aya.Edition
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.QSem
import Control.Exception (bracket_)
import Control.Monad (forM)
import Data.Bits (xor)
import Data.ByteString qualified as BS
import Data.Char (ord, toLower)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import Text.HTML.TagSoup
import Text.Read (readMaybe)

-- | 给每版的正式稿件（不含简讯）与深度报道配图。
illustrate :: Log -> Http -> FilePath -> Edition -> IO Edition
illustrate logger http directory edition = do
  createDirectoryIfMissing True (directory </> "images")
  semaphore <- newQSem 8
  let throttled :: forall a. IO a -> IO a
      throttled = bracket_ (waitQSem semaphore) (signalQSem semaphore)
      stories = filter (not . isBrief) (printedArticles edition)
      pageUrls = dedupe (concatMap (map (.url) . (.sources)) stories <> concatMap (map (.url) . (.sources)) edition.features)
  -- 先找出每个原文地址的候选图片，用于识别多篇共用的标志图。
  candidates <- Map.fromList <$> forConcurrently pageUrls \url -> (url,) <$> throttled (findCandidates http url)
  let usage = Map.fromListWith (+) [(c, 1 :: Int) | cs <- Map.elems candidates, c <- take 1 cs]
      shared c = Map.findWithDefault 0 c usage > 1
      pick sources = throttled (pickImage candidates shared sources)
  illustrated <- forM edition.sections \section -> do
    articles <- forConcurrently section.articles \article ->
      if isBrief article then pure article else (`setArticleImage` article) <$> pick article.sources
    pure section{articles}
  features <- forConcurrently edition.features \feature -> (`setFeatureImage` feature) <$> pick feature.sources
  let found = length [() | s <- illustrated, a <- s.articles, Just _ <- [a.image]]
  say logger ("配图：" <> tshow found <> " / " <> tshow (length stories) <> " 篇稿件")
  pure edition{sections = illustrated, features}
 where
  pickImage candidates shared sources = firstJustM
    [ tryCandidate source.media source.url candidate
    | source <- sources
    , candidate <- filter (not . shared) (Map.findWithDefault [] source.url candidates)
    ]
  tryCandidate credit pageUrl imageUrl = do
    let stem = "images" </> hashName (pageUrl <> " " <> imageUrl)
        final = stem <> ".jpg"
    cached <- doesFileExist (directory </> final)
    if cached
      then do
        size <- inspect (directory </> final)
        pure case size of
          Just (w, h, entropy) | usable w h entropy -> Just (accept credit final (w, h))
          _ -> Nothing
      else do
        downloaded <- fetchBytes http imageUrl (Just pageUrl) 12_000_000
        case downloaded of
          Left _ -> pure Nothing
          Right bytes
            | BS.length bytes < 8000 -> pure Nothing
            | otherwise -> do
                let raw = directory </> stem <> ".download"
                BS.writeFile raw bytes
                (code, _, _) <- readProcessWithExitCode "magick" [raw <> "[0]", "-auto-orient", "-resize", "1400x1400>", "-strip", "-quality", "82", directory </> final] ""
                removeFile raw
                case code of
                  ExitSuccess -> do
                    size <- inspect (directory </> final)
                    case size of
                      Just (w, h, entropy) | usable w h entropy -> pure (Just (accept credit final (w, h)))
                      _ -> removeFile (directory </> final) >> pure Nothing
                  ExitFailure _ -> pure Nothing
  accept credit file (w, h) = Picture{file = T.pack file, credit, width = w, height = h}
  usable w h entropy = w >= 400 && h >= 200 && ratio >= 0.6 && ratio <= 2.6 && entropy >= (0.4 :: Double)
   where
    ratio = fromIntegral w / fromIntegral h :: Double

-- | 原文网页里的候选图片地址，按优先级排列。
findCandidates :: Http -> Text -> IO [Text]
findCandidates http pageUrl
  | ".wikipedia.org/" `T.isInfixOf` pageUrl = pure []
  | otherwise = do
      page <- fetchText http pageUrl
      pure case page of
        Left _ -> []
        Right html ->
          take 4 . dedupe . filter (not . generic) $
            mapMaybe (resolveUrl pageUrl) (metaImages tags) <> filter dated (mapMaybe (resolveUrl pageUrl) (bodyImages tags))
         where
          tags = canonicalizeTags (parseTags (T.take 600_000 html))
 where
  -- 正文里的图只认地址带日期、且与文章日期相差三天以内的，避免取到侧栏和推荐位的图；
  -- 电子版网站的正文图片是版面缩略图，不取。
  dated image = case (dayFromUrl pageUrl, dayFromUrl image) of
    (Just articleDay, Just imageDay) -> not epaper && abs (diffDays articleDay imageDay) <= 3
    _ -> False
  epaper = any (`T.isInfixOf` pageUrl) ["paper.people.com.cn", "epaper.gmw.cn", "paper.ce.cn"]

-- | 全站通用的分享图、标志与占位图。
generic :: Text -> Bool
generic url = any (`T.isInfixOf` name) markers
 where
  name = T.toLower (T.takeWhileEnd (/= '/') (T.takeWhile (/= '?') url))
  markers = ["logo", "icon", "avatar", "qrcode", "ewm", "share", "banner", "sprite", "blank", "loading", "og_image", "ogimage", "ogp", "pic_fb", "default", "noimage", "placeholder", "fallback"]

metaImages :: [Tag Text] -> [Text]
metaImages tags =
  [ content
  | TagOpen "meta" attributes <- tags
  , let key = maybe "" T.toLower (lookup "property" attributes <> lookup "name" attributes)
  , key `elem` ["og:image", "og:image:url", "og:image:secure_url", "twitter:image", "twitter:image:src"]
  , Just content <- [lookup "content" attributes]
  , not (T.null (T.strip content))
  ]

-- | 正文里像照片的图片：JPEG、PNG 或 WebP。
bodyImages :: [Tag Text] -> [Text]
bodyImages tags =
  take 3
    [ src
    | TagOpen "img" attributes <- tags
    , Just src <- [lookup "src" attributes <> lookup "data-src" attributes]
    , let lowered = map toLower (T.unpack src)
    , any (`isInfixOf` lowered) [".jpg", ".jpeg", ".png", ".webp"]
    ]

-- | 用 ImageMagick 读出宽高与灰度熵（0 到 1；照片一般在 0.6 以上，标志图很低）。
inspect :: FilePath -> IO (Maybe (Int, Int, Double))
inspect path = do
  (code, out, _) <- readProcessWithExitCode "magick" [path, "-colorspace", "Gray", "-format", "%w %h %[entropy]", "info:"] ""
  pure case (code, words out) of
    (ExitSuccess, [w, h, e]) -> (,,) <$> readMaybe w <*> readMaybe h <*> readMaybe e
    _ -> Nothing

-- | FNV-1a 散列，作缓存文件名。
hashName :: Text -> FilePath
hashName text = showHex (T.foldl' step 14695981039346656037 text) ""
 where
  step :: Word64 -> Char -> Word64
  step acc c = (acc `xor` fromIntegral (ord c)) * 1099511628211

dedupe :: (Eq a) => [a] -> [a]
dedupe = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

firstJustM :: [IO (Maybe a)] -> IO (Maybe a)
firstJustM [] = pure Nothing
firstJustM (action : rest) = action >>= maybe (firstJustM rest) (pure . Just)

tshow :: (Show a) => a -> Text
tshow = T.pack . show
