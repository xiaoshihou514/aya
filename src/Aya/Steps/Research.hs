{- | 检索公开信息的工具，深度报道与评论共用：当日条目（@search_items@）、必应新闻
（@search_news@）、维基百科（@search_wikipedia@）与细读网页（@read_page@）。用哪些来源、
必应新闻的市场与维基百科的语种取自 @[feature]@；不采信的网站（@[policy] exclude_domains@）
从结果里去掉，也不能细读。检索与细读各有次数上限，见过的网页记下媒体名与标题。
-}
module Aya.Steps.Research (
  Research (..),
  newResearch,
  researchTools,
  searchTools,
  excluded,
) where

import Aya.Article (Reader, readArticle, storeText)
import Aya.Collect (Collection (..))
import Aya.Config (Config (..), FeatureConfig (..), PolicyConfig (..))
import Aya.Runtime
import Aya.Search
import Aya.Types (Item (..))
import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import Data.IORef
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Luwu qualified as L
import Luwu.Agent.Tool qualified as LT
import Luwu.Schema.Builders qualified as S

-- | 见过的网页：地址到（媒体，标题）。
type Seen = IORef (Map.Map Text (Text, Text))

-- | 检索与细读的记录。
data Research = Research
  { seen :: Seen
  , searchesLeft :: IORef Int
  , readsLeft :: IORef Int
  , trail :: IORef [Text]
  -- ^ 倒序的检索、细读记录。
  }

newResearch :: Int -> Int -> IO Research
newResearch searches readings = Research <$> newIORef Map.empty <*> newIORef searches <*> newIORef readings <*> newIORef []

-- | 按 @[feature] engines@ 启用的检索工具，加上细读网页。
researchTools :: Env -> Reader -> Research -> [LT.SomeTool]
researchTools env reader research =
  [compiled (searchTool env) | "items" `elem` engines]
    <> [compiled (newsTool env research) | "news" `elem` engines]
    <> [compiled (wikiTool env research) | "wikipedia" `elem` engines]
    <> [compiled (readPageTool env research reader)]
 where
  engines = env.config.feature.engines

-- | 只有检索（必应新闻、维基百科），不含当日条目与细读：视频的深度报告另有细读工具。
searchTools :: Env -> Research -> [LT.SomeTool]
searchTools env research =
  [compiled (newsTool env research) | "news" `elem` engines]
    <> [compiled (wikiTool env research) | "wikipedia" `elem` engines]
 where
  engines = env.config.feature.engines

-- | 用掉一次检索；用完时返回出错的结果。
spend :: IORef Int -> Text -> IO (Maybe LT.ToolResult)
spend counter what = do
  left <- atomicModifyIORef' counter \n -> (n - 1, n)
  pure if left <= 0 then Just (LT.errorToolResult (what <> "次数已经用完。请根据已有材料写稿并交稿。")) else Nothing

excluded :: Env -> Text -> Bool
excluded env address = any blocked env.config.policy.excludeDomains
 where
  host = hostOf address
  blocked pattern
    | "/" `T.isInfixOf` pattern = pattern `T.isInfixOf` address
    | otherwise = host == pattern || ("." <> pattern) `T.isSuffixOf` host

remember :: Research -> [Hit] -> IO ()
remember research hits = modifyIORef' research.seen (Map.union (Map.fromList [(h.url, (h.media, h.title)) | h <- hits]))

record :: Research -> Text -> IO ()
record research line = modifyIORef' research.trail (line :)

hitLines :: [Hit] -> Text
hitLines hits = T.unlines [h.media <> " | " <> h.published <> " | " <> h.title <> "\n  " <> h.url <> "\n  " <> h.snippet | h <- hits]

data QueryParams = QueryParams Text (Maybe Text)

instance FromJSON QueryParams where
  parseJSON = withObject "QueryParams" \o -> QueryParams <$> o .: "query" <*> (o .:? "market" >>= maybe (o .:? "lang") (pure . Just))

newsTool :: Env -> Research -> LT.AgentTool QueryParams
newsTool env research =
  L.agentTool
    "search_news"
    "在必应新闻里检索，返回最多 20 条：媒体、时间、标题、地址与摘要。"
    ( L.jsonParams
        ( objectOf
            [ ("query", S.Required (stringField "检索词，可以是任何语言"))
            , ("market", S.Optional (stringField ("市场，例如 zh-CN、en-US、ja-JP、ko-KR；默认 " <> env.config.feature.newsMarket)))
            ]
        )
    )
    \_ (QueryParams query market) _ _ ->
      spend research.searchesLeft "检索" >>= \case
        Just stop -> pure stop
        Nothing -> do
          record research ("必应新闻：" <> query)
          result <- searchNews env.http (fromMaybe env.config.feature.newsMarket market) query
          case result of
            Left problem -> pure (LT.errorToolResult ("检索失败：" <> problem))
            Right found -> do
              let hits = filter (not . excluded env . (.url)) found
              remember research hits
              pure (textResult if null hits then "没有结果，换个检索词试试。" else hitLines hits)

wikiTool :: Env -> Research -> LT.AgentTool QueryParams
wikiTool env research =
  L.agentTool
    "search_wikipedia"
    "在维基百科里检索条目，返回条目名、地址与摘要。要看条目正文，把地址交给 read_page。"
    ( L.jsonParams
        ( objectOf
            [ ("query", S.Required (stringField "检索词"))
            , ("lang", S.Optional (choice env.config.feature.wikipediaLangs "语种，默认第一个"))
            ]
        )
    )
    \_ (QueryParams query lang) _ _ ->
      spend research.searchesLeft "检索" >>= \case
        Just stop -> pure stop
        Nothing -> do
          let chosen = fromMaybe (headOr "zh" env.config.feature.wikipediaLangs) lang
          record research ("维基百科（" <> chosen <> "）：" <> query)
          result <- searchWikipedia env.http chosen query
          case result of
            Left problem -> pure (LT.errorToolResult ("检索失败：" <> problem))
            Right hits -> do
              remember research hits
              pure (textResult if null hits then "没有结果，换个检索词试试。" else hitLines hits)

newtype UrlParams = UrlParams Text

instance FromJSON UrlParams where
  parseJSON = withObject "UrlParams" \o -> UrlParams <$> o .: "url"

readPageTool :: Env -> Research -> Reader -> LT.AgentTool UrlParams
readPageTool env research reader =
  L.agentTool
    "read_page"
    "细读一个网页的正文：检索结果里的新闻、维基百科条目，或当日条目的原文地址。"
    (L.jsonParams (objectOf [("url", S.Required (stringField "网页地址"))]))
    \_ (UrlParams address) _ _ ->
      if excluded env address
        then pure (LT.errorToolResult "这个网站不在本报采信的范围内，请换一个来源。")
        else
          spend research.readsLeft "细读" >>= \case
            Just stop -> pure stop
            Nothing -> do
              record research ("细读：" <> address)
              result <- case wikipediaPage address of
                Just (lang, title) -> do
                  fetched <- readWikipedia env.http 9000 lang title
                  either (const (pure ())) (storeText reader address . (("标题：" <> title <> "\n\n") <>)) fetched
                  pure fetched
                Nothing -> readArticle reader address
              case result of
                Left problem -> pure (LT.errorToolResult ("读取失败：" <> problem <> "。换一个网页读。"))
                Right text -> do
                  known <- Map.member address <$> readIORef research.seen
                  let item = [i | i <- env.collection.items <> env.collection.outerRest, i.url == address]
                      label = case (wikipediaPage address, item) of
                        (Just (_, title), _) -> ("维基百科", title)
                        (_, i : _) -> (i.sourceName, i.title)
                        _ -> (hostOf address, T.take 60 (headOr "" (T.lines text)))
                  if known then pure () else modifyIORef' research.seen (Map.insert address label)
                  pure (textResult ("地址：" <> address <> "\n\n" <> text))


headOr :: a -> [a] -> a
headOr fallback = \case
  x : _ -> x
  [] -> fallback
