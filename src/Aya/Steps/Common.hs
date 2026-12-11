-- | 流水线各步的公共部件：列出本期稿件、查看稿件全文、选模型、限制。
module Aya.Steps.Common (
  articleLine,
  articleText,
  editionOutline,
  viewArticleTool,
  stepEnv,
  articleIndex,
) where

import Aya.Edition
import Aya.Llm (Llm (..), lookupModel, parseThinking)
import Aya.Runtime
import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Luwu qualified as L
import Luwu.Agent.Tool qualified as LT
import Luwu.Schema.Builders qualified as S

-- | 一行概要：[编号] 版面｜角色｜地区｜主题｜导语（截断）。
articleLine :: Text -> Article -> Text
articleLine board a =
  "[" <> a.articleId <> "] " <> board <> "｜" <> a.role <> "｜" <> a.region <> "｜" <> a.headline <> "｜" <> T.take 90 a.lead

-- | 全文，供模型阅读。
articleText :: Text -> Article -> Text
articleText board a =
  T.unlines $
    [ "稿件 " <> a.articleId <> "（" <> board <> "，" <> a.role <> "，重要性 " <> tshow a.importance <> "，" <> a.region <> "）"
    , "引题：" <> fromMaybe "（无）" a.kicker
    , "主题：" <> a.headline
    , "副题：" <> fromMaybe "（无）" a.subheadline
    , "电头：" <> a.dateline
    , "导语：" <> a.lead
    ]
      <> ["主体：" <> p | p <- a.body]
      <> ["背景：" <> b | Just b <- [a.background]]
      <> ["编者按：" <> n | Just n <- [a.editorNote]]
      <> ["来源：" <> c.media <> (if T.null c.note then "" else "（" <> c.note <> "）") | c <- a.sources]

-- | 全部稿件的编号索引，带所在版面。
articleIndex :: Edition -> Map.Map Text (Text, Article)
articleIndex edition = Map.fromList [(a.articleId, (s.board, a)) | s <- edition.sections, a <- s.articles <> s.reserve]

-- | 本期的提纲：各版稿件一行一篇（不含候补简讯），以及已有的深度报道与评论。
editionOutline :: Edition -> [Text]
editionOutline edition =
  concat
    [ ("## " <> s.board) : map (articleLine s.board) s.articles
    | s <- edition.sections
    ]
    <> concat [["", "## 深度报道：" <> f.headline, f.summary] | f <- edition.features]
    <> concat [["", "## 评论（" <> o.column <> "）：" <> o.title] | o <- edition.opinions]

newtype ArticleParams = ArticleParams Text

instance FromJSON ArticleParams where
  parseJSON = withObject "ArticleParams" \o -> ArticleParams <$> o .: "article_id"

-- | 查看本期一篇稿件的全文。
viewArticleTool :: Edition -> LT.SomeTool
viewArticleTool edition =
  compiled $
    L.agentTool
      "view_article"
      "查看本期一篇稿件的全文：标题、电头、导语、主体、背景与来源。"
      (L.jsonParams (objectOf [("article_id", S.Required (stringField "稿件编号，例如 A07"))]))
      \_ (ArticleParams identifier) _ _ ->
        pure case Map.lookup identifier index of
          Nothing -> LT.errorToolResult ("没有这个稿件编号：" <> identifier)
          Just (board, a) -> textResult (articleText board a)
 where
  index = articleIndex edition

-- | 这一步单独指定了模型或思考强度时换上它们。
stepEnv :: Env -> Maybe Text -> Maybe Text -> IO Env
stepEnv env chosen thinking = do
  let thought = maybe env (\level -> env{access = env.access{thinking = parseThinking level}}) thinking
  case chosen of
    Nothing -> pure thought
    Just ref ->
      lookupModel env.access ref >>= \case
        Just model -> pure (withModel (Just (ref, model)) thought)
        Nothing -> fail ("找不到模型：" <> T.unpack ref)
