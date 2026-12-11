{- | 模型接入：白泽的内置提供商，加上配置里的 OpenAI 兼容反代，再用 luwu-baize 接到陆吾。

模型用“提供商:模型”指明，例如 @google:gemini-4-hydrogen@、@local-proxy:gpt-5.6-luna@。
内置提供商（Google、Anthropic、OpenAI 等）的模型取自白泽编译时嵌入的目录，认证按白泽的规则
从环境变量读取，例如 Google 读 @GEMINI_API_KEY@。反代不在目录里，这里自己构造提供商与模型。
-}
module Aya.Llm (
  LlmConfig (..),
  ProxyConfig (..),
  Llm (..),
  newLlm,
  lookupModel,
  modelRefs,
) where

import Aya.Json (fieldOptions)
import Baize.AI qualified as B
import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.ModelSchema (Modality (..), ModelThinkingLevel (..), ThinkingLevel (..), zeroCost)
import Data.Aeson (FromJSON (..), Options (..), ToJSON (..), Value (..), genericParseJSON, genericToJSON, object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Luwu.Agent.Config (StreamFn)
import Luwu.Ai.Model qualified as LM
import Luwu.Ai.Options qualified as LO
import Luwu.Baize (streamWithBaize, toLuwuModel)

-- | 一个 OpenAI 兼容的反代：地址、密钥所在的环境变量（不设置时用占位密钥）与它提供的模型。
data ProxyConfig = ProxyConfig
  { proxyId :: Text
  -- ^ JSON 键为 @id@。
  , baseUrl :: Text
  -- ^ 含 @/v1@。
  , apiKeyEnv :: Maybe Text
  , models :: [ProxyModel]
  , contextWindow :: Int
  }
  deriving stock (Show, Generic)

{- | 反代上的一个模型。配置里可以只写模型编号，也可以写成 @{"id": …, "reasoning": true}@：
支持推理的模型会按思考强度发送 @reasoning_effort@，包括 @xhigh@。
-}
data ProxyModel = ProxyModel
  { modelId :: Text
  , reasoning :: Bool
  }
  deriving stock (Show)

instance FromJSON ProxyModel where
  parseJSON (String identifier) = pure (ProxyModel identifier False)
  parseJSON value = withObject "ProxyModel" (\o -> ProxyModel <$> o .: "id" <*> o .:? "reasoning" .!= False) value

instance ToJSON ProxyModel where
  toJSON m = object ["id" .= m.modelId, "reasoning" .= m.reasoning]

proxyOptions :: Options
proxyOptions = fieldOptions{fieldLabelModifier = \field -> if field == "proxyId" then "id" else field}

instance FromJSON ProxyConfig where
  parseJSON = genericParseJSON proxyOptions

instance ToJSON ProxyConfig where
  toJSON = genericToJSON proxyOptions

-- | 模型的配置。主模型之外可以给一个备用模型，主模型输出不合格时改用它。
data LlmConfig = LlmConfig
  { proxies :: [ProxyConfig]
  , primaryModel :: Text
  -- ^ “提供商:模型”。
  , fallbackModel :: Maybe Text
  , thinkingLevel :: Maybe Text
  -- ^ 推理模型的思考强度：minimal、low、medium、high 等；不设置时不思考。
  , maxTokens :: Int
  -- ^ 每次回复的输出上限。
  , timeoutMs :: Int
  -- ^ 单次 HTTP 请求的超时。
  , maxRetries :: Int
  }
  deriving stock (Show, Generic)

instance FromJSON LlmConfig where
  parseJSON = genericParseJSON fieldOptions

instance ToJSON LlmConfig where
  toJSON = genericToJSON fieldOptions

-- | 准备好的模型接入。
data Llm = Llm
  { config :: LlmConfig
  , models :: B.Models
  , streamFn :: StreamFn
  , thinking :: LM.ThinkingLevel
  }

-- | 白泽的全部内置提供商，再登记配置里的反代。
newLlm :: LlmConfig -> IO Llm
newLlm config = do
  models <- B.builtinModels B.defaultCreateModelsOptions
  mapM_ (\proxy -> B.setProvider models =<< proxyProvider proxy) config.proxies
  -- 陆吾的 Agent 不暴露输出上限、超时与重试的设置，在流函数这一层补上。
  let streamFn model context options =
        streamWithBaize
          models
          model
          context
          options
            { LO.maxTokens = Just config.maxTokens
            , LO.timeoutMs = Just config.timeoutMs
            , LO.maxRetries = Just config.maxRetries
            }
  pure Llm{config, models, streamFn, thinking = maybe LM.Off parseThinking config.thinkingLevel}

parseThinking :: Text -> LM.ThinkingLevel
parseThinking = \case
  "minimal" -> LM.Minimal
  "low" -> LM.Low
  "medium" -> LM.Medium
  "high" -> LM.High
  "xhigh" -> LM.XHigh
  "max" -> LM.Max
  _ -> LM.Off

proxyProvider :: ProxyConfig -> IO B.Provider
proxyProvider proxy =
  B.createProvider
    (B.createProviderOptions proxy.proxyId (B.ApiKeyOnly auth) (B.ChatByApi [B.someChatApi openAICompletionsApi] Map.empty))
      { B.cpName = Just proxy.proxyId
      , B.cpBaseUrl = Just proxy.baseUrl
      , B.cpModels = [B.AnyChat (B.SomeModel (chatModel proxy m)) | m <- proxy.models]
      }
 where
  auth = case proxy.apiKeyEnv of
    Nothing -> placeholderKeyAuth
    Just variable -> B.envApiKeyAuth (proxy.proxyId <> " 接口密钥") [variable]

{- | 不需要密钥的反代。白泽的 'B.keylessAuth' 解析出的认证不带密钥，而 OpenAI 补全适配器
（照搬上游 SDK 的规则）没有密钥就拒绝发请求，所以这里给一个固定的占位密钥。
-}
placeholderKeyAuth :: B.ApiKeyAuth
placeholderKeyAuth =
  (B.keylessAuth "本机反代")
    { B.apiKeyResolve = \_ ->
        pure (Just (B.AuthResult B.emptyModelAuth{B.authApiKey = Just "aya-local"} Nothing (Just "aya 占位密钥")))
    }

-- | 反代上的一个聊天模型。
chatModel :: ProxyConfig -> ProxyModel -> B.Model 'B.OpenAICompletions
chatModel proxy ProxyModel{modelId = identifier, reasoning} =
  B.KnownModel
    B.WOpenAICompletions
    Nothing
    B.ModelFields
      { B.mfId = identifier
      , B.mfName = identifier
      , B.mfProvider = proxy.proxyId
      , B.mfBaseUrl = proxy.baseUrl
      , B.mfInput = [TextModality]
      , B.mfInputLimits = Nothing
      , B.mfCost = zeroCost
      , B.mfHeaders = []
      , B.mfRank = Nothing
      , B.mfLabel = Nothing
      , B.mfReasoning = reasoning
      , -- xhigh 只有在映射表里给出字符串时才算支持；其余等级用 OpenAI 的默认写法。
        B.mfThinkingLevelMap = if reasoning then Just (Map.fromList [(MTLLevel TLXhigh, Just "xhigh")]) else Nothing
      , B.mfPromptCache = Nothing
      , B.mfContextWindow = proxy.contextWindow
      , B.mfMaxTokens = 32000
      , B.mfSamplingParams = Nothing
      , B.mfSamplingParamsByThinkingLevel = Nothing
      }

-- | 按“提供商:模型”从白泽集合里取出模型，投影成陆吾的模型。模型编号里可以有斜杠，提供商里不能有冒号。
lookupModel :: Llm -> Text -> IO (Maybe LM.Model)
lookupModel llm ref = case T.breakOn ":" ref of
  (provider, rest) | not (T.null rest) -> fmap toLuwuModel <$> B.getModel llm.models provider (T.drop 1 rest)
  _ -> pure Nothing

-- | 配置里提到的全部模型。
modelRefs :: LlmConfig -> [Text]
modelRefs config = config.primaryModel : maybeToList config.fallbackModel
