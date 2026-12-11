{- | 模型接入：在白泽里登记本机反代这个提供商，再用 luwu-baize 把它接到陆吾。

反代讲 OpenAI 的 Chat Completions 协议，不在白泽的内置目录里，所以这里自己构造提供商与模型：
白泽负责认证、请求与流式解码，陆吾拿到的是 'StreamFn'。
-}
module Aya.Llm (
  LlmConfig (..),
  Llm (..),
  newLlm,
  lookupModel,
) where

import Aya.Json (fieldOptions)
import Baize.AI qualified as B
import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.ModelSchema (Modality (..), zeroCost)
import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Text (Text)
import GHC.Generics (Generic)
import Luwu.Agent.Config (StreamFn)
import Luwu.Ai.Model qualified as LM
import Luwu.Ai.Options qualified as LO
import Luwu.Baize (streamWithBaize, toLuwuModel)

-- | 模型的配置。主模型之外可以给一个备用模型，主模型输出不合格时改用它。
data LlmConfig = LlmConfig
  { baseUrl :: Text
  -- ^ OpenAI 兼容服务的地址，含 @/v1@。
  , providerId :: Text
  -- ^ 在白泽里登记的提供商标识。
  , apiKeyEnv :: Maybe Text
  -- ^ 读取接口密钥的环境变量；不设置时不带密钥。
  , primaryModel :: Text
  , fallbackModel :: Maybe Text
  , contextWindow :: Int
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
  }

-- | 在一个新的白泽模型集合里登记反代提供商及配置里的模型。
newLlm :: LlmConfig -> IO Llm
newLlm config = do
  models <- B.createModels B.defaultCreateModelsOptions
  let auth = case config.apiKeyEnv of
        Nothing -> placeholderKeyAuth
        Just variable -> B.envApiKeyAuth "反代接口密钥" [variable]
      chat = B.ChatByApi [B.someChatApi openAICompletionsApi] Map.empty
      identifiers = config.primaryModel : maybeToList config.fallbackModel
  provider <-
    B.createProvider
      (B.createProviderOptions config.providerId (B.ApiKeyOnly auth) chat)
        { B.cpName = Just "本机反代"
        , B.cpBaseUrl = Just config.baseUrl
        , B.cpModels = [B.AnyChat (B.SomeModel (chatModel config identifier)) | identifier <- identifiers]
        }
  B.setProvider models provider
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
  pure Llm{config, models, streamFn}

{- | 不需要密钥的反代。白泽的 'B.keylessAuth' 解析出的认证不带密钥，而 OpenAI 补全适配器
（照搬上游 SDK 的规则）没有密钥就拒绝发请求，所以这里给一个固定的占位密钥。
-}
placeholderKeyAuth :: B.ApiKeyAuth
placeholderKeyAuth =
  (B.keylessAuth "本机反代")
    { B.apiKeyResolve = \_ ->
        pure (Just (B.AuthResult B.emptyModelAuth{B.authApiKey = Just "aya-local"} Nothing (Just "aya 占位密钥")))
    }

-- | 一个反代上的聊天模型。
chatModel :: LlmConfig -> Text -> B.Model 'B.OpenAICompletions
chatModel config identifier =
  B.KnownModel
    B.WOpenAICompletions
    Nothing
    B.ModelFields
      { B.mfId = identifier
      , B.mfName = identifier
      , B.mfProvider = config.providerId
      , B.mfBaseUrl = config.baseUrl
      , B.mfInput = [TextModality]
      , B.mfInputLimits = Nothing
      , B.mfCost = zeroCost
      , B.mfHeaders = []
      , B.mfRank = Nothing
      , B.mfLabel = Nothing
      , B.mfReasoning = False
      , B.mfThinkingLevelMap = Nothing
      , B.mfPromptCache = Nothing
      , B.mfContextWindow = config.contextWindow
      , B.mfMaxTokens = config.maxTokens
      , B.mfSamplingParams = Nothing
      , B.mfSamplingParamsByThinkingLevel = Nothing
      }

-- | 从白泽集合里取出模型，投影成陆吾的模型。
lookupModel :: Llm -> Text -> IO (Maybe LM.Model)
lookupModel llm identifier = fmap toLuwuModel <$> B.getModel llm.models llm.config.providerId identifier
