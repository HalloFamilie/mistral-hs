-- | @\/v1\/chat\/completions@
--
-- Streaming payload types are available in
-- "Mistral.V1.Chat.Completions.Stream".
module Mistral.V1.Chat.Completions
    ( -- * Main types
      CreateChatCompletion(..)
    , _CreateChatCompletion
    , ChatCompletionResponse(..)
    , Choice(..)
    , FinishReason(..)
      -- * Other types
    , Prediction(..)
      -- * Servant
    , API
    ) where

import Mistral.Prelude
import Mistral.V1.Message (Message)
import Mistral.V1.Models (Model)
import Mistral.V1.ResponseFormat (ResponseFormat)
import Mistral.V1.Tool (Tool)
import Mistral.V1.ToolChoice (ToolChoice)
import Mistral.V1.UsageInfo (UsageInfo)
import Prelude hiding (id)

-- | Predicted output content
data Prediction = Prediction
    { type_ :: Maybe Text
    , content :: Maybe Text
    } deriving stock (Generic, Show)

instance FromJSON Prediction where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON Prediction where
    toJSON = genericToJSON aesonOptions

-- | The reason the model stopped generating tokens
data FinishReason = Stop | Length | Tool_Calls | Error
    deriving stock (Generic, Show)

instance FromJSON FinishReason where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON FinishReason where
    toJSON = genericToJSON aesonOptions

-- | Request body for @\/v1\/chat\/completions@
data CreateChatCompletion = CreateChatCompletion
    { messages :: Vector Message
    , model :: Model
    , temperature :: Maybe Double
    , top_p :: Maybe Double
    , max_tokens :: Maybe Natural
    , stream :: Maybe Bool
    , stop :: Maybe (Vector Text)
    , random_seed :: Maybe Natural
    , response_format :: Maybe ResponseFormat
    , tools :: Maybe (Vector Tool)
    , tool_choice :: Maybe ToolChoice
    , presence_penalty :: Maybe Double
    , frequency_penalty :: Maybe Double
    , n :: Maybe Natural
    , prediction :: Maybe Prediction
    , parallel_tool_calls :: Maybe Bool
    , metadata :: Maybe Value
    } deriving stock (Generic, Show)

instance FromJSON CreateChatCompletion where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON CreateChatCompletion where
    toJSON = genericToJSON aesonOptions

-- | Default 'CreateChatCompletion'
_CreateChatCompletion :: Vector Message -> Model -> CreateChatCompletion
_CreateChatCompletion messages model = CreateChatCompletion
    { messages = messages
    , model = model
    , temperature = Nothing
    , top_p = Nothing
    , max_tokens = Nothing
    , stream = Nothing
    , stop = Nothing
    , random_seed = Nothing
    , response_format = Nothing
    , tools = Nothing
    , tool_choice = Nothing
    , presence_penalty = Nothing
    , frequency_penalty = Nothing
    , n = Nothing
    , prediction = Nothing
    , parallel_tool_calls = Nothing
    , metadata = Nothing
    }

-- | A chat completion choice
data Choice = Choice
    { index :: Natural
    , message :: Message
    , finish_reason :: Maybe Text
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Chat completion response body
data ChatCompletionResponse = ChatCompletionResponse
    { id :: Text
    , object :: Text
    , created :: POSIXTime
    , model :: Model
    , choices :: Vector Choice
    , usage :: UsageInfo
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Servant API
type API =
        "chat"
    :>  "completions"
    :>  ReqBody '[JSON] CreateChatCompletion
    :>  Post '[JSON] ChatCompletionResponse
