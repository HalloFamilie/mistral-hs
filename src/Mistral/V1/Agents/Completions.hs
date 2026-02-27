-- | @\/v1\/agents\/completions@
--
-- Agent completions endpoint (Mistral-specific).
module Mistral.V1.Agents.Completions
    ( -- * Main types
      AgentsCompletionRequest(..)
    , _AgentsCompletionRequest
    , AgentsCompletionResponse(..)
    , AgentChoice(..)
      -- * Servant
    , API
    ) where

import Mistral.Prelude
import Mistral.V1.Chat.Completions (Prediction)
import Mistral.V1.Message (Message)
import Mistral.V1.ResponseFormat (ResponseFormat)
import Mistral.V1.Tool (Tool)
import Mistral.V1.ToolChoice (ToolChoice)
import Mistral.V1.UsageInfo (UsageInfo)
import Prelude hiding (id)

-- | Request body for @\/v1\/agents\/completions@
data AgentsCompletionRequest = AgentsCompletionRequest
    { messages :: Vector Message
    , agent_id :: Text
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

instance FromJSON AgentsCompletionRequest where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON AgentsCompletionRequest where
    toJSON = genericToJSON aesonOptions

-- | Default 'AgentsCompletionRequest'
_AgentsCompletionRequest :: Vector Message -> Text -> AgentsCompletionRequest
_AgentsCompletionRequest messages agent_id = AgentsCompletionRequest
    { messages = messages
    , agent_id = agent_id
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

-- | An agent completion choice
data AgentChoice = AgentChoice
    { index :: Natural
    , message :: Message
    , finish_reason :: Maybe Text
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Agent completion response body
data AgentsCompletionResponse = AgentsCompletionResponse
    { id :: Text
    , object :: Text
    , created :: POSIXTime
    , model :: Text
    , choices :: Vector AgentChoice
    , usage :: UsageInfo
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Servant API
type API =
        "agents"
    :>  "completions"
    :>  ReqBody '[JSON] AgentsCompletionRequest
    :>  Post '[JSON] AgentsCompletionResponse
