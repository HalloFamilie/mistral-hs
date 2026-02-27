-- | @\/v1\/fim\/completions@
--
-- Fill-in-the-middle completion endpoint (Mistral-specific).
module Mistral.V1.FIM.Completions
    ( -- * Main types
      FIMCompletionRequest(..)
    , _FIMCompletionRequest
    , FIMCompletionResponse(..)
    , FIMChoice(..)
      -- * Servant
    , API
    ) where

import Mistral.Prelude
import Mistral.V1.Models (Model)
import Mistral.V1.UsageInfo (UsageInfo)
import Prelude hiding (id)

-- | Request body for @\/v1\/fim\/completions@
data FIMCompletionRequest = FIMCompletionRequest
    { model :: Model
    , prompt :: Text
    , suffix :: Maybe Text
    , temperature :: Maybe Double
    , top_p :: Maybe Double
    , max_tokens :: Maybe Natural
    , stream :: Maybe Bool
    , stop :: Maybe (Vector Text)
    , random_seed :: Maybe Natural
    , min_tokens :: Maybe Natural
    , metadata :: Maybe Value
    } deriving stock (Generic, Show)

instance FromJSON FIMCompletionRequest where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON FIMCompletionRequest where
    toJSON = genericToJSON aesonOptions

-- | Default 'FIMCompletionRequest'
_FIMCompletionRequest :: Model -> Text -> FIMCompletionRequest
_FIMCompletionRequest model prompt = FIMCompletionRequest
    { model = model
    , prompt = prompt
    , suffix = Nothing
    , temperature = Nothing
    , top_p = Nothing
    , max_tokens = Nothing
    , stream = Nothing
    , stop = Nothing
    , random_seed = Nothing
    , min_tokens = Nothing
    , metadata = Nothing
    }

-- | A FIM completion choice
data FIMChoice = FIMChoice
    { index :: Natural
    , message :: Value
    , finish_reason :: Maybe Text
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | FIM completion response body
data FIMCompletionResponse = FIMCompletionResponse
    { id :: Text
    , object :: Text
    , created :: POSIXTime
    , model :: Model
    , choices :: Vector FIMChoice
    , usage :: UsageInfo
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Servant API
type API =
        "fim"
    :>  "completions"
    :>  ReqBody '[JSON] FIMCompletionRequest
    :>  Post '[JSON] FIMCompletionResponse
