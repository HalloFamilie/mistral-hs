-- | @\/v1\/batch\/jobs@
module Mistral.V1.Batch.Jobs
    ( -- * Main types
      BatchJobIn(..)
    , _BatchJobIn
    , BatchJobOut(..)
    , BatchJobID(..)
      -- * Other types
    , BatchJobStatus(..)
    , BatchError(..)
    , ApiEndpoint(..)
      -- * Servant
    , API
    ) where

import Mistral.Prelude
import Mistral.V1.ListOf (ListOf)
import Mistral.V1.Models (Model)
import Prelude hiding (id)

-- | Batch job ID
newtype BatchJobID = BatchJobID{ text :: Text }
    deriving newtype (FromJSON, IsString, Show, ToHttpApiData, ToJSON)

-- | Batch job status (UPPERCASE)
data BatchJobStatus
    = Batch_QUEUED
    | Batch_RUNNING
    | Batch_SUCCESS
    | Batch_FAILED
    | Batch_TIMEOUT_EXCEEDED
    | Batch_CANCELLATION_REQUESTED
    | Batch_CANCELLED
    deriving stock (Generic, Show)

batchStatusOptions :: Options
batchStatusOptions = aesonOptions
    { constructorTagModifier = stripPrefix "Batch_" }

instance FromJSON BatchJobStatus where
    parseJSON = genericParseJSON batchStatusOptions

instance ToJSON BatchJobStatus where
    toJSON = genericToJSON batchStatusOptions

-- | API endpoint for batch processing
data ApiEndpoint
    = Endpoint_ChatCompletions
    | Endpoint_Embeddings
    | Endpoint_FIMCompletions
    | Endpoint_Moderations
    | Endpoint_ChatModerations
    | Endpoint_OCR
    | Endpoint_Classifications
    | Endpoint_ChatClassifications
    deriving stock (Generic, Show)

instance FromJSON ApiEndpoint where
    parseJSON (String "/v1/chat/completions")      = pure Endpoint_ChatCompletions
    parseJSON (String "/v1/embeddings")             = pure Endpoint_Embeddings
    parseJSON (String "/v1/fim/completions")        = pure Endpoint_FIMCompletions
    parseJSON (String "/v1/moderations")            = pure Endpoint_Moderations
    parseJSON (String "/v1/chat/moderations")       = pure Endpoint_ChatModerations
    parseJSON (String "/v1/ocr")                    = pure Endpoint_OCR
    parseJSON (String "/v1/classifications")        = pure Endpoint_Classifications
    parseJSON (String "/v1/chat/classifications")   = pure Endpoint_ChatClassifications
    parseJSON other = fail ("Unknown API endpoint: " <> show other)

instance ToJSON ApiEndpoint where
    toJSON Endpoint_ChatCompletions    = "/v1/chat/completions"
    toJSON Endpoint_Embeddings         = "/v1/embeddings"
    toJSON Endpoint_FIMCompletions     = "/v1/fim/completions"
    toJSON Endpoint_Moderations        = "/v1/moderations"
    toJSON Endpoint_ChatModerations    = "/v1/chat/moderations"
    toJSON Endpoint_OCR                = "/v1/ocr"
    toJSON Endpoint_Classifications    = "/v1/classifications"
    toJSON Endpoint_ChatClassifications = "/v1/chat/classifications"

-- | A batch error
data BatchError = BatchError
    { message :: Text
    , count :: Maybe Natural
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Request body for creating a batch job
data BatchJobIn = BatchJobIn
    { input_files :: Maybe (Vector Text)
    , endpoint :: ApiEndpoint
    , model :: Maybe Model
    , agent_id :: Maybe Text
    , metadata :: Maybe Value
    , timeout_hours :: Maybe Natural
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Default 'BatchJobIn'
_BatchJobIn :: ApiEndpoint -> BatchJobIn
_BatchJobIn endpoint = BatchJobIn
    { endpoint = endpoint
    , input_files = Nothing
    , model = Nothing
    , agent_id = Nothing
    , metadata = Nothing
    , timeout_hours = Nothing
    }

-- | A batch job output
data BatchJobOut = BatchJobOut
    { id :: BatchJobID
    , object :: Maybe Text
    , input_files :: Vector Text
    , metadata :: Maybe Value
    , endpoint :: ApiEndpoint
    , model :: Maybe Model
    , agent_id :: Maybe Text
    , output_file :: Maybe Text
    , error_file :: Maybe Text
    , errors :: Vector BatchError
    , status :: BatchJobStatus
    , created_at :: POSIXTime
    , total_requests :: Natural
    , completed_requests :: Natural
    , succeeded_requests :: Natural
    , failed_requests :: Natural
    , started_at :: Maybe POSIXTime
    , completed_at :: Maybe POSIXTime
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Servant API
type API =
        "batch"
    :>  "jobs"
    :>  (         ReqBody '[JSON] BatchJobIn
              :>  Post '[JSON] BatchJobOut
        :<|>      QueryParam "page" Natural
              :>  QueryParam "page_size" Natural
              :>  QueryParam "model" Model
              :>  QueryParam "metadata" Text
              :>  QueryParam "status" Text
              :>  Get '[JSON] (ListOf BatchJobOut)
        :<|>      Capture "job_id" BatchJobID
              :>  Get '[JSON] BatchJobOut
        :<|>      Capture "job_id" BatchJobID
              :>  "cancel"
              :>  Post '[JSON] BatchJobOut
        )
