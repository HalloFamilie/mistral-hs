-- | @\/v1\/fine_tuning\/jobs@
module Mistral.V1.FineTuning.Jobs
    ( -- * Main types
      CreateFineTuningJob(..)
    , _CreateFineTuningJob
    , JobOut(..)
    , FineTuningJobID(..)
      -- * Other types
    , JobStatus(..)
    , TrainingParameters(..)
    , WandbIntegration(..)
    , JobMetadata(..)
      -- * Servant
    , API
    ) where

import Mistral.Prelude
import Mistral.V1.ListOf (ListOf)
import Mistral.V1.Models (Model)
import Prelude hiding (id)

-- | Fine-tuning job ID
newtype FineTuningJobID = FineTuningJobID{ text :: Text }
    deriving newtype (FromJSON, IsString, Show, ToHttpApiData, ToJSON)

-- | Job status (UPPERCASE in Mistral API)
data JobStatus
    = QUEUED
    | STARTED
    | VALIDATING
    | VALIDATED
    | RUNNING
    | FAILED_VALIDATION
    | FAILED
    | SUCCESS
    | CANCELLED
    | CANCELLATION_REQUESTED
    deriving stock (Generic, Show)

instance FromJSON JobStatus where
    parseJSON = genericParseJSON statusOptions

instance ToJSON JobStatus where
    toJSON = genericToJSON statusOptions

instance ToHttpApiData JobStatus where
    toUrlPiece QUEUED                 = "QUEUED"
    toUrlPiece STARTED                = "STARTED"
    toUrlPiece VALIDATING             = "VALIDATING"
    toUrlPiece VALIDATED              = "VALIDATED"
    toUrlPiece RUNNING                = "RUNNING"
    toUrlPiece FAILED_VALIDATION      = "FAILED_VALIDATION"
    toUrlPiece FAILED                 = "FAILED"
    toUrlPiece SUCCESS                = "SUCCESS"
    toUrlPiece CANCELLED              = "CANCELLED"
    toUrlPiece CANCELLATION_REQUESTED = "CANCELLATION_REQUESTED"

statusOptions :: Options
statusOptions = aesonOptions
    { constructorTagModifier = \s -> s }  -- keep UPPERCASE

-- | Training hyperparameters
data TrainingParameters = TrainingParameters
    { training_steps :: Maybe Natural
    , learning_rate :: Maybe Double
    , weight_decay :: Maybe Double
    , warmup_fraction :: Maybe Double
    , epochs :: Maybe Double
    , seq_len :: Maybe Natural
    , fim_ratio :: Maybe Double
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | W&B integration configuration
data WandbIntegration = WandbIntegration
    { project :: Text
    , name :: Maybe Text
    , run_name :: Maybe Text
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Job metadata
data JobMetadata = JobMetadata
    { expected_duration_seconds :: Maybe Natural
    , cost :: Maybe Double
    , cost_currency :: Maybe Text
    , train_tokens_per_step :: Maybe Natural
    , train_tokens :: Maybe Natural
    , data_tokens :: Maybe Natural
    , estimated_start_time :: Maybe Natural
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Request body for creating a fine-tuning job
data CreateFineTuningJob = CreateFineTuningJob
    { model :: Model
    , training_files :: Vector Text
    , validation_files :: Maybe (Vector Text)
    , hyperparameters :: TrainingParameters
    , suffix :: Maybe Text
    , integrations :: Maybe (Vector WandbIntegration)
    , auto_start :: Maybe Bool
    , job_type :: Maybe Text
    , metadata :: Maybe Value
    } deriving stock (Generic, Show)

instance FromJSON CreateFineTuningJob where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON CreateFineTuningJob where
    toJSON = genericToJSON aesonOptions

-- | Default 'CreateFineTuningJob'
_CreateFineTuningJob :: Model -> Vector Text -> TrainingParameters -> CreateFineTuningJob
_CreateFineTuningJob model training_files hyperparameters = CreateFineTuningJob
    { model = model
    , training_files = training_files
    , hyperparameters = hyperparameters
    , validation_files = Nothing
    , suffix = Nothing
    , integrations = Nothing
    , auto_start = Nothing
    , job_type = Nothing
    , metadata = Nothing
    }

-- | A fine-tuning job output
data JobOut = JobOut
    { id :: FineTuningJobID
    , auto_start :: Bool
    , model :: Model
    , status :: JobStatus
    , job_type :: Text
    , created_at :: POSIXTime
    , modified_at :: POSIXTime
    , training_files :: Vector Text
    , validation_files :: Maybe (Vector Text)
    , object :: Maybe Text
    , fine_tuned_model :: Maybe Text
    , suffix :: Maybe Text
    , integrations :: Maybe (Vector WandbIntegration)
    , trained_tokens :: Maybe Natural
    , hyperparameters :: TrainingParameters
    , metadata :: Maybe JobMetadata
    , repositories :: Maybe (Vector Value)
    } deriving stock (Generic, Show)

instance FromJSON JobOut where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON JobOut where
    toJSON = genericToJSON aesonOptions

-- | Servant API
type API =
        "fine_tuning"
    :>  "jobs"
    :>  (         ReqBody '[JSON] CreateFineTuningJob
              :>  Post '[JSON] JobOut
        :<|>      QueryParam "page" Natural
              :>  QueryParam "page_size" Natural
              :>  QueryParam "model" Model
              :>  QueryParam "status" Text
              :>  Get '[JSON] (ListOf JobOut)
        :<|>      Capture "job_id" FineTuningJobID
              :>  Get '[JSON] JobOut
        :<|>      Capture "job_id" FineTuningJobID
              :>  "cancel"
              :>  Post '[JSON] JobOut
        )
