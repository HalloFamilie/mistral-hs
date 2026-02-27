-- | @\/v1\/fine_tuning\/models@ — update, archive, unarchive fine-tuned models
module Mistral.V1.FineTuning.Models
    ( -- * Main types
      UpdateFTModelRequest(..)
      -- * Servant
    , API
    ) where

import Mistral.Prelude
import Mistral.V1.DeletionStatus (DeletionStatus)
import Mistral.V1.Models (Model, ModelCard)

-- | Request body for updating a fine-tuned model
data UpdateFTModelRequest = UpdateFTModelRequest
    { name :: Maybe Text
    , description :: Maybe Text
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Servant API — uses PATCH for update
type API =
        "fine_tuning"
    :>  "models"
    :>  (         Capture "model_id" Model
              :>  ReqBody '[JSON] UpdateFTModelRequest
              :>  Patch '[JSON] ModelCard
        :<|>      Capture "model_id" Model
              :>  "archive"
              :>  Post '[JSON] ModelCard
        :<|>      Capture "model_id" Model
              :>  "archive"
              :>  Delete '[JSON] DeletionStatus
        )
