-- | @\/v1\/models@
module Mistral.V1.Models
    ( -- * Main types
      Model(..)
    , ModelCard(..)
    , BaseModelCard(..)
    , FTModelCard(..)
    , ModelCapabilities(..)
      -- * Servant
    , API
    ) where

import Data.Aeson ((.:?), (.=))
import Mistral.Prelude
import Mistral.V1.DeletionStatus (DeletionStatus)
import Mistral.V1.ListOf (ListOf)

import qualified Data.Aeson as Aeson

-- | Model identifier
newtype Model = Model{ text :: Text }
    deriving newtype (FromJSON, IsString, Show, ToHttpApiData, ToJSON)

-- | Model capabilities
data ModelCapabilities = ModelCapabilities
    { completion_chat :: Maybe Bool
    , function_calling :: Maybe Bool
    , completion_fim :: Maybe Bool
    , fine_tuning :: Maybe Bool
    , vision :: Maybe Bool
    , ocr :: Maybe Bool
    , classification :: Maybe Bool
    , moderation :: Maybe Bool
    , audio :: Maybe Bool
    , audio_transcription :: Maybe Bool
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | A base model card
data BaseModelCard = BaseModelCard
    { id :: Model
    , object :: Maybe Text
    , created :: Maybe POSIXTime
    , owned_by :: Maybe Text
    , capabilities :: ModelCapabilities
    , name :: Maybe Text
    , description :: Maybe Text
    , max_context_length :: Maybe Natural
    , aliases :: Maybe (Vector Text)
    , deprecation :: Maybe Text
    , default_model_temperature :: Maybe Double
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | A fine-tuned model card (extends base with job, root, archived)
data FTModelCard = FTModelCard
    { id :: Model
    , object :: Maybe Text
    , created :: Maybe POSIXTime
    , owned_by :: Maybe Text
    , capabilities :: ModelCapabilities
    , name :: Maybe Text
    , description :: Maybe Text
    , max_context_length :: Maybe Natural
    , aliases :: Maybe (Vector Text)
    , deprecation :: Maybe Text
    , default_model_temperature :: Maybe Double
    , job :: Text
    , root :: Text
    , archived :: Maybe Bool
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | A model card, discriminated by the @\"type\"@ field.
--
-- @\"base\"@ maps to 'Base', @\"fine-tuned\"@ maps to 'FineTuned'.
data ModelCard
    = Base BaseModelCard
    | FineTuned FTModelCard
    deriving stock (Generic, Show)

instance FromJSON ModelCard where
    parseJSON = Aeson.withObject "ModelCard" $ \o -> do
        ty <- o .:? "type"
        case (ty :: Maybe Text) of
            Just "fine-tuned" -> FineTuned <$> parseJSON (Aeson.Object o)
            _                 -> Base <$> parseJSON (Aeson.Object o)

instance ToJSON ModelCard where
    toJSON (Base card) = addType "base" (toJSON card)
    toJSON (FineTuned card) = addType "fine-tuned" (toJSON card)

addType :: Text -> Value -> Value
addType ty (Object o) = case Aeson.object ["type" .= ty] of
    Object km -> Object (o <> km)
    _         -> Object o
addType _ v = v

-- | Servant API
type API =
        "models"
    :>  (         Get '[JSON] (ListOf ModelCard)
        :<|>      Capture "model_id" Model
              :>  Get '[JSON] ModelCard
        :<|>      Capture "model_id" Model
              :>  Delete '[JSON] DeletionStatus
        )
