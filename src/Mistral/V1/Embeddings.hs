-- | @\/v1\/embeddings@
module Mistral.V1.Embeddings
    ( -- * Main types
      EmbeddingRequest(..)
    , _EmbeddingRequest
    , EmbeddingResponse(..)
    , EmbeddingData(..)
      -- * Other types
    , EncodingFormat(..)
    , EmbeddingDtype(..)
      -- * Servant
    , API
    ) where

import Mistral.Prelude
import Mistral.V1.Models (Model)
import Mistral.V1.UsageInfo (UsageInfo)
import Prelude hiding (id)

-- | The format to return the embeddings in
data EncodingFormat = EncodingFormat_Float | EncodingFormat_Base64
    deriving stock (Generic, Show)

encodingFormatOptions :: Options
encodingFormatOptions = aesonOptions
    { constructorTagModifier = stripPrefix "EncodingFormat_" }

instance FromJSON EncodingFormat where
    parseJSON = genericParseJSON encodingFormatOptions

instance ToJSON EncodingFormat where
    toJSON = genericToJSON encodingFormatOptions

-- | The output data type for embeddings
data EmbeddingDtype
    = Dtype_Float
    | Dtype_Int8
    | Dtype_Uint8
    | Dtype_Binary
    | Dtype_Ubinary
    deriving stock (Generic, Show)

embeddingDtypeOptions :: Options
embeddingDtypeOptions = aesonOptions
    { constructorTagModifier = stripPrefix "Dtype_" }

instance FromJSON EmbeddingDtype where
    parseJSON = genericParseJSON embeddingDtypeOptions

instance ToJSON EmbeddingDtype where
    toJSON = genericToJSON embeddingDtypeOptions

-- | Request body for @\/v1\/embeddings@
data EmbeddingRequest = EmbeddingRequest
    { model :: Model
    , input :: Vector Text
    , encoding_format :: Maybe EncodingFormat
    , output_dimension :: Maybe Natural
    , output_dtype :: Maybe EmbeddingDtype
    , metadata :: Maybe Value
    } deriving stock (Generic, Show)

instance FromJSON EmbeddingRequest where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON EmbeddingRequest where
    toJSON = genericToJSON aesonOptions

-- | Default 'EmbeddingRequest'
_EmbeddingRequest :: Model -> Vector Text -> EmbeddingRequest
_EmbeddingRequest model input_ = EmbeddingRequest
    { model = model
    , input = input_
    , encoding_format = Nothing
    , output_dimension = Nothing
    , output_dtype = Nothing
    , metadata = Nothing
    }

-- | A single embedding data point
data EmbeddingData = EmbeddingData
    { object :: Text
    , embedding :: Vector Double
    , index :: Natural
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Embedding response body
data EmbeddingResponse = EmbeddingResponse
    { id :: Text
    , object :: Text
    , data_ :: Vector EmbeddingData
    , model :: Model
    , usage :: UsageInfo
    } deriving stock (Generic, Show)

instance FromJSON EmbeddingResponse where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON EmbeddingResponse where
    toJSON = genericToJSON aesonOptions

-- | Servant API
type API =
        "embeddings"
    :>  ReqBody '[JSON] EmbeddingRequest
    :>  Post '[JSON] EmbeddingResponse
