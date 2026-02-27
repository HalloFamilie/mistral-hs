-- | The @ResponseFormat@ type
module Mistral.V1.ResponseFormat
    ( -- * Types
      ResponseFormat(..)
    , JsonSchema(..)
    ) where

import Mistral.Prelude

-- | An object specifying the format that the model must output
data ResponseFormat
    = ResponseFormat_Text
    | JSON_Object
    | JSON_Schema{ json_schema :: JsonSchema }
    deriving stock (Generic, Show)

responseFormatOptions :: Options
responseFormatOptions = aesonOptions
    { sumEncoding =
        TaggedObject{ tagFieldName = "type", contentsFieldName = "" }

    , tagSingleConstructors = True

    , constructorTagModifier = stripPrefix "ResponseFormat_"
    }

instance FromJSON ResponseFormat where
    parseJSON = genericParseJSON responseFormatOptions

instance ToJSON ResponseFormat where
    toJSON = genericToJSON responseFormatOptions

-- | JSON schema specification for structured output
data JsonSchema = JsonSchema
    { name :: Text
    , description :: Maybe Text
    , schema :: Maybe Value
    , strict :: Maybe Bool
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)
