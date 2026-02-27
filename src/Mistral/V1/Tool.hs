-- | The @Tool@ type
module Mistral.V1.Tool
    ( -- * Types
      Tool(..)
    , Function(..)
    ) where

import Mistral.Prelude

-- | A function tool definition
data Function = Function
    { name :: Text
    , description :: Maybe Text
    , parameters :: Maybe Value
    , strict :: Maybe Bool
    } deriving stock (Generic, Show)

instance FromJSON Function where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON Function where
    toJSON = genericToJSON aesonOptions

-- | A tool the model may call
data Tool = Tool_Function{ function :: Function }
    deriving stock (Generic, Show)

toolOptions :: Options
toolOptions = aesonOptions
    { sumEncoding =
        TaggedObject{ tagFieldName = "type", contentsFieldName = "" }

    , tagSingleConstructors = True

    , constructorTagModifier = stripPrefix "Tool_"
    }

instance FromJSON Tool where
    parseJSON = genericParseJSON toolOptions

instance ToJSON Tool where
    toJSON = genericToJSON toolOptions
