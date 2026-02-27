-- | The @ToolCall@ type
module Mistral.V1.ToolCall
    ( -- * Types
      ToolCall(..)
    , FunctionCall(..)
    ) where

import Mistral.Prelude

-- | A called function
data FunctionCall = FunctionCall
    { name :: Text
    , arguments :: Value
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | A tool call from the model
data ToolCall = ToolCall_Function
    { id :: Text
    , function :: FunctionCall
    , index :: Maybe Natural
    } deriving stock (Generic, Show)

toolCallOptions :: Options
toolCallOptions = aesonOptions
    { sumEncoding =
        TaggedObject{ tagFieldName = "type", contentsFieldName = "" }

    , tagSingleConstructors = True

    , constructorTagModifier = stripPrefix "ToolCall_"
    }

instance FromJSON ToolCall where
    parseJSON = genericParseJSON toolCallOptions

instance ToJSON ToolCall where
    toJSON = genericToJSON toolCallOptions
