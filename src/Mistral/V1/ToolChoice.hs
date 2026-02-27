-- | The @ToolChoice@ type
module Mistral.V1.ToolChoice
    ( -- * Types
      ToolChoice(..)
    , FunctionName(..)
    ) where

import Data.Aeson ((.:), (.=))
import Mistral.Prelude

import qualified Data.Aeson as Aeson

-- | A specific function to call
newtype FunctionName = FunctionName{ name :: Text }
    deriving stock (Generic, Show)
    deriving anyclass (FromJSON, ToJSON)

-- | Controls which (if any) tool is called by the model.
--
-- Mistral supports @\"auto\"@, @\"none\"@, @\"any\"@, and @\"required\"@
-- as string values, plus a specific tool choice object.
data ToolChoice
    = ToolChoiceAuto
    | ToolChoiceNone
    | ToolChoiceAny
    | ToolChoiceRequired
    | ToolChoiceFunction FunctionName
    deriving stock (Generic, Show)

instance FromJSON ToolChoice where
    parseJSON (String "auto")     = pure ToolChoiceAuto
    parseJSON (String "none")     = pure ToolChoiceNone
    parseJSON (String "any")      = pure ToolChoiceAny
    parseJSON (String "required") = pure ToolChoiceRequired
    parseJSON v = flip (Aeson.withObject "ToolChoice") v $ \o ->
        ToolChoiceFunction <$> o .: "function"

instance ToJSON ToolChoice where
    toJSON ToolChoiceAuto     = "auto"
    toJSON ToolChoiceNone     = "none"
    toJSON ToolChoiceAny      = "any"
    toJSON ToolChoiceRequired = "required"
    toJSON (ToolChoiceFunction fn) =
        Aeson.object ["type" .= ("function" :: Text), "function" .= fn]
