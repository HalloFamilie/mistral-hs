-- | @\/v1\/moderations@ and @\/v1\/chat\/moderations@
module Mistral.V1.Moderations
    ( -- * Main types
      ModerationRequest(..)
    , ChatModerationRequest(..)
    , ModerationResponse(..)
    , ModerationObject(..)
      -- * Servant
    , API
    ) where

import Mistral.Prelude
import Mistral.V1.Message (Message)
import Mistral.V1.Models (Model)
import Prelude hiding (id)

-- | Request body for @\/v1\/moderations@ (text input)
--
-- Both @model@ and @input@ are required per the API spec.
data ModerationRequest = ModerationRequest
    { model :: Model
    , input :: Vector Text
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Request body for @\/v1\/chat\/moderations@ (chat input)
--
-- The field is @input@ (not @messages@) per the API spec.
-- @input@ is an array of messages (single conversation).
data ChatModerationRequest = ChatModerationRequest
    { model :: Model
    , input :: Vector Message
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | A moderation result
data ModerationObject = ModerationObject
    { categories :: Map Text Bool
    , category_scores :: Map Text Double
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Moderation response body
data ModerationResponse = ModerationResponse
    { id :: Text
    , model :: Model
    , results :: Vector ModerationObject
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Servant API
type API =
    (     "moderations"
      :>  ReqBody '[JSON] ModerationRequest
      :>  Post '[JSON] ModerationResponse
    :<|>  "chat"
      :>  "moderations"
      :>  ReqBody '[JSON] ChatModerationRequest
      :>  Post '[JSON] ModerationResponse
    )
