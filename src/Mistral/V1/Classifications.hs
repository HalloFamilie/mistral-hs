-- | @\/v1\/classifications@ and @\/v1\/chat\/classifications@
module Mistral.V1.Classifications
    ( -- * Main types
      ClassificationRequest(..)
    , ChatClassificationRequest(..)
    , ClassificationResponse(..)
      -- * Other types
    , InstructRequest(..)
      -- * Servant
    , API
    ) where

import Mistral.Prelude
import Mistral.V1.Message (Message)
import Mistral.V1.Models (Model)
import Prelude hiding (id)

-- | Request body for @\/v1\/classifications@ (text input)
--
-- Both @model@ and @input@ are required per the API spec.
data ClassificationRequest = ClassificationRequest
    { model :: Model
    , input :: Vector Text
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | A conversation for chat classification (wraps @messages@)
newtype InstructRequest = InstructRequest
    { messages :: Vector Message
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Request body for @\/v1\/chat\/classifications@ (chat input)
--
-- The field is @input@ (not @messages@) per the API spec.
-- @input@ is an 'InstructRequest' (object with @messages@ field).
data ChatClassificationRequest = ChatClassificationRequest
    { model :: Model
    , input :: InstructRequest
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Classification response body
data ClassificationResponse = ClassificationResponse
    { id :: Text
    , model :: Model
    , results :: Vector (Map Text Value)
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Servant API
type API =
    (     "classifications"
      :>  ReqBody '[JSON] ClassificationRequest
      :>  Post '[JSON] ClassificationResponse
    :<|>  "chat"
      :>  "classifications"
      :>  ReqBody '[JSON] ChatClassificationRequest
      :>  Post '[JSON] ClassificationResponse
    )
