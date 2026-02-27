-- | Streaming payload types for @\/v1\/chat\/completions@.
module Mistral.V1.Chat.Completions.Stream
    ( -- * Types
      CompletionChunk(..)
    , ChunkChoice(..)
    , DeltaMessage(..)
    ) where

import Mistral.Prelude
import Mistral.V1.Models (Model)
import Mistral.V1.ToolCall (ToolCall)
import Mistral.V1.UsageInfo (UsageInfo)
import Prelude hiding (id)

-- | Delta message content for streaming
data DeltaMessage = DeltaMessage
    { role :: Maybe Text
    , content :: Maybe Text
    , tool_calls :: Maybe (Vector ToolCall)
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | A streaming choice chunk
data ChunkChoice = ChunkChoice
    { index :: Natural
    , delta :: DeltaMessage
    , finish_reason :: Maybe Text
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Chat completion chunk (streaming response)
data CompletionChunk = CompletionChunk
    { id :: Text
    , object :: Maybe Text
    , created :: Maybe POSIXTime
    , model :: Model
    , choices :: Vector ChunkChoice
    , usage :: Maybe UsageInfo
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)
