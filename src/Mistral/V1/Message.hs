-- | The @Message@ type for Mistral conversations
module Mistral.V1.Message
    ( -- * Types
      Message(..)
    , MessageContent(..)
    , messageToContent
    ) where

import Data.Aeson ((.:), (.:?), (.=))
import Mistral.Prelude
import Mistral.V1.ContentChunk (ContentChunk)
import Mistral.V1.ToolCall (ToolCall)

import qualified Data.Aeson as Aeson

-- | Flexible message content: Mistral content fields can be
-- @string | null | [ContentChunk]@
data MessageContent
    = PlainText Text
    | Chunks (Vector ContentChunk)
    deriving stock (Generic, Show)

instance IsString MessageContent where
    fromString = PlainText . fromString

instance FromJSON MessageContent where
    parseJSON (String t)  = pure (PlainText t)
    parseJSON Null         = pure (PlainText "")
    parseJSON v@(Array _) = Chunks <$> parseJSON v
    parseJSON _           = fail "Expected string, array, or null for MessageContent"

instance ToJSON MessageContent where
    toJSON (PlainText t) = toJSON t
    toJSON (Chunks cs)   = toJSON cs

-- | A message in a Mistral conversation.
--
-- Discriminated by the @\"role\"@ field.
data Message
    = System
        { content :: MessageContent
        }
    | User
        { content :: MessageContent
        }
    | Assistant
        { assistant_content :: Maybe MessageContent
        , tool_calls :: Maybe (Vector ToolCall)
        , prefix :: Maybe Bool
        }
    | Tool
        { content :: MessageContent
        , tool_call_id :: Maybe Text
        , name :: Maybe Text
        }
    deriving stock (Generic, Show)

instance FromJSON Message where
    parseJSON = Aeson.withObject "Message" $ \o -> do
        role <- o .: "role"
        case (role :: Text) of
            "system" ->
                System <$> o .: "content"
            "user" ->
                User <$> o .: "content"
            "assistant" ->
                Assistant
                    <$> o .:? "content"
                    <*> o .:? "tool_calls"
                    <*> o .:? "prefix"
            "tool" ->
                Tool
                    <$> o .: "content"
                    <*> o .:? "tool_call_id"
                    <*> o .:? "name"
            _ -> fail ("Unknown message role: " <> show role)

instance ToJSON Message where
    toJSON (System c) = Aeson.object
        [ "role" .= ("system" :: Text)
        , "content" .= c
        ]
    toJSON (User c) = Aeson.object
        [ "role" .= ("user" :: Text)
        , "content" .= c
        ]
    toJSON (Assistant c tc p) = Aeson.object $
        [ "role" .= ("assistant" :: Text) ]
        <> maybe [] (\x -> ["content" .= x]) c
        <> maybe [] (\x -> ["tool_calls" .= x]) tc
        <> maybe [] (\x -> ["prefix" .= x]) p
    toJSON (Tool c tcid n) = Aeson.object $
        [ "role" .= ("tool" :: Text)
        , "content" .= c
        ]
        <> maybe [] (\x -> ["tool_call_id" .= x]) tcid
        <> maybe [] (\x -> ["name" .= x]) n

-- | Extract the message body from a 'Message', defaulting to @mempty@ for
-- 'Assistant' with missing content
messageToContent :: Message -> MessageContent
messageToContent (System c)                        = c
messageToContent (User c)                          = c
messageToContent (Assistant (Just c) _ _)          = c
messageToContent (Assistant Nothing _ _)           = PlainText ""
messageToContent (Tool c _ _)                      = c
