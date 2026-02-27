-- | Content chunk types for Mistral messages
module Mistral.V1.ContentChunk
    ( -- * Types
      ContentChunk(..)
    , ImageURL(..)
    , ThinkingContent(..)
    ) where

import Data.Aeson ((.:), (.:?), (.=))
import Mistral.Prelude

import qualified Data.Aeson as Aeson

-- | Image URL with optional detail level
data ImageURL = ImageURL
    { url :: Text
    , detail :: Maybe Text
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Content inside a ThinkChunk: either a TextChunk or ReferenceChunk
data ThinkingContent
    = ThinkingText{ text :: Text }
    | ThinkingReference{ reference_ids :: Vector Natural }
    deriving stock (Generic, Show)

instance FromJSON ThinkingContent where
    parseJSON = Aeson.withObject "ThinkingContent" $ \o -> do
        ty <- o .: "type"
        case (ty :: Text) of
            "text"      -> ThinkingText <$> o .: "text"
            "reference" -> ThinkingReference <$> o .: "reference_ids"
            _           -> fail ("Unknown thinking content type: " <> show ty)

instance ToJSON ThinkingContent where
    toJSON (ThinkingText t) =
        Aeson.object ["type" .= ("text" :: Text), "text" .= t]
    toJSON (ThinkingReference ids) =
        Aeson.object ["type" .= ("reference" :: Text), "reference_ids" .= ids]

-- | A content chunk in a Mistral message.
--
-- Discriminated by the @\"type\"@ field.
data ContentChunk
    = TextChunk
        { text :: Text
        }
    | ImageURLChunk
        { image_url :: ImageURL
        }
    | DocumentURLChunk
        { document_url :: Text
        , document_name :: Maybe Text
        }
    | ReferenceChunk
        { reference_ids :: Vector Natural
        }
    | FileChunk
        { file_id :: Text
        }
    | ThinkChunk
        { thinking :: Vector ThinkingContent
        , closed :: Maybe Bool
        }
    | AudioChunk
        { input_audio :: Text
        }
    deriving stock (Generic, Show)

instance FromJSON ContentChunk where
    parseJSON = Aeson.withObject "ContentChunk" $ \o -> do
        ty <- o .: "type"
        case (ty :: Text) of
            "text" ->
                TextChunk <$> o .: "text"
            "image_url" ->
                ImageURLChunk <$> o .: "image_url"
            "document_url" ->
                DocumentURLChunk <$> o .: "document_url" <*> o .:? "document_name"
            "reference" ->
                ReferenceChunk <$> o .: "reference_ids"
            "file" ->
                FileChunk <$> o .: "file_id"
            "thinking" ->
                ThinkChunk <$> o .: "thinking" <*> o .:? "closed"
            "input_audio" ->
                AudioChunk <$> o .: "input_audio"
            _ -> fail ("Unknown content chunk type: " <> show ty)

instance ToJSON ContentChunk where
    toJSON (TextChunk t) =
        Aeson.object ["type" .= ("text" :: Text), "text" .= t]
    toJSON (ImageURLChunk u) =
        Aeson.object ["type" .= ("image_url" :: Text), "image_url" .= u]
    toJSON (DocumentURLChunk u n) =
        Aeson.object $ ["type" .= ("document_url" :: Text), "document_url" .= u]
            <> maybe [] (\x -> ["document_name" .= x]) n
    toJSON (ReferenceChunk ids) =
        Aeson.object ["type" .= ("reference" :: Text), "reference_ids" .= ids]
    toJSON (FileChunk fid) =
        Aeson.object ["type" .= ("file" :: Text), "file_id" .= fid]
    toJSON (ThinkChunk ts c) =
        Aeson.object $ ["type" .= ("thinking" :: Text), "thinking" .= ts]
            <> maybe [] (\x -> ["closed" .= x]) c
    toJSON (AudioChunk a) =
        Aeson.object ["type" .= ("input_audio" :: Text), "input_audio" .= a]
