-- | @\/v1\/audio\/transcriptions@
module Mistral.V1.Audio.Transcriptions
    ( -- * Main types
      TranscriptionRequest(..)
    , _TranscriptionRequest
    , TranscriptionResponse(..)
      -- * Other types
    , TranscriptionSegment(..)
    , TimestampGranularity(..)
      -- * Servant
    , API
    ) where

import Mistral.Prelude
import Mistral.V1.Models (Model)
import Mistral.V1.UsageInfo (UsageInfo)

import qualified Data.Text as Text

-- | Timestamp granularity for transcription
data TimestampGranularity = Segment | Word
    deriving stock (Generic, Show)

instance FromJSON TimestampGranularity where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON TimestampGranularity where
    toJSON = genericToJSON aesonOptions

-- | Request body for @\/v1\/audio\/transcriptions@
data TranscriptionRequest = TranscriptionRequest
    { model :: Model
    , file :: Maybe FilePath
    , file_url :: Maybe Text
    , file_id :: Maybe Text
    , language :: Maybe Text
    , temperature :: Maybe Double
    , diarize :: Maybe Bool
    , timestamp_granularities :: Maybe (Vector TimestampGranularity)
    } deriving stock (Generic, Show)

-- | Default 'TranscriptionRequest'
_TranscriptionRequest :: Model -> TranscriptionRequest
_TranscriptionRequest model = TranscriptionRequest
    { model = model
    , file = Nothing
    , file_url = Nothing
    , file_id = Nothing
    , language = Nothing
    , temperature = Nothing
    , diarize = Nothing
    , timestamp_granularities = Nothing
    }

instance ToMultipart Tmp TranscriptionRequest where
    toMultipart TranscriptionRequest{..} = MultipartData{..}
      where
        inputs = input "model" (toUrlPiece model)
            <> maybe [] (\x -> input "file_url" x) file_url
            <> maybe [] (\x -> input "file_id" x) file_id
            <> maybe [] (\x -> input "language" x) language
            <> maybe [] (\x -> input "temperature" (renderRealFloat x)) temperature
            <> maybe [] (\x -> input "diarize" (if x then "true" else "false")) diarize

        files = case file of
            Just fp -> [ FileData
                { fdInputName = "file"
                , fdFileName = Text.pack fp
                , fdFileCType = "audio/mpeg"
                , fdPayload = fp
                } ]
            Nothing -> []

-- | A transcription segment
data TranscriptionSegment = TranscriptionSegment
    { text :: Text
    , start :: Double
    , end :: Double
    , score :: Maybe Double
    , speaker_id :: Maybe Text
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Transcription response body
data TranscriptionResponse = TranscriptionResponse
    { model :: Model
    , text :: Text
    , language :: Maybe Text
    , segments :: Maybe (Vector TranscriptionSegment)
    , usage :: UsageInfo
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Servant API
type API =
        "audio"
    :>  "transcriptions"
    :>  MultipartForm Tmp TranscriptionRequest
    :>  Post '[JSON] TranscriptionResponse
