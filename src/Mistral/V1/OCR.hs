-- | @\/v1\/ocr@
module Mistral.V1.OCR
    ( -- * Main types
      OCRRequest(..)
    , _OCRRequest
    , OCRResponse(..)
    , OCRPageObject(..)
    , OCRUsageInfo(..)
      -- * Other types
    , DocumentInput(..)
    , OCRImageObject(..)
      -- * Servant
    , API
    ) where

import Data.Aeson ((.:), (.:?), (.=))
import Mistral.Prelude
import Mistral.V1.Models (Model)
import Mistral.V1.ResponseFormat (ResponseFormat)

import qualified Data.Aeson as Aeson

-- | The document input for OCR: file, document URL, or image URL
data DocumentInput
    = OCRFile{ file_id :: Text }
    | OCRDocumentURL{ document_url :: Text, document_name :: Maybe Text }
    | OCRImageURL{ image_url :: Text }
    deriving stock (Generic, Show)

instance FromJSON DocumentInput where
    parseJSON = Aeson.withObject "DocumentInput" $ \o -> do
        ty <- o .: "type"
        case (ty :: Text) of
            "file"         -> OCRFile <$> o .: "file_id"
            "document_url" -> OCRDocumentURL <$> o .: "document_url" <*> o .:? "document_name"
            "image_url"    -> OCRImageURL <$> o .: "image_url"
            _              -> fail ("Unknown document input type: " <> show ty)

instance ToJSON DocumentInput where
    toJSON (OCRFile fid) =
        Aeson.object ["type" .= ("file" :: Text), "file_id" .= fid]
    toJSON (OCRDocumentURL u n) =
        Aeson.object $ ["type" .= ("document_url" :: Text), "document_url" .= u]
            <> maybe [] (\x -> ["document_name" .= x]) n
    toJSON (OCRImageURL u) =
        Aeson.object ["type" .= ("image_url" :: Text), "image_url" .= u]

-- | Request body for @\/v1\/ocr@
data OCRRequest = OCRRequest
    { model :: Model
    , document :: DocumentInput
    , pages :: Maybe (Vector Natural)
    , include_image_base64 :: Maybe Bool
    , image_limit :: Maybe Natural
    , image_min_size :: Maybe Natural
    , table_format :: Maybe Text
    , extract_header :: Maybe Bool
    , extract_footer :: Maybe Bool
    , document_annotation_format :: Maybe ResponseFormat
    , document_annotation_prompt :: Maybe Text
    } deriving stock (Generic, Show)

instance FromJSON OCRRequest where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON OCRRequest where
    toJSON = genericToJSON aesonOptions

-- | Default 'OCRRequest'
_OCRRequest :: Model -> DocumentInput -> OCRRequest
_OCRRequest model document = OCRRequest
    { model = model
    , document = document
    , pages = Nothing
    , include_image_base64 = Nothing
    , image_limit = Nothing
    , image_min_size = Nothing
    , table_format = Nothing
    , extract_header = Nothing
    , extract_footer = Nothing
    , document_annotation_format = Nothing
    , document_annotation_prompt = Nothing
    }

-- | An image extracted by OCR
data OCRImageObject = OCRImageObject
    { id :: Maybe Text
    , top_left_x :: Maybe Double
    , top_left_y :: Maybe Double
    , bottom_right_x :: Maybe Double
    , bottom_right_y :: Maybe Double
    , image_base64 :: Maybe Text
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | A page result from OCR
data OCRPageObject = OCRPageObject
    { index :: Natural
    , markdown :: Text
    , images :: Maybe (Vector OCRImageObject)
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | OCR usage info
data OCRUsageInfo = OCRUsageInfo
    { pages_processed :: Natural
    , doc_size_bytes :: Maybe Natural
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | OCR response body
data OCRResponse = OCRResponse
    { pages :: Vector OCRPageObject
    , model :: Model
    , document_annotation :: Maybe Text
    , usage_info :: OCRUsageInfo
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Servant API
type API =
        "ocr"
    :>  ReqBody '[JSON] OCRRequest
    :>  Post '[JSON] OCRResponse
