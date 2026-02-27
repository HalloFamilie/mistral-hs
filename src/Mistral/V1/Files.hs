-- | @\/v1\/files@
module Mistral.V1.Files
    ( -- * Main types
      FileID(..)
    , UploadFile(..)
    , FileObject(..)
      -- * Other types
    , FilePurpose(..)
    , SampleType(..)
    , Source(..)
      -- * Servant
    , API
    ) where

import Mistral.Prelude
import Mistral.V1.DeletionStatus (DeletionStatus)
import Mistral.V1.ListOf (ListOf)
import Prelude hiding (id)

import qualified Data.Text as Text

-- | File ID
newtype FileID = FileID{ text :: Text }
    deriving newtype (FromJSON, IsString, Show, ToHttpApiData, ToJSON)

-- | The intended purpose of the uploaded file
data FilePurpose = Purpose_FineTune | Purpose_Batch | Purpose_OCR | Purpose_Audio
    deriving stock (Generic, Show)

filePurposeOptions :: Options
filePurposeOptions = aesonOptions
    { constructorTagModifier = fix . stripPrefix "Purpose_" }
  where
    fix "finetune" = "fine-tune"
    fix s = s

instance FromJSON FilePurpose where
    parseJSON = genericParseJSON filePurposeOptions

instance ToJSON FilePurpose where
    toJSON = genericToJSON filePurposeOptions

instance ToHttpApiData FilePurpose where
    toUrlPiece Purpose_FineTune = "fine-tune"
    toUrlPiece Purpose_Batch = "batch"
    toUrlPiece Purpose_OCR = "ocr"
    toUrlPiece Purpose_Audio = "audio"

-- | Sample type
data SampleType
    = Pretrain | Instruct | Batch_Request | Batch_Result | Batch_Error
    deriving stock (Generic, Show)

instance FromJSON SampleType where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON SampleType where
    toJSON = genericToJSON aesonOptions

-- | File source
data Source = Upload | Repository | Mistral
    deriving stock (Generic, Show)

instance FromJSON Source where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON Source where
    toJSON = genericToJSON aesonOptions

-- | Upload file request body
data UploadFile = UploadFile
    { file :: FilePath
    , purpose :: FilePurpose
    } deriving stock (Generic, Show)

instance ToMultipart Tmp UploadFile where
    toMultipart UploadFile{..} = MultipartData{..}
      where
        inputs = input "purpose" (toUrlPiece purpose)

        files = [ FileData{..} ]
          where
            fdInputName = "file"
            fdFileName = Text.pack file
            fdFileCType = "application/octet-stream"
            fdPayload = file

-- | The File object
data FileObject = FileObject
    { id :: FileID
    , object :: Text
    , bytes :: Natural
    , created_at :: POSIXTime
    , filename :: Text
    , purpose :: FilePurpose
    , sample_type :: Maybe SampleType
    , num_lines :: Maybe Natural
    , source :: Maybe Source
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Servant API
type API =
        "files"
    :>  (         MultipartForm Tmp UploadFile
              :>  Post '[JSON] FileObject
        :<|>      QueryParam "page" Natural
              :>  QueryParam "page_size" Natural
              :>  Get '[JSON] (ListOf FileObject)
        :<|>      Capture "file_id" FileID
              :>  Get '[JSON] FileObject
        :<|>      Capture "file_id" FileID
              :>  Delete '[JSON] DeletionStatus
        :<|>      Capture "file_id" FileID
              :>  "url"
              :>  Get '[JSON] FileObject
        )
