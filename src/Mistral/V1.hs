-- | @\/v1@
--
-- Example usage:
--
-- @
-- {-# LANGUAGE DuplicateRecordFields #-}
-- {-# LANGUAGE NamedFieldPuns        #-}
-- {-# LANGUAGE OverloadedStrings     #-}
-- {-# LANGUAGE OverloadedLists       #-}
--
-- module Main where
--
-- import "Data.Foldable" (`Data.Foldable.traverse_`)
-- import "Mistral.V1"
-- import "Mistral.V1.Chat.Completions"
-- import "Mistral.V1.Message"
--
-- import qualified "Data.Text" as Text
-- import qualified "Data.Text.IO" as Text.IO
-- import qualified "System.Environment" as Environment
--
-- main :: `IO` ()
-- main = do
--     key <- Environment.`System.Environment.getEnv` \"MISTRAL_API_KEY\"
--
--     clientEnv <- `getClientEnv` \"https://api.mistral.ai\"
--
--     let `Methods`{ createChatCompletion } = `makeMethods` clientEnv (Text.`Data.Text.pack` key)
--
--     text <- Text.IO.`Data.Text.IO.getLine`
--
--     `ChatCompletionResponse`{ `choices` } <- createChatCompletion `_CreateChatCompletion`
--         { `messages` = [ `User`{ `content` = `PlainText` text } ]
--         , `model` = \"mistral-small-latest\"
--         }
--
--     let display `Choice`{ `message` } = Text.IO.`Data.Text.IO.putStrLn` (show message)
--
--     `Data.Foldable.traverse_` display choices
-- @

module Mistral.V1
    ( -- * Methods
      Methods(..)
    , getClientEnv
    , makeMethods
      -- * Servant
    , API
    ) where

import Data.Proxy (Proxy(..))
import Mistral.Prelude
import Mistral.V1.Agents.Completions (AgentsCompletionRequest, AgentsCompletionResponse)
import Mistral.V1.Audio.Transcriptions (TranscriptionRequest, TranscriptionResponse)
import Mistral.V1.Batch.Jobs (BatchJobIn, BatchJobOut, BatchJobID)
import Mistral.V1.Chat.Completions (ChatCompletionResponse, CreateChatCompletion)
import Mistral.V1.Classifications (ClassificationRequest, ClassificationResponse, ChatClassificationRequest)
import Mistral.V1.DeletionStatus (DeletionStatus)
import Mistral.V1.Embeddings (EmbeddingRequest, EmbeddingResponse)
import Mistral.V1.FIM.Completions (FIMCompletionRequest, FIMCompletionResponse)
import Mistral.V1.Files (FileObject, FileID, UploadFile)
import Mistral.V1.FineTuning.Jobs (JobOut, FineTuningJobID)
import Mistral.V1.FineTuning.Models (UpdateFTModelRequest)
import Mistral.V1.ListOf (ListOf(..))
import Mistral.V1.Models (Model, ModelCard)
import Mistral.V1.Moderations (ModerationRequest, ModerationResponse, ChatModerationRequest)
import Mistral.V1.OCR (OCRRequest, OCRResponse)
import Servant.Client (ClientEnv)
import Servant.Multipart.Client ()

import qualified Control.Exception as Exception
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as SBS
import qualified Data.ByteString.Char8 as S8
import qualified Data.IORef as IORef
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text.Encoding
import qualified Network.HTTP.Client as HTTP.Client
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types.Status as Status
import qualified Mistral.V1.Agents.Completions as Agents.Completions
import qualified Mistral.V1.Audio.Transcriptions as Audio.Transcriptions
import qualified Mistral.V1.Batch.Jobs as Batch.Jobs
import qualified Mistral.V1.Chat.Completions as Chat.Completions
import qualified Mistral.V1.Chat.Completions.Stream as Chat.Completions.Stream
import qualified Mistral.V1.Classifications as Classifications
import qualified Mistral.V1.Embeddings as Embeddings
import qualified Mistral.V1.FIM.Completions as FIM.Completions
import qualified Mistral.V1.Files as Files
import qualified Mistral.V1.FineTuning.Jobs as FineTuning.Jobs
import qualified Mistral.V1.FineTuning.Models as FineTuning.Models
import qualified Mistral.V1.Models as Models
import qualified Mistral.V1.Moderations as Moderations
import qualified Mistral.V1.OCR as OCR
import qualified Servant.Client as Client

import Control.Monad (foldM)
import Data.ByteString.Char8 ()

-- | Convenient utility to get a 'ClientEnv' for the most common use case
getClientEnv
    :: Text
    -- ^ Base URL for API (e.g. @\"https:\/\/api.mistral.ai\"@)
    -> IO ClientEnv
getClientEnv baseUrlText = do
    baseUrl <- Client.parseBaseUrl (Text.unpack baseUrlText)

    let managerSettings = TLS.tlsManagerSettings
            { HTTP.Client.managerResponseTimeout =
                HTTP.Client.responseTimeoutNone
            }

    manager <- TLS.newTlsManagerWith managerSettings

    pure (Client.mkClientEnv manager baseUrl)

-- | Get a record of API methods after providing an API token.
makeMethods
    :: ClientEnv
    -- ^
    -> Text
    -- ^ API token
    -> Methods
makeMethods clientEnv token = Methods{..}
  where
    authorization = "Bearer " <> token

    (         createChatCompletion
        :<|>  createFIMCompletion
        :<|>  createEmbeddings_
        :<|>  createAgentsCompletion
        :<|>  (     createModeration
              :<|>  createChatModeration
              )
        :<|>  (     createClassification
              :<|>  createChatClassification
              )
        :<|>  createOCR
        :<|>  (     uploadFile_
              :<|>  listFiles_
              :<|>  retrieveFile
              :<|>  deleteFile
              :<|>  getSignedURL
              )
        :<|>  (     listModels_
              :<|>  retrieveModel
              :<|>  deleteModel
              )
        :<|>  (     createFineTuningJob
              :<|>  listFineTuningJobs_
              :<|>  retrieveFineTuningJob
              :<|>  cancelFineTuningJob
              )
        :<|>  (     updateFineTunedModel
              :<|>  archiveFineTunedModel
              :<|>  unarchiveFineTunedModel
              )
        :<|>  (     createBatchJob
              :<|>  listBatchJobs_
              :<|>  retrieveBatchJob
              :<|>  cancelBatchJob
              )
        :<|>  createTranscription_
        ) = Client.hoistClient @API Proxy run (Client.client @API Proxy) authorization

    run :: Client.ClientM a -> IO a
    run clientM = do
        result <- Client.runClientM clientM clientEnv
        case result of
            Left exception -> Exception.throwIO exception
            Right a -> return a

    toVector :: IO (ListOf a) -> IO (Vector a)
    toVector = fmap adapt
      where
        adapt List{ data_ } = data_

    createEmbeddings a = createEmbeddings_ a
    uploadFile a = uploadFile_ (boundary, a)
    listFiles a b = listFiles_ a b
    listModels = toVector listModels_
    listFineTuningJobs a b c d = listFineTuningJobs_ a b c d
    listBatchJobs a b c d e = listBatchJobs_ a b c d e
    createTranscription a = createTranscription_ (boundary, a)

    -- Streaming implementation for chat completions
    createChatCompletionStream req onEvent = do
        let req' = req{ Chat.Completions.stream = Just True }
        ssePostJSON "/v1/chat/completions" req' onEvent

    createChatCompletionStreamTyped
        :: CreateChatCompletion
        -> (Either Text Chat.Completions.Stream.CompletionChunk -> IO ())
        -> IO ()
    createChatCompletionStreamTyped req onEvent =
        createChatCompletionStream req $ \ev -> case ev of
            Left err -> onEvent (Left err)
            Right val -> case Aeson.fromJSON val of
                Aeson.Error msg -> onEvent (Left (Text.pack msg))
                Aeson.Success e -> onEvent (Right e)

    authorizationBS :: SBS.ByteString
    authorizationBS = Text.Encoding.encodeUtf8 authorization

    ssePostJSON :: ToJSON a
                => String
                -> a
                -> (Either Text Aeson.Value -> IO ())
                -> IO ()
    ssePostJSON path body onEvent = do
        let base = Client.baseUrl clientEnv
        let secure = case Client.baseUrlScheme base of
                Client.Http -> False
                Client.Https -> True
        let host = S8.pack (Client.baseUrlHost base)
        let port = Client.baseUrlPort base
        let basePath = Client.baseUrlPath base
        let fullPath = S8.pack (normalizePath basePath <> path)

        let headers =
                [ ("Authorization", authorizationBS)
                , ("Accept", "text/event-stream")
                , ("Content-Type", "application/json")
                ]

        let request = HTTP.Client.defaultRequest
                { HTTP.Client.secure = secure
                , HTTP.Client.host = host
                , HTTP.Client.port = port
                , HTTP.Client.method = "POST"
                , HTTP.Client.path = fullPath
                , HTTP.Client.requestHeaders = headers
                , HTTP.Client.requestBody = HTTP.Client.RequestBodyLBS (Aeson.encode body)
                , HTTP.Client.responseTimeout = HTTP.Client.responseTimeoutNone
                }

        HTTP.Client.withResponse request (Client.manager clientEnv) $ \response -> do
            let st = HTTP.Client.responseStatus response
            if not (Status.statusIsSuccessful st)
                then do
                    bodyChunks <- HTTP.Client.brConsume (HTTP.Client.responseBody response)
                    let errBody = SBS.concat bodyChunks
                    let msg =
                            "HTTP error "
                            <> renderIntegral (Status.statusCode st)
                            <> " "
                            <> Text.Encoding.decodeUtf8 (Status.statusMessage st)
                            <> (if SBS.null errBody then "" else ": " <> Text.Encoding.decodeUtf8 errBody)
                    onEvent (Left msg)
                else do
                    let br = HTTP.Client.responseBody response
                    lineBufRef <- IORef.newIORef SBS.empty
                    eventBufRef <- IORef.newIORef ([] :: [SBS.ByteString])
                    let flushEvent = do
                            es <- IORef.atomicModifyIORef' eventBufRef (\buf -> ([], reverse buf))
                            if null es
                                then pure False
                                else do
                                    let payload = S8.concat es
                                    if payload == "[DONE]"
                                        then pure True
                                        else case (Aeson.eitherDecodeStrict payload :: Either String Aeson.Value) of
                                            Left err -> onEvent (Left (Text.pack err)) >> pure False
                                            Right val -> onEvent (Right val) >> pure False

                    let handleLine line = do
                            let l = stripCR line
                            if S8.null l
                                then flushEvent
                                else if "data:" `S8.isPrefixOf` l
                                    then do
                                        let d = S8.dropWhile (==' ') (S8.drop 5 l)
                                        IORef.atomicModifyIORef' eventBufRef (\buf -> (d:buf, ()))
                                        pure False
                                    else pure False

                    let drain = do
                            c <- HTTP.Client.brRead br
                            if SBS.null c then pure () else drain

                    let loop = do
                            chunk <- HTTP.Client.brRead br
                            if SBS.null chunk
                                then do
                                    _ <- flushEvent
                                    pure ()
                                else do
                                    completeLines <-
                                        IORef.atomicModifyIORef' lineBufRef $ \prev ->
                                            let combined = prev <> chunk
                                                ls = S8.split '\n' combined
                                            in case unsnoc ls of
                                                Nothing -> (SBS.empty, [])
                                                Just (cl, ll) -> (ll, cl)
                                    stop <- foldM (\acc ln -> if acc then pure True else handleLine ln) False completeLines
                                    if stop then drain else loop

                    loop `Exception.onException` drain

    normalizePath p = case p of
        "" -> ""
        ('/':_) -> p
        _ -> '/':p

    stripCR bs = case S8.unsnoc bs of
        Just (initBs, '\r') -> initBs
        _ -> bs

    unsnoc :: [a] -> Maybe ([a], a)
    unsnoc []     = Nothing
    unsnoc (x:xs) = Just (go x xs)
      where
        go y []     = ([], y)
        go y (z:zs) = let ~(rest, end) = go z zs in (y:rest, end)

-- | Hard-coded boundary to simplify the user-experience
boundary :: ByteString
boundary = "j3qdD3XtDVjvva8IIqoBzHQAYwCenObtPMkxAFnylwFyU5xffWKoYrY"

-- | API methods
data Methods = Methods
    { createChatCompletion :: CreateChatCompletion -> IO ChatCompletionResponse
    , createChatCompletionStream
        :: CreateChatCompletion
        -> (Either Text Aeson.Value -> IO ())
        -> IO ()
    , createChatCompletionStreamTyped
        :: CreateChatCompletion
        -> (Either Text Chat.Completions.Stream.CompletionChunk -> IO ())
        -> IO ()
    , createFIMCompletion :: FIMCompletionRequest -> IO FIMCompletionResponse
    , createEmbeddings :: EmbeddingRequest -> IO EmbeddingResponse
    , createAgentsCompletion :: AgentsCompletionRequest -> IO AgentsCompletionResponse
    , createModeration :: ModerationRequest -> IO ModerationResponse
    , createChatModeration :: ChatModerationRequest -> IO ModerationResponse
    , createClassification :: ClassificationRequest -> IO ClassificationResponse
    , createChatClassification :: ChatClassificationRequest -> IO ClassificationResponse
    , createOCR :: OCRRequest -> IO OCRResponse
    , uploadFile :: UploadFile -> IO FileObject
    , listFiles
        :: Maybe Natural
        -- ^ page
        -> Maybe Natural
        -- ^ page_size
        -> IO (ListOf FileObject)
    , retrieveFile :: FileID -> IO FileObject
    , deleteFile :: FileID -> IO DeletionStatus
    , getSignedURL :: FileID -> IO FileObject
    , listModels :: IO (Vector ModelCard)
    , retrieveModel :: Model -> IO ModelCard
    , deleteModel :: Model -> IO DeletionStatus
    , createFineTuningJob :: FineTuning.Jobs.CreateFineTuningJob -> IO JobOut
    , listFineTuningJobs
        :: Maybe Natural
        -- ^ page
        -> Maybe Natural
        -- ^ page_size
        -> Maybe Model
        -- ^ model
        -> Maybe Text
        -- ^ status
        -> IO (ListOf JobOut)
    , retrieveFineTuningJob :: FineTuningJobID -> IO JobOut
    , cancelFineTuningJob :: FineTuningJobID -> IO JobOut
    , updateFineTunedModel :: Model -> UpdateFTModelRequest -> IO ModelCard
    , archiveFineTunedModel :: Model -> IO ModelCard
    , unarchiveFineTunedModel :: Model -> IO DeletionStatus
    , createBatchJob :: BatchJobIn -> IO BatchJobOut
    , listBatchJobs
        :: Maybe Natural
        -- ^ page
        -> Maybe Natural
        -- ^ page_size
        -> Maybe Model
        -- ^ model
        -> Maybe Text
        -- ^ metadata
        -> Maybe Text
        -- ^ status
        -> IO (ListOf BatchJobOut)
    , retrieveBatchJob :: BatchJobID -> IO BatchJobOut
    , cancelBatchJob :: BatchJobID -> IO BatchJobOut
    , createTranscription :: TranscriptionRequest -> IO TranscriptionResponse
    }

-- | Servant API
type API
    =   Header' [ Required, Strict ] "Authorization" Text
    :>  "v1"
    :>  (     Chat.Completions.API
        :<|>  FIM.Completions.API
        :<|>  Embeddings.API
        :<|>  Agents.Completions.API
        :<|>  Moderations.API
        :<|>  Classifications.API
        :<|>  OCR.API
        :<|>  Files.API
        :<|>  Models.API
        :<|>  FineTuning.Jobs.API
        :<|>  FineTuning.Models.API
        :<|>  Batch.Jobs.API
        :<|>  Audio.Transcriptions.API
        )
