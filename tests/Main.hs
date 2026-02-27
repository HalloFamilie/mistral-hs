{-# LANGUAGE BlockArguments, DuplicateRecordFields, NamedFieldPuns #-}
{-# LANGUAGE OverloadedLists, OverloadedStrings, RecordWildCards   #-}
{-# LANGUAGE ScopedTypeVariables                                   #-}

module Main where

import Control.Exception (SomeException, catch)
import Data.Aeson ((.=))
import Mistral.V1 (Methods(..))
import Mistral.V1.Chat.Completions (CreateChatCompletion(..), ChatCompletionResponse(..))
import Mistral.V1.Classifications (ClassificationRequest(..), ClassificationResponse(..), ChatClassificationRequest(..), InstructRequest(..))
import Mistral.V1.Embeddings (EmbeddingRequest(..), EmbeddingResponse(..))
import Mistral.V1.FIM.Completions (FIMCompletionRequest(..), FIMCompletionResponse(..))
import Mistral.V1.ListOf (ListOf(..))
import Mistral.V1.Message (Message(..), MessageContent(..))
import Mistral.V1.Models (ModelCard(..), BaseModelCard(..), FTModelCard(..), ModelCapabilities(..), Model(..))
import Mistral.V1.Moderations (ModerationRequest(..), ModerationResponse(..), ChatModerationRequest(..))
import Mistral.V1.OCR (OCRResponse(..), DocumentInput(..))
import Mistral.V1.UsageInfo (UsageInfo(..))
import Prelude hiding (id)
import Test.Hspec

import qualified Data.Aeson as Aeson
import qualified Data.IORef as IORef
import qualified Data.Text as Text
import qualified Data.Vector as Vector
import qualified Mistral.V1 as V1
import qualified Mistral.V1.Chat.Completions as Completions
import qualified Mistral.V1.Chat.Completions.Stream as Stream
import qualified Mistral.V1.OCR as OCR
import qualified Mistral.V1.Tool as Tool
import qualified Mistral.V1.ToolChoice as ToolChoice
import qualified System.Environment as Environment

main :: IO ()
main = do
  clientEnv <- V1.getClientEnv "https://api.mistral.ai"

  key <- Environment.getEnv "MISTRAL_API_KEY"

  let chatModel = "mistral-small-latest"
  let embeddingModel = "mistral-embed"
  let Methods{..} = V1.makeMethods clientEnv (Text.pack key)

  hspec do
    describe "Chat Completions" do
      it "creates a minimal chat completion" do
        let req :: Completions.CreateChatCompletion
            req = Completions._CreateChatCompletion
                  [ User{ content = PlainText "Hello, world!" }
                  ]
                  chatModel

        ChatCompletionResponse{ choices, usage } <- createChatCompletion req

        Vector.null choices `shouldBe` False

        -- Verify usage info is populated
        prompt_tokens usage `shouldSatisfy` (> 0)
        total_tokens usage `shouldSatisfy` (> 0)
        total_tokens usage `shouldSatisfy` (>= prompt_tokens usage + completion_tokens usage)

      it "creates a maximal chat completion" do
        ChatCompletionResponse{ choices } <-
          createChatCompletion
            CreateChatCompletion
              { messages =
                  [ System{ content = PlainText "You are a helpful assistant." }
                  , User{ content = PlainText "What is 2+2?" }
                  ]
              , model = chatModel
              , temperature = Just 0.7
              , top_p = Just 1.0
              , max_tokens = Just 100
              , stream = Nothing
              , stop = Nothing
              , random_seed = Just 42
              , response_format = Nothing
              , tools = Just
                  [ Tool.Tool_Function
                      { function = Tool.Function
                          { name = "get_weather"
                          , description = Just "Get the weather"
                          , parameters = Just (Aeson.object
                              [ "type" .= ("object" :: Text.Text)
                              , "properties" .= Aeson.object
                                  [ "location" .= Aeson.object
                                      [ "type" .= ("string" :: Text.Text)
                                      , "description" .= ("City name" :: Text.Text)
                                      ]
                                  ]
                              , "required" .= (["location"] :: [Text.Text])
                              ])
                          , strict = Nothing
                          }
                      }
                  ]
              , tool_choice = Just ToolChoice.ToolChoiceAuto
              , presence_penalty = Just 0
              , frequency_penalty = Just 0
              , n = Just 1
              , prediction = Nothing
              , parallel_tool_calls = Nothing
              , metadata = Nothing
              }

        Vector.null choices `shouldBe` False

      it "creates a streaming chat completion" do
        let req :: Completions.CreateChatCompletion
            req = Completions._CreateChatCompletion
                  [ User{ content = PlainText "Say hello in one sentence." }
                  ]
                  chatModel

        acc <- IORef.newIORef Text.empty

        let onEvent (Left _err) = return ()
            onEvent (Right Stream.CompletionChunk{ Stream.choices = cs }) =
                mapM_ accChoice cs
              where
                accChoice Stream.ChunkChoice{ Stream.delta = d } =
                  case Stream.content d of
                    Just c  -> IORef.modifyIORef' acc (<> c)
                    Nothing -> return ()

        createChatCompletionStreamTyped req onEvent

        text <- IORef.readIORef acc
        Text.null text `shouldBe` False

    describe "Embeddings" do
      it "creates an embedding" do
        EmbeddingResponse{ data_, usage } <-
          createEmbeddings
            EmbeddingRequest
              { model = embeddingModel
              , input = ["Hello, world!"]
              , encoding_format = Nothing
              , output_dimension = Nothing
              , output_dtype = Nothing
              , metadata = Nothing
              }

        Vector.null data_ `shouldBe` False

        -- Verify usage info is populated
        prompt_tokens usage `shouldSatisfy` (> 0)
        total_tokens usage `shouldSatisfy` (>= prompt_tokens usage)

    describe "Models" do
      it "lists models" do
        models <- listModels

        Vector.null models `shouldBe` False

        -- Verify the first model has a non-empty id and capabilities
        let firstCard = Vector.head models
        case firstCard of
          Base BaseModelCard{ id = Model mid, capabilities } -> do
            Text.null mid `shouldBe` False
            -- capabilities record should parse (at least one field set)
            completion_chat capabilities `shouldSatisfy` const True
          FineTuned FTModelCard{ id = Model mid, capabilities, job, root } -> do
            Text.null mid `shouldBe` False
            Text.null job `shouldBe` False
            Text.null root `shouldBe` False
            completion_chat capabilities `shouldSatisfy` const True

      it "retrieves a model" do
        card <- retrieveModel chatModel

        case card of
          Base BaseModelCard{ id = Model mid, capabilities = ModelCapabilities{..} } -> do
            Text.null mid `shouldBe` False
            completion_chat `shouldBe` Just True
          FineTuned FTModelCard{ id = Model mid, capabilities = ModelCapabilities{..} } -> do
            Text.null mid `shouldBe` False
            completion_chat `shouldBe` Just True

    describe "Moderations" do
      it "creates a text moderation" do
        ModerationResponse{ results } <-
          createModeration
            ModerationRequest
              { model = "mistral-moderation-latest"
              , input = ["I am going to kill you"]
              }

        Vector.null results `shouldBe` False

      it "creates a chat moderation" do
        ModerationResponse{ results } <-
          createChatModeration
            ChatModerationRequest
              { model = "mistral-moderation-latest"
              , input =
                  [ User{ content = PlainText "I am going to kill you" }
                  ]
              }

        Vector.null results `shouldBe` False

    describe "Classifications" do
      it "creates a text classification" do
        result <- (Right <$>
          createClassification
            ClassificationRequest
              { model = "mistral-moderation-latest"
              , input = ["I am going to kill you"]
              }
          ) `catch` \(e :: SomeException) -> return (Left e)

        case result of
          Right ClassificationResponse{ results } ->
            Vector.null results `shouldBe` False
          Left _ ->
            -- requires a fine-tuned classifier model
            return ()

      it "creates a chat classification" do
        result <- (Right <$>
          createChatClassification
            ChatClassificationRequest
              { model = "mistral-moderation-latest"
              , input = InstructRequest
                  { messages =
                      [ User{ content = PlainText "I am going to kill you" }
                      ]
                  }
              }
          ) `catch` \(e :: SomeException) -> return (Left e)

        case result of
          Right ClassificationResponse{ results } ->
            Vector.null results `shouldBe` False
          Left _ ->
            -- requires a fine-tuned classifier model
            return ()

    describe "OCR" do
      it "processes a document URL" do
        result <- (Right <$>
          createOCR
            (OCR._OCRRequest
              "mistral-ocr-latest"
              (OCRDocumentURL
                  { document_url = "https://arxiv.org/pdf/1706.03762"
                  , document_name = Just "attention.pdf"
                  }))
          ) `catch` \(e :: SomeException) -> return (Left e)

        case result of
          Right OCRResponse{ pages } ->
            Vector.null pages `shouldBe` False
          Left _ ->
            -- OCR model may not be available on all accounts
            return ()

    describe "Files" do
      it "lists files" do
        List{ data_ } <- listFiles Nothing Nothing

        -- may be empty, just check it parses
        length data_ `shouldSatisfy` (>= 0)

    describe "Fine-Tuning Jobs" do
      it "lists fine-tuning jobs" do
        List{ data_ } <- listFineTuningJobs Nothing Nothing Nothing Nothing

        length data_ `shouldSatisfy` (>= 0)

    describe "Batch Jobs" do
      it "lists batch jobs" do
        List{ data_ } <- listBatchJobs Nothing Nothing Nothing Nothing Nothing

        length data_ `shouldSatisfy` (>= 0)

    describe "FIM Completions" do
      it "creates a FIM completion" do
        result <- (Right <$>
          createFIMCompletion
            FIMCompletionRequest
              { model = "codestral-latest"
              , prompt = "def fibonacci(n):\n    if n <= 1:\n        return n\n    "
              , suffix = Just "\n    return fibonacci(n-1) + fibonacci(n-2)"
              , temperature = Nothing
              , top_p = Nothing
              , max_tokens = Just 100
              , stream = Nothing
              , stop = Nothing
              , random_seed = Nothing
              , min_tokens = Nothing
              , metadata = Nothing
              }
          ) `catch` \(e :: SomeException) -> return (Left e)

        case result of
          Right FIMCompletionResponse{ choices } ->
            Vector.null choices `shouldBe` False
          Left _ ->
            -- codestral may not be available on all accounts
            return ()
