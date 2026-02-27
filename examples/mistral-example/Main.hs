{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns        #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE OverloadedLists       #-}

module Main where

import Data.Foldable (traverse_)
import Mistral.V1
import Mistral.V1.Chat.Completions
import Mistral.V1.Message

import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import qualified System.Environment as Environment

main :: IO ()
main = do
    key <- Environment.getEnv "MISTRAL_API_KEY"

    clientEnv <- getClientEnv "https://api.mistral.ai"

    let Methods{ createChatCompletion } = makeMethods clientEnv (Text.pack key)

    Text.IO.putStr "You: "
    text <- Text.IO.getLine

    ChatCompletionResponse{ choices } <- createChatCompletion
        (_CreateChatCompletion
            [ User{ content = PlainText text } ]
            "mistral-small-latest")

    let display Choice{ message } = Text.IO.putStrLn (Text.pack (show (messageToContent message)))

    traverse_ display choices
