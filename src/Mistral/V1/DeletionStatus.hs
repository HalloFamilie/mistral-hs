-- | The @DeletionStatus@ type
module Mistral.V1.DeletionStatus
    ( -- * Types
      DeletionStatus(..)
    ) where

import Mistral.Prelude

-- | Deletion status
data DeletionStatus = DeletionStatus
    { id :: Text
    , object :: Text
    , deleted :: Bool
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)
