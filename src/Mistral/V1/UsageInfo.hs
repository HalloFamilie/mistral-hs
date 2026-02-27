-- | The @UsageInfo@ type
module Mistral.V1.UsageInfo
    ( -- * Types
      UsageInfo(..)
    ) where

import Mistral.Prelude

-- | Usage statistics for a Mistral API request
data UsageInfo = UsageInfo
    { prompt_tokens :: Natural
    , completion_tokens :: Natural
    , total_tokens :: Natural
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)
