module Gen.Output.Instance.Presence
  ( Presence (..),
  )
where

import Gen.Prelude

data Presence = Optional | Required
  deriving (Show)
