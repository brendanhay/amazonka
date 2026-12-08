module Gen.Output.Shape.Presence
  ( Presence (..),
  )
where

import Gen.Prelude

data Presence = Optional | Required
  deriving (Show)
