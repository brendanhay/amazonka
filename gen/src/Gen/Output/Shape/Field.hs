module Gen.Output.Shape.Field
  ( Presence (..),
  )
where

import Gen.Prelude

-- | Whether a shape member is optional or required.
data Presence = Optional | Required
  deriving (Show)
