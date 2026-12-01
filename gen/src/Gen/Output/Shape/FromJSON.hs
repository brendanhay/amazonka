module Gen.Output.Shape.FromJSON
  ( Config (..),
    FromJsonField (..),
    instanceD,
  )
where

import Gen.AST.Data.Syntax (ctorE, funD, instD, memptyE, str, var)
import Gen.Output.Shape.Field (Presence (..))
import Gen.Prelude
import Gen.Types.Id (Id, typeId)
import qualified Language.Haskell.Exts as Exts

-- | Everything required to render an @instance Data.FromJSON Foo@ body for a
-- struct shape.
data Config = Config
  { -- | The shape being decoded, and the generated type the instance is for.
    shapeType :: Id,
    -- | Members to decode, in constructor order.
    fields :: [FromJsonField]
  }
  deriving (Show)

data FromJsonField
  = -- | Decoded with @Data..:?@ or @Data..:@, depending on presence.
    Single Text Presence
  | -- | Decoded with @Data..:?@ and defaulted to @mempty@.
    Monoid Text
  deriving (Show)

instanceD :: Config -> Exts.Decl ()
instanceD Config {..} =
  instD "Data.FromJSON" shapeType (Just [parseJsonD])
  where
    parseJsonD =
      funD "parseJSON" $
        Exts.appFun
          (var "Data.withObject")
          [ str (typeId shapeType),
            Exts.lamE [Exts.pvar "x"] (ctorE shapeType (map parseJsonE fields))
          ]

    parseJsonE :: FromJsonField -> Exts.Exp ()
    parseJsonE = \case
      Monoid name ->
        Exts.infixApp
          (Exts.infixApp (var "x") "Data..:?" (str name))
          "Data..!="
          memptyE
      Single name Optional ->
        Exts.infixApp (var "x") "Data..:?" (str name)
      Single name Required ->
        Exts.infixApp (var "x") "Data..:" (str name)
