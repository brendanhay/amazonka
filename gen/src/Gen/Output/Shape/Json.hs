module Gen.Output.Shape.Json
  ( Config (..),
    Field (..),
    fromJSOND,
  )
where

import Gen.AST.Data.Syntax (ctorE, funD, instD, memptyE, str, var)
import Gen.Output.Shape.Presence (Presence (..))
import Gen.Prelude
import Gen.Types.Id (Id, typeId)
import qualified Language.Haskell.Exts as Exts

data Config = Config
  { -- | Name of the data type we're generating the instance
    -- for. Until we remove 'Id' from the Output phase, also holds the
    -- botocore shape name being decoded.
    typeName :: Id,
    -- | Members of the Haskell records, in constructed order.
    fields :: [Field],
    -- | Name of the record selector for the field encoded as the whole
    -- payload body, if any.
    payloadSelector :: Maybe Text
  }
  deriving (Show)

data Field = Field
  { -- | The field's key in the JSON object being parsed/encoded.
    objectKey :: Text,
    -- | The record selector in the record we are parsing/encoding.
    recordSelector :: Text,
    presence :: Presence,
    -- | Whether the member's type is monoidal (list or map).
    monoidal :: Bool
  }
  deriving (Show)

fromJSOND :: Config -> Exts.Decl ()
fromJSOND Config {..} =
  instD "Data.FromJSON" typeName (Just [parseJsonD])
  where
    parseJsonD =
      funD "parseJSON" $
        Exts.appFun
          (var "Data.withObject")
          [ str (typeId typeName),
            Exts.lamE [Exts.pvar "x"] (ctorE typeName (map parseJsonE fields))
          ]

    parseJsonE :: Field -> Exts.Exp ()
    parseJsonE Field {objectKey, presence, monoidal}
      | monoidal =
          Exts.infixApp
            (Exts.infixApp (var "x") "Data..:?" (str objectKey))
            "Data..!="
            memptyE
      | otherwise = case presence of
          Optional -> Exts.infixApp (var "x") "Data..:?" (str objectKey)
          Required -> Exts.infixApp (var "x") "Data..:" (str objectKey)
