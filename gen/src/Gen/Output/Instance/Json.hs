module Gen.Output.Instance.Json
  ( Config (..),
    Field (..),
    fromJSOND,
    parseField,
    toJSOND,
  )
where

import Gen.AST.Data.Syntax (ctorE, funD, ident, instD, memptyE, str, unqual, var)
import Gen.Output.Instance.Presence (Presence (..))
import Gen.Prelude
import Gen.Types.Id (Id, ctorId, typeId)
import qualified Language.Haskell.Exts as Exts

data Config = Config
  { -- | Name of the data type we're generating the instance
    -- for. Until we remove 'Id' from the Output phase, also holds the
    -- botocore shape name being parsed/encoded.
    typeName :: Id,
    -- | Members of the Haskell record, in constructor order.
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
            Exts.lamE [Exts.pvar "x"] (ctorE typeName (parseJsonE <$> fields))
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

parseField :: Field -> Exts.Exp ()
parseField Field {objectKey, presence, monoidal}
  | monoidal =
      Exts.infixApp
        (Exts.infixApp (var "x") "Data..?>" (str objectKey))
        "Core..!@"
        (var "Prelude.mempty")
  | otherwise = case presence of
      Required -> Exts.infixApp (var "x") "Data..:>" (str objectKey)
      Optional -> Exts.infixApp (var "x") "Data..?>" (str objectKey)

toJSOND :: Config -> Exts.Decl ()
toJSOND Config {..} =
  instD "Data.ToJSON" typeName (Just [toJsonD])
  where
    toJsonD
      | null fields =
          funD "toJSON" (var "Prelude.const" `Exts.app` emptyObjectE)
      | otherwise =
          Exts.InsDecl () $
            Exts.FunBind
              ()
              [ Exts.Match
                  ()
                  (ident "toJSON")
                  [recordPattern]
                  (Exts.UnGuardedRhs () encodeE)
                  Exts.noBinds
              ]

    emptyObjectE =
      Exts.paren (var "Data.Object" `Exts.app` memptyE)

    recordPattern =
      Exts.PRec () (unqual (ctorId typeName)) [Exts.PFieldWildcard ()]

    encodeE = case payloadSelector of
      Just selector -> var "Data.toJSON" `Exts.app` var selector
      Nothing ->
        var "Data.object"
          `Exts.app` (var "Prelude.catMaybes" `Exts.app` Exts.listE (map encodeFieldE fields))

    encodeFieldE :: Field -> Exts.Exp ()
    encodeFieldE Field {objectKey, recordSelector, presence} =
      case presence of
        Optional ->
          Exts.infixApp
            (Exts.paren (str objectKey `Exts.app` var "Data..="))
            "Prelude.<$>"
            (var recordSelector)
        Required ->
          var "Prelude.Just"
            `Exts.app` Exts.infixApp (str objectKey) "Data..=" (var recordSelector)
