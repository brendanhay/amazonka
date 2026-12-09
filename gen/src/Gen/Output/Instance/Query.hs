module Gen.Output.Instance.Query
  ( Config (..),
    Parameter (..),
    Shape (..),
    toQueryD,
  )
where

import Gen.AST.Data.Syntax
  ( funD,
    ident,
    instD1,
    mconcatE,
    memptyE,
    str,
    unqual,
    var,
  )
import Gen.Output.Instance.Presence (Presence (..))
import Gen.Prelude
import Gen.Types.Id (Id, ctorId)
import qualified Language.Haskell.Exts as Exts

data Config = Config {typeName :: Id, parameters :: [Parameter]}
  deriving (Show)

data Parameter
  = -- | A protocol-mandated constant parameter, such as @Action@ or
    -- @Version@. 'value' is 'Nothing' for a bare key.
    Constant {key :: Text, value :: Maybe Text}
  | -- | A record member encoded as one or more query parameters.
    Member
      { -- | Name of the selector in the record we are encoding.
        recordSelector :: Text,
        presence :: Presence,
        shape :: Shape
      }
  deriving (Show)

data Shape
  = -- | A single parameter:
    --
    -- @
    -- "key" =: value
    -- @
    Scalar Text
  | -- | A list, encoded via @toQueryList@. When 'wrapper' is present,
    -- the encoded list is emitted under that key:
    --
    -- @
    -- "wrapper" =: toQueryList "item" value
    -- @
    List {wrapper :: Maybe Text, item :: Text}
  | -- | A map, encoded via @toQueryMap@. When 'wrapper' is present,
    -- the encoded map is emitted under that key:
    --
    -- @
    -- "wrapper" =: toQueryMap "entry" "key" "value" value
    -- @
    Map {wrapper :: Maybe Text, entry :: Text, key :: Text, value :: Text}
  deriving (Show)

toQueryD :: Config -> Exts.Decl ()
toQueryD Config {..} =
  instD1 "Data.ToQuery" typeName $
    case parameters of
      [] -> funD "toQuery" $ var "Prelude.const" `Exts.app` memptyE
      _
        | allConstant parameters ->
            funD "toQuery" $
              var "Prelude.const" `Exts.app` mconcatE (parameterE <$> parameters)
        | otherwise ->
            Exts.InsDecl () $
              Exts.FunBind
                ()
                [ Exts.Match
                    ()
                    (ident "toQuery")
                    [ Exts.PRec
                        ()
                        (unqual (ctorId typeName))
                        [Exts.PFieldWildcard ()]
                    ]
                    (Exts.UnGuardedRhs () (mconcatE (parameterE <$> parameters)))
                    Exts.noBinds
                ]
  where
    allConstant = all $ \case
      Constant {} -> True
      Member {} -> False

    parameterE :: Parameter -> Exts.Exp ()
    parameterE Constant {key, value = Nothing} = str key
    parameterE Constant {key, value = Just v} =
      Exts.infixApp
        (str key)
        "Data.=:"
        ( Exts.paren $
            Exts.infixApp (str v) "::" (var "Prelude.ByteString")
        )
    parameterE Member {recordSelector, presence, shape} =
      case shape of
        Scalar name -> Exts.infixApp (str name) "Data.=:" (var recordSelector)
        List {wrapper, item} ->
          wrapped wrapper $
            optionalFmap
              (var "Data.toQueryList" `Exts.app` str item)
              (var recordSelector)
        Map {wrapper, entry, key, value} ->
          wrapped wrapper $
            optionalFmap
              (Exts.appFun (var "Data.toQueryMap") [str entry, str key, str value])
              (var recordSelector)
      where
        optionalFmap f x = case presence of
          Optional ->
            var "Data.toQuery"
              `Exts.app` Exts.infixApp f "Prelude.<$>" x
          Required -> f `Exts.app` x

        wrapped wrapper expr = case wrapper of
          Nothing -> expr
          Just name -> Exts.infixApp (str name) "Data.=:" expr
