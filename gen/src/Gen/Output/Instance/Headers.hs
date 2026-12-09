module Gen.Output.Instance.Headers
  ( Config (..),
    Header (..),
    toHeadersD,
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
import Gen.Prelude
import Gen.Types.Id (Id, ctorId)
import qualified Language.Haskell.Exts as Exts

data Config = Config {typeName :: Id, headers :: [Header]}
  deriving (Show)

data Header
  = -- | A protocol-mandated header, such as @Content-Type@.
    Constant {key :: Text, value :: Text}
  | -- | A record member encoded as a header.
    Member {headerName :: Text, recordSelector :: Text}
  deriving (Show)

toHeadersD :: Config -> Exts.Decl ()
toHeadersD Config {..} =
  instD1 "Data.ToHeaders" typeName $
    case headers of
      [] -> funD "toHeaders" $ var "Prelude.const" `Exts.app` memptyE
      _
        | allConstant headers ->
            funD "toHeaders" $
              var "Prelude.const" `Exts.app` mconcatE (headerE <$> headers)
        | otherwise ->
            Exts.InsDecl () $
              Exts.FunBind
                ()
                [ Exts.Match
                    ()
                    (ident "toHeaders")
                    [ Exts.PRec
                        ()
                        (unqual (ctorId typeName))
                        [Exts.PFieldWildcard ()]
                    ]
                    (Exts.UnGuardedRhs () (mconcatE (headerE <$> headers)))
                    Exts.noBinds
                ]
  where
    allConstant = all $ \case
      Constant {} -> True
      Member {} -> False

    headerE :: Header -> Exts.Exp ()
    headerE Constant {key, value} =
      Exts.infixApp (str key) "Data.=#" $
        Exts.paren $
          Exts.infixApp (str value) "::" (var "Prelude.ByteString")
    headerE Member {headerName, recordSelector} =
      Exts.infixApp (str headerName) "Data.=#" (var recordSelector)
