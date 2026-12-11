module Gen.Output.Instance.Body
  ( Config (..),
    toBodyD,
  )
where

import Gen.AST.Data.Syntax (ident, instD1, unqual, var)
import Gen.Prelude
import Gen.Types.Id (Id, ctorId)
import qualified Language.Haskell.Exts as Exts

data Config = Config {typeName :: Id, recordSelector :: Text}
  deriving (Show)

toBodyD :: Config -> Exts.Decl ()
toBodyD Config {..} =
  instD1 "Data.ToBody" typeName $
    Exts.InsDecl () $
      Exts.FunBind
        ()
        [ Exts.Match
            ()
            (ident "toBody")
            [Exts.PRec () (unqual (ctorId typeName)) [Exts.PFieldWildcard ()]]
            (Exts.UnGuardedRhs () rhs)
            Exts.noBinds
        ]
  where
    rhs = var "Data.toBody" `Exts.app` var recordSelector
