module Gen.Output.Instance.Hashable
  ( Config (..),
    hashableD,
  )
where

import Gen.AST.Data.Syntax (ident, instD1, pvar, unqual, var)
import Gen.Prelude
import Gen.Types.Id (Id, ctorId)
import qualified Language.Haskell.Exts as Exts

data Config = Config {typeName :: Id, recordSelectors :: [Text]}
  deriving (Show)

hashableD :: Config -> Exts.Decl ()
hashableD Config {..} =
  instD1 "Prelude.Hashable" typeName $
    Exts.InsDecl () $
      Exts.FunBind () [match]
  where
    match =
      Exts.Match
        ()
        (ident "hashWithSalt")
        [pvar "_salt", lhs]
        (Exts.UnGuardedRhs () rhs)
        Exts.noBinds

    lhs
      | null recordSelectors = Exts.PWildCard ()
      | otherwise =
          Exts.PRec () (unqual (ctorId typeName)) [Exts.PFieldWildcard ()]

    rhs
      | null recordSelectors = hashWithSaltE (var "_salt") (Exts.tuple [])
      | otherwise =
          foldl' hashWithSaltE (var "_salt") $
            var <$> recordSelectors

    hashWithSaltE = (`Exts.infixApp` "`Prelude.hashWithSalt`")
