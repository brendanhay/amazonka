module Gen.Output.Instance.NFData
  ( Config (..),
    nfDataD,
  )
where

import qualified Data.List.NonEmpty as NE
import Gen.AST.Data.Syntax (ident, instD1, unqual, var)
import Gen.Prelude
import Gen.Types.Id (Id, ctorId)
import qualified Language.Haskell.Exts as Exts

data Config = Config {typeName :: Id, recordSelectors :: [Text]}
  deriving (Show)

nfDataD :: Config -> Exts.Decl ()
nfDataD Config {..} =
  instD1 "Prelude.NFData" typeName $
    Exts.InsDecl () $
      Exts.FunBind () [match]
  where
    match =
      Exts.Match
        ()
        (ident "rnf")
        [lhs]
        (Exts.UnGuardedRhs () rhs)
        Exts.noBinds

    lhs
      | null recordSelectors = Exts.PWildCard ()
      | otherwise =
          Exts.PRec () (unqual (ctorId typeName)) [Exts.PFieldWildcard ()]

    rhs = case NE.nonEmpty $ var <$> recordSelectors of
      Nothing -> Exts.tuple []
      Just selectors -> foldr1 seqE (rnfE <$> selectors)

    rnfE = (var "Prelude.rnf" `Exts.app`)

    seqE = (`Exts.infixApp` "`Prelude.seq`")
