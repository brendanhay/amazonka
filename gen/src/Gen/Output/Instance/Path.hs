module Gen.Output.Instance.Path
  ( Config (..),
    Segment (..),
    toPathD,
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

data Config = Config {typeName :: Id, segments :: [Segment]}
  deriving (Show)

data Segment
  = Literal Text
  | Variable {recordSelector :: Text}
  deriving (Show)

toPathD :: Config -> Exts.Decl ()
toPathD Config {..} =
  instD1 "Data.ToPath" typeName $
    case segments of
      [] -> funD "toPath" $ var "Prelude.const" `Exts.app` memptyE
      [Literal text] ->
        funD "toPath" $ var "Prelude.const" `Exts.app` str text
      _
        | allLiteral segments ->
            funD "toPath" $
              var "Prelude.const" `Exts.app` mconcatE (segmentE <$> segments)
        | otherwise ->
            Exts.InsDecl () $
              Exts.FunBind
                ()
                [ Exts.Match
                    ()
                    (ident "toPath")
                    [ Exts.PRec
                        ()
                        (unqual (ctorId typeName))
                        [Exts.PFieldWildcard ()]
                    ]
                    (Exts.UnGuardedRhs () (mconcatE (segmentE <$> segments)))
                    Exts.noBinds
                ]
  where
    allLiteral = all $ \case
      Literal _ -> True
      Variable {} -> False

    segmentE :: Segment -> Exts.Exp ()
    segmentE = \case
      Literal text -> str text
      Variable {recordSelector} ->
        var "Data.toBS" `Exts.app` var recordSelector
