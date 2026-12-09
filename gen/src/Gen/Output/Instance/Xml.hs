module Gen.Output.Instance.Xml
  ( Config (..),
    Field (..),
    Structure (..),
    fromXMLD,
    parseField,
    toXMLD,
  )
where

import Gen.AST.Data.Syntax (ctorE, funArgsD, funD, ident, instD1, memptyE, str, unqual, var)
import Gen.Output.Instance.Presence (Presence (..))
import Gen.Prelude
import Gen.Types.Id (Id, ctorId)
import qualified Language.Haskell.Exts as Exts

data Config = Config
  { -- | Name of the data type we're generating the instance
    -- for. Until we remove 'Id' from the Output phase, also holds the
    -- botocore shape name being decoded.
    typeName :: Id,
    -- | Members of the Haskell record, in constructor order.
    fields :: [Field]
  }
  deriving (Show)

data Field = Field
  { -- | Name of the selector in the record we are parsing/encoding.
    recordSelector :: Text,
    presence :: Presence,
    structure :: Structure,
    sensitive :: Bool
  }
  deriving (Show)

data Structure
  = -- | An attribute with the given name:
    --
    -- @
    -- name="..."
    -- @
    Attribute Text
  | -- | A single element with the given name:
    --
    -- @
    -- <name>...</name>
    -- @
    Element Text
  | -- | A list of elements. When 'wrapper' is present, it names the
    -- containing element and 'item' names each child:
    --
    -- @
    -- <wrapper><item>...</item><item>...</item></wrapper>
    -- @
    --
    -- With no wrapper, each item is emitted directly under the parent:
    --
    -- @
    -- <item>...</item><item>...</item>
    -- @
    List {wrapper :: Maybe Text, item :: Text, nonEmpty :: Bool}
  | -- | A map. When 'wrapper' is present, it names the containing element,
    -- 'entry' names each entry, and 'key' and 'value' name the entries'
    -- children:
    --
    -- @
    -- <wrapper><entry><key>...</key><value>...</value></entry></wrapper>
    -- @
    --
    -- With no wrapper, each entry is emitted directly under the parent:
    --
    -- @
    -- <entry><key>...</key><value>...</value></entry>
    -- @
    Map {wrapper :: Maybe Text, entry :: Text, key :: Text, value :: Text}
  deriving (Show)

fromXMLD :: Config -> Exts.Decl ()
fromXMLD Config {..} =
  instD1 "Data.FromXML" typeName $
    case fields of
      [] -> funD "parseXML" $ var "Prelude.const" `Exts.app` ctorE typeName []
      _ -> funArgsD "parseXML" ["x"] . ctorE typeName $ parseField <$> fields

parseField :: Field -> Exts.Exp ()
parseField Field {presence, structure, sensitive} = case structure of
  -- FIXME: Attributes are currently parsed using the element
  -- parser. Amazonka.Data.XML.childrenOf folds attributes into the
  -- child node list to make this work, but it's a bit hacky.
  Attribute name -> element name
  Element name -> element name
  List {wrapper, item, nonEmpty} ->
    withWrapper wrapper $
      wrapParser presence sensitive $
        (if nonEmpty then var "Data.parseXMLList1" else var "Data.parseXMLList")
          `Exts.app` str item
  Map {wrapper, entry, key, value} ->
    withWrapper wrapper $
      wrapParser presence sensitive $
        Exts.appFun
          (var "Data.parseXMLMap")
          [str entry, str key, str value]
  where
    element name = case presence of
      Optional -> Exts.infixApp (var "x") "Data..@?" (str name)
      Required -> Exts.infixApp (var "x") "Data..@" (str name)

    withWrapper mOuter parser = case mOuter of
      Nothing -> parser `Exts.app` var "x"
      Just outer ->
        Exts.infixApp
          (Exts.infixApp (var "x") "Data..@?" (str outer))
          "Core..!@"
          memptyE
          `bindE` parser
      where
        bindE m = Exts.infixApp m "Prelude.>>="

    wrapParser p s expr = case p of
      Optional -> var "Core.may" `Exts.app` sensitiveParser
      Required -> sensitiveParser
      where
        sensitiveParser
          | s =
              Exts.appFun
                (var "Prelude.fmap")
                [ var "Prelude.fmap" `Exts.app` var "Data.Sensitive",
                  expr
                ]
          | otherwise = expr

toXMLD :: Config -> Exts.Decl ()
toXMLD Config {..} =
  instD1 "Data.ToXML" typeName $
    case fields of
      [] -> funD "toXML" $ var "Prelude.const" `Exts.app` memptyE
      _ ->
        Exts.InsDecl () $
          Exts.FunBind
            ()
            [ Exts.Match
                ()
                (ident "toXML")
                [Exts.PRec () (unqual (ctorId typeName)) [Exts.PFieldWildcard ()]]
                (Exts.UnGuardedRhs () encodeE)
                Exts.noBinds
            ]
  where
    encodeE =
      var "Prelude.mconcat"
        `Exts.app` Exts.listE (encodeField <$> fields)

    encodeField Field {recordSelector, presence, structure} =
      case structure of
        Attribute name ->
          Exts.infixApp (str name) "Data.@@=" (var recordSelector)
        Element name ->
          Exts.infixApp (str name) "Data.@=" (var recordSelector)
        List {wrapper, item} ->
          wrapped wrapper $
            optionalFmap
              (var "Data.toXMLList" `Exts.app` str item)
              (var recordSelector)
        Map {wrapper, entry, key, value} ->
          wrapped wrapper $
            optionalFmap
              (Exts.appFun (var "Data.toXMLMap") [str entry, str key, str value])
              (var recordSelector)
      where
        optionalFmap f x = case presence of
          Optional ->
            var "Data.toXML"
              `Exts.app` Exts.infixApp f "Prelude.<$>" x
          Required -> f `Exts.app` x

        wrapped wrapper expr = case wrapper of
          Nothing -> expr
          Just name -> Exts.infixApp (str name) "Data.@=" expr
