module Gen.Output.Instance.Xml.ToElement
  ( Config (..),
    toElementD,
  )
where

import Gen.AST.Data.Syntax (funD, ident, instD1, str, unqual, var)
import Gen.Prelude
import Gen.Types.Id (Id, ctorId)
import qualified Language.Haskell.Exts as Exts

data Config = Config
  { -- | Name of the data type we're generating the instance for.
    typeName :: Id,
    localName :: Text,
    namespaceUri :: Maybe Text,
    -- | Record selector whose value becomes the element content. When
    -- 'Nothing', the whole record's 'Data.ToXML' instance is used.
    fieldSelector :: Maybe Text
  }
  deriving (Show)

-- | Render a 'Data.ToElement' instance.
--
-- When 'fieldSelector' is 'Nothing', the whole record is used as the
-- element content:
--
-- @
-- instance Data.ToElement TestFunction where
--   toElement =
--     Data.mkElement
--       "{http://cloudfront.amazonaws.com/doc/2020-05-31/}TestFunctionRequest"
-- @
--
-- When 'fieldSelector' names a record selector, only that field is
-- used as the element content:
--
-- @
-- instance Data.ToElement PutBucketInventoryConfiguration where
--   toElement PutBucketInventoryConfiguration' {..} =
--     Data.mkElement
--       "{http://s3.amazonaws.com/doc/2006-03-01/}InventoryConfiguration"
--       inventoryConfiguration
-- @
toElementD :: Config -> Exts.Decl ()
toElementD Config {..} =
  instD1 "Data.ToElement" typeName $ case fieldSelector of
    Nothing ->
      funD "toElement" $
        Exts.appFun (var "Data.mkElement") [str (qualify localName)]
    Just selector ->
      Exts.InsDecl () $
        Exts.FunBind
          ()
          [ Exts.Match
              ()
              (ident "toElement")
              [Exts.PRec () (unqual (ctorId typeName)) [Exts.PFieldWildcard ()]]
              ( Exts.UnGuardedRhs () $
                  Exts.appFun
                    (var "Data.mkElement")
                    [str (qualify localName), var selector]
              )
              Exts.noBinds
          ]
  where
    -- Render the local name in Clark notation: {namespace-uri}local-name.
    qualify name
      | Just x <- namespaceUri = mconcat ["{", x, "}", name]
      | otherwise = name
