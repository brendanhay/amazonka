{-# LANGUAGE ApplicativeDo #-}

module Gen.AST.Data
  ( serviceData,
    operationData,
    shapeData,
    waiterData,
  )
where

import Control.Comonad (extract)
import qualified Control.Lens as Lens
import qualified Control.Monad.Trans.State as State
import qualified Data.ByteString.Char8 as ByteString.Char8
import qualified Data.Char as Char
import qualified Data.HashMap.Strict as HashMap
import qualified Data.List as List
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text.Encoding
import qualified Data.Text.Lazy as Text.Lazy
import Gen.AST.Data.Field
import Gen.AST.Data.Instance
import Gen.AST.Data.Syntax as Syntax
import qualified Gen.Output.Instance.Body as Body
import qualified Gen.Output.Instance.Hashable as Hashable
import qualified Gen.Output.Instance.Headers as Headers
import qualified Gen.Output.Instance.Json as Json
import qualified Gen.Output.Instance.NFData as NFData
import qualified Gen.Output.Instance.Path as Path
import qualified Gen.Output.Instance.Presence as Presence
import qualified Gen.Output.Instance.Query as Query
import qualified Gen.Output.Instance.Xml as Xml
import qualified Gen.Output.Instance.Xml.ToElement as XmlToElement
import qualified Gen.Output.Operation.AWSRequest as AWSRequest
import Gen.Prelude
import Gen.Protocol (Names (..))
import Gen.Types hiding (method)
import qualified Language.Haskell.Exts as Exts
import Language.Haskell.Exts.Pretty (Pretty)

operationData ::
  (HasMetadata a Identity) =>
  Config ->
  a ->
  Operation Identity Ref (Pager Id) ->
  Either String (Operation Identity SData (Pager Id))
operationData cfg m o = do
  (xa, x) <- struct (xr ^. refAnn)
  (ya, y) <- struct (yr ^. refAnn)

  let (xd, xs) = prodData m xa x
      (yd, ys) = prodData m ya y

  xis <- addInstances xa xs <$> requestInsts m (_opName o) h xr xs

  let requestFunction = method <> format
        where
          method = methodToText $ _method h
          format =
            case (mapMaybe fromInstance xis, _method h, m ^. protocol) of
              (f : _, _, _) -> f
              ([], POST, Query) -> "Query"
              ([], POST, EC2) -> "Query"
              _ -> ""
          fromInstance = \case
            ToBody {} -> Just "Body"
            ToJSON {} -> Just "JSON"
            ToElement {} -> Just "XML"
            _ -> Nothing

      responseReceiver
        | null ys = AWSRequest.ReceiveNull
        | isShared . extract $ yr ^. refAnn,
          all fieldBody ys = case m ^. protocol of
            APIGateway -> AWSRequest.ReceiveJsonAll
            JSON -> AWSRequest.ReceiveJsonAll
            RestJSON -> AWSRequest.ReceiveJsonAll
            EC2 -> AWSRequest.ReceiveXmlAll wrapper
            Query -> AWSRequest.ReceiveXmlAll wrapper
            RestXML -> AWSRequest.ReceiveXmlAll wrapper
        -- FIXME: take method into account for responses, such as HEAD
        -- etc, particuarly when the body might be totally empty.
        | hasStreamingBody =
            AWSRequest.ReceiveStreamingBody responseFieldParsers
        | any fieldLitPayload ys =
            AWSRequest.ReceiveBytes responseFieldParsers
        | -- Check if we should parse wrapped XML before considering
          -- ReceiveEmpty, because fieldBody is false for fields
          -- parsed from within wrapped XML.
          isXml && isJust wrapper =
            AWSRequest.ReceiveXml wrapper responseFieldParsers
        | -- Then check for responses that don't use the field body,
          -- to avoid trying to `receiveXml` on API calls where AWS
          -- might send us an empty body.
          not $ any fieldBody ys =
            AWSRequest.ReceiveEmpty responseFieldParsers
        | -- Finally, check for unwrapped XML, parsed fieldwise.
          isXml && isNothing wrapper =
            AWSRequest.ReceiveXml wrapper responseFieldParsers
        | isJson =
            AWSRequest.ReceiveJson responseFieldParsers
        | otherwise =
            error "Gen.AST.Data.operationData(responseReceiver): don't know how to parse"
        where
          wrapper = yr ^. refResultWrapper

          isJson = case m ^. protocol of
            APIGateway -> True
            JSON -> True
            RestJSON -> True
            EC2 -> False
            Query -> False
            RestXML -> False

          isXml = case m ^. protocol of
            APIGateway -> False
            JSON -> False
            RestJSON -> False
            EC2 -> True
            Query -> True
            RestXML -> True

      responseFieldParsers =
        ys <&> \f ->
          let name = memberName p Output f
           in case fieldLocation f of
                Just Headers -> AWSRequest.ResponseFieldHeader $
                  case _fieldType f of
                    TMap {} ->
                      AWSRequest.HeaderMap name
                    TMaybe {} ->
                      AWSRequest.HeaderSingle name Presence.Optional
                    _ ->
                      AWSRequest.HeaderSingle name Presence.Required
                Just StatusCode -> AWSRequest.ResponseFieldStatus
                Just Body
                  | hasStreamingBody ->
                      AWSRequest.ResponseFieldBody AWSRequest.PureBody
                  | fieldLit f && fieldIsParam f ->
                      AWSRequest.ResponseFieldBody AWSRequest.PureBody
                  | fieldLit f && not (fieldIsParam f) ->
                      AWSRequest.ResponseFieldBody AWSRequest.PureCoercedBody
                  | f ^. fieldPayload ->
                      AWSRequest.ResponseFieldBody $ case p of
                        JSON -> AWSRequest.JsonBody
                        RestJSON -> AWSRequest.JsonBody
                        APIGateway -> AWSRequest.JsonBody
                        RestXML -> AWSRequest.XmlBody
                        Query -> AWSRequest.XmlBody
                        EC2 -> AWSRequest.XmlBody
                Nothing
                  | hasStreamingBody ->
                      AWSRequest.ResponseFieldBody AWSRequest.PureBody
                _ -> case p of
                  JSON -> AWSRequest.ResponseFieldJson $ jsonField p Output f
                  RestJSON -> AWSRequest.ResponseFieldJson $ jsonField p Output f
                  APIGateway -> AWSRequest.ResponseFieldJson $ jsonField p Output f
                  RestXML -> AWSRequest.ResponseFieldXml $ xmlField p Output f
                  Query -> AWSRequest.ResponseFieldXml $ xmlField p Output f
                  EC2 -> AWSRequest.ResponseFieldXml $ xmlField p Output f

      hasStreamingBody = any fieldStream ys

  idempotencyTokenLensName <-
    case List.filter (Lens.view (fieldRef . refIdempotencyToken)) xs of
      [] -> pure Nothing
      [f]
        | _fieldType f == TMaybe (TLit Text) -> pure (Just (fieldLens f))
        | otherwise ->
            Left $
              mconcat
                [ "Idempotency token field '",
                  Text.unpack (memberId (_fieldId f)),
                  "' in operation '",
                  Text.unpack (memberId (identifier xr)),
                  "' is not of type (Maybe Text)"
                ]
      fs ->
        Left $
          "Multiple idempotency token fields in operation '"
            ++ Text.unpack (memberId (identifier xr))
            ++ "': "
            ++ List.intercalate ", " (map (Text.unpack . memberId . _fieldId) fs)

  let cls =
        pp Print $
          AWSRequest.instanceD
            AWSRequest.Config
              { requestType = identifier xr,
                -- Lookup a specific operationPlugins key before checking
                -- for the wildcard.
                requestOperationPlugins =
                  fromMaybe [] $
                    (cfg ^. operationPlugins . Lens.at (identifier xr))
                      <|> (cfg ^. operationPlugins . Lens.at (mkId "*")),
                requestFunction,
                responseType = identifier yr,
                responseReceiver,
                serviceConfig = m ^. serviceConfig,
                idempotencyTokenLensName
              }
  mpage <- fmap (pp Print . pagerD xn) <$> pagerFields m o

  let yis' = renderInsts p yn (responseInsts ys)
      xis' =
        maybe id (HashMap.insert "AWSPager") mpage
          . HashMap.insert "AWSRequest" cls
          $ renderInsts p xn xis

  pure $!
    o
      { _opInput = Identity $ Prod (xa & relShared .~ 0) xd xis',
        _opOutput = Identity $ Prod ya yd yis'
      }
  where
    struct (a :< Struct s) = Right (a, s)
    struct _s =
      Left $
        "Unexpected non-struct shape for operation "
          ++ Text.unpack (memberId xn)

    p = m ^. protocol
    h = o ^. opHttp

    xr = o ^. opInput . _Identity
    yr = o ^. opOutput . _Identity

    xn = identifier xr
    yn = identifier yr

shapeData ::
  (HasMetadata a Identity) =>
  a ->
  Shape Solved ->
  Maybe SData
shapeData m (a :< s) = case s of
  _ | s ^. infoException -> Just (errorData m a (s ^. info))
  Enum i vs -> Just (sumData a i vs)
  Struct st ->
    let (d, fs) = prodData m a st
        is = renderInsts p (a ^. annId) (addInstances a fs (shapeInsts p r fs))
     in Just (Prod a d is)
  _ -> Nothing
  where
    p = m ^. protocol
    r = a ^. relMode

addInstances :: (TypeOf a) => a -> [Field] -> [Inst] -> [Inst]
addInstances s fs =
  cons isHashable (IsHashable fs)
    . cons isNFData (IsNFData fs)
  where
    cons predicate x
      | predicate s = (x :)
      | otherwise = id

errorData ::
  (HasMetadata a Identity) =>
  a ->
  Solved ->
  Info ->
  SData
errorData m s i = Fun mk
  where
    mk =
      Fun'
        p
        help
        (pp None (errorS p))
        (pp Print (errorD m p status code))
        mempty

    help =
      flip fromMaybe (i ^. infoDocumentation)
        . fromString
        $ "Prism for " ++ Text.unpack (memberId n) ++ "' errors."

    status = i ^? infoError . Lens._Just . errStatus
    code = fromMaybe (memberId n) (i ^. infoError . Lens._Just . errCode)

    p = Text.cons '_' (typeId n)
    n = s ^. annId

sumData ::
  Solved ->
  Info ->
  HashMap Id Text ->
  SData
sumData s i vs = Sum s mk
  where
    mk =
      Sum'
        (typeId n)
        (i ^. infoDocumentation)
        (pp Print datatype)
        ctor
        branches

    datatype =
      Exts.DataDecl
        ()
        (Exts.NewType ())
        Nothing
        (Exts.DHead () (ident (typeId n)))
        [conD newt]
        []

    newt =
      Exts.RecDecl
        ()
        (ident ctor)
        [ Exts.FieldDecl () [ident ("from" <> typeId n)] (tycon "Data.Text")
        ]

    -- Sometimes the values share a name with a type, so we prime the
    -- data constructor to avoid clashes.
    ctor = ((<> "'") . typeId) n

    branches = vs & kvTraversal %~ first (branchId (s ^. annPrefix))

    n = s ^. annId

prodData ::
  (HasMetadata a Identity) =>
  a ->
  Solved ->
  StructF (Shape Solved) ->
  (Prod, [Field])
prodData m s st = (mk, fields)
  where
    mk = Prod' {..}
      where
        _prodName = typeId n
        _prodDoc = st ^. infoDocumentation
        _prodDecl = declaration
        _prodBootDecl = bootDeclaration
        _prodCtor = mkCtor
        _prodLenses = map mkLens fields
        _prodDeps = dependencies

    declaration =
      Text.Lazy.unlines
        [ datatype,
          "    {",
          Text.Lazy.unlines selectors,
          "    } " <> derivings
        ]

    bootDeclaration =
      Text.Lazy.unlines $ [decl] ++ derivedInsts ++ instInsts
      where
        decl =
          pp None $
            Exts.DataDecl
              ()
              (Exts.DataType ())
              Nothing
              (Exts.DHead () (ident (typeId n)))
              []
              []

        -- Instance declarations for instances we derive in the real .hs file.
        derives = derivingOf s
        derivedInsts =
          map
            ( \h ->
                pp None $
                  Exts.InstDecl
                    ()
                    Nothing
                    ( Exts.IRule () Nothing Nothing $
                        Exts.IHApp () h (Exts.TyCon () . unqual $ typeId n)
                    )
                    Nothing
            )
            (mapMaybe deriveInstHead derives)

        -- Instance declarations which are generated from the Inst data type
        insts =
          addInstances s fields $
            shapeInsts (m ^. protocol) (s ^. relMode) fields
        instInsts =
          map
            (\inst -> pp None $ instD (instToQualifiedText inst) n Nothing)
            insts

    datatype =
      pp None $
        Exts.DataDecl
          ()
          (Exts.DataType ())
          Nothing
          (Exts.DHead () (ident (typeId n)))
          [recordD m n []]
          []

    selectors =
      case fields of
        x : xs -> selector False x : map (selector True) xs
        [] -> []
      where
        selector comma f =
          annotate f
            <> "    "
            <> (if comma then ", " else "")
            <> pp None (Exts.FieldDecl () [ident (fieldSelector f)] (Syntax.internal m f))

        annotate f =
          maybe mempty (renderHaddock True 4) $
            f ^. fieldRef . refDocumentation

    derivings =
      pp None $
        Exts.Deriving () Nothing $
          map (Exts.IRule () Nothing Nothing) $
            mapMaybe deriveInstHead $
              derivingOf s

    deriveInstHead :: Derive -> Maybe (Exts.InstHead ())
    deriveInstHead d = do
      name <- derivingName d
      pure $ Exts.IHCon () $ unqual $ ("Prelude." <>) $ Text.pack name

    fields :: [Field]
    fields = mkFields m s st

    mkLens :: Field -> Fun
    mkLens f =
      Fun'
        (fieldLens f)
        (fieldHelp f)
        (pp None (lensS m (s ^. annType) f))
        (pp None (lensD n f))
        (Text.Lazy.fromStrict (fieldSelector f))

    mkCtor :: Fun
    mkCtor =
      Fun'
        (smartCtorId n)
        mkHelp
        (addParamComments fields (pp None (ctorS m n fields)))
        (pp Print (ctorD n fields))
        mempty

    mkHelp :: Help
    mkHelp =
      Help $
        "Create a value of '"
          <> typeId n
          <> "' with all optional fields omitted."

    -- FIXME: dirty hack to render smart ctor parameter haddock comments.
    addParamComments :: [Field] -> Rendered -> Rendered
    addParamComments fs =
      Text.Lazy.replace " :: " "\n    :: "
        . Text.Lazy.intercalate "\n    -> "
        . zipWith rel ps
        . map Text.Lazy.strip
        . Text.Lazy.splitOn "->"
      where
        rel Nothing t = t
        rel (Just p) t = t <> " -- ^ '" <> Text.Lazy.fromStrict (fieldSelector p) <> "'"

        ps = map Just (filter fieldIsParam fs) ++ repeat Nothing

    dependencies = foldMap (go . _fieldType) fields
      where
        go :: TType -> Set.Set Text
        go = \case
          TType x _ -> tTypeDep x
          TLit _ -> Set.empty
          TNatural -> Set.empty
          TStream -> Set.empty
          TMaybe x -> go x
          TSensitive x -> go x
          TList x -> go x
          TList1 x -> go x
          TMap k v -> go k <> go v

        tTypeDep :: Text -> Set.Set Text
        tTypeDep x =
          if stripped /= typeId n
            then Set.singleton stripped
            else Set.empty
          where
            stripped = fromMaybe x $ Text.stripPrefix "(Maybe " =<< Text.stripSuffix ")" x

    n = s ^. annId

renderInsts :: Protocol -> Id -> [Inst] -> HashMap Text Text.Lazy.Text
renderInsts p typeName = HashMap.fromList . map go
  where
    go i = (instToText i, pp Print (render i))

    render = \case
      FromXML fs ->
        Xml.fromXMLD Xml.Config {typeName, fields = xmlField p Output <$> fs}
      FromJSON fs ->
        Json.fromJSOND
          Json.Config
            { typeName,
              fields = jsonField p Output <$> fs,
              payloadSelector = fieldSelector <$> List.find _fieldPayload fs
            }
      ToXML fs ->
        Xml.toXMLD Xml.Config {typeName, fields = xmlField p Input <$> fs}
      ToElement namespaceUri root ->
        XmlToElement.toElementD
          XmlToElement.Config
            { typeName,
              localName = case root of
                Left localName -> localName
                Right f -> memberName p Input f,
              namespaceUri,
              fieldSelector = case root of
                Left _ -> Nothing
                Right f -> Just (fieldSelector f)
            }
      ToJSON fs ->
        Json.toJSOND
          Json.Config
            { typeName,
              fields = jsonField p Input <$> fs,
              payloadSelector = fieldSelector <$> List.find _fieldPayload fs
            }
      ToQuery ps ->
        Query.toQueryD
          Query.Config
            { typeName,
              parameters = queryParameter <$> ps
            }
      ToHeaders hs ->
        Headers.toHeadersD
          Headers.Config
            { typeName,
              headers = header <$> hs
            }
      ToPath es ->
        Path.toPathD
          Path.Config
            { typeName,
              segments = pathSegment <$> es
            }
      ToBody f ->
        Body.toBodyD
          Body.Config
            { typeName,
              recordSelector = fieldSelector f
            }
      IsHashable fs ->
        Hashable.hashableD
          Hashable.Config
            { typeName,
              recordSelectors = fieldSelector <$> fs
            }
      IsNFData fs ->
        NFData.nfDataD
          NFData.Config
            { typeName,
              recordSelectors = fieldSelector <$> fs
            }

    queryParameter ::
      Either (Text, Maybe Text) Field -> Query.Parameter
    queryParameter = \case
      Left (key, value) -> Query.Constant {key, value}
      Right f ->
        Query.Member
          { recordSelector = fieldSelector f,
            presence =
              if fieldMaybe f
                then Presence.Optional
                else Presence.Required,
            shape =
              case inputNames p f of
                NName name -> Query.Scalar name
                NList wrapper item -> Query.List wrapper item
                NMap wrapper entry key value ->
                  Query.Map wrapper entry key value
          }

    header :: Either (Text, Text) Field -> Headers.Header
    header = \case
      Left (key, value) -> Headers.Constant {key, value}
      Right f ->
        Headers.Member
          { headerName = memberName p Input f,
            recordSelector = fieldSelector f
          }

    pathSegment :: Either Text Field -> Path.Segment
    pathSegment = \case
      Left text -> Path.Literal text
      Right f -> Path.Variable {recordSelector = fieldSelector f}

jsonField :: Protocol -> Direction -> Field -> Json.Field
jsonField p direction f =
  Json.Field
    { objectKey = memberName p direction f,
      recordSelector = fieldSelector f,
      presence =
        if fieldMaybe f
          then Presence.Optional
          else Presence.Required,
      monoidal = fieldMonoid f
    }

xmlField :: Protocol -> Direction -> Field -> Xml.Field
xmlField p direction f =
  Xml.Field
    { recordSelector = fieldSelector f,
      presence =
        if fieldMaybe f
          then Presence.Optional
          else Presence.Required,
      structure =
        case names f of
          NMap wrapper entry key value ->
            Xml.Map {wrapper, entry, key, value}
          NList wrapper item ->
            Xml.List
              { wrapper,
                item,
                nonEmpty = fieldList1 f
              }
          NName name
            | f ^. fieldRef . refXMLAttribute -> Xml.Attribute name
            | otherwise -> Xml.Element name,
      sensitive = fieldSensitive f
    }
  where
    names = case direction of
      Input -> inputNames p
      Output -> outputNames p

serviceData ::
  (HasMetadata a Identity) =>
  a ->
  Retry ->
  Fun
serviceData m r = mk
  where
    mk =
      Fun'
        (m ^. serviceConfig)
        help
        (pp None (serviceS m))
        (pp Print (serviceD m r))
        mempty

    help =
      Help $
        "API version @"
          <> (m ^. apiVersion)
          <> "@ of the "
          <> (m ^. serviceFullName)
          <> " configuration."

waiterData ::
  (HasMetadata a Identity) =>
  a ->
  HashMap Id (Operation Identity Ref b) ->
  Id ->
  Waiter Id ->
  Either String WData
waiterData m os n w = do
  o <- note (missingErr key (HashMap.map _opName os)) $ HashMap.lookup key os
  wf <- waiterFields m o w
  let c =
        Fun'
          (smartCtorId n)
          help
          (pp None (waiterS n wf))
          (pp Print (waiterD n wf))
          mempty

  pure $! WData (typeId n) (_opName o) c
  where
    missingErr i xs =
      "Missing operation "
        ++ Text.unpack (memberId i)
        ++ " when rendering waiter "
        ++ ", possible matches: "
        ++ partial i xs

    help =
      Help $
        "Polls 'Amazonka."
          <> (m ^. serviceAbbrev)
          <> "."
          <> typeId key
          <> "' every "
          <> fromString (show (_waitDelay w))
          <> " seconds until a "
          <> "successful state is reached. An error is returned after "
          <> fromString (show (_waitAttempts w))
          <> " failed checks."

    key = _waitOperation w

waiterFields ::
  (HasMetadata a Identity) =>
  a ->
  Operation Identity Ref b ->
  Waiter Id ->
  Either String (Waiter Field)
waiterFields m o = Lens.traverseOf (waitAcceptors . Lens.each) go
  where
    out = o ^. opOutput . _Identity . refAnn

    go :: Accept Id -> Either String (Accept Field)
    go x = do
      n <- traverse (notation m out) (x ^. acceptArgument)
      pure $! x & acceptArgument .~ n

pagerFields ::
  (HasMetadata a Identity) =>
  a ->
  Operation Identity Ref (Pager Id) ->
  Either String (Maybe (Pager Field))
pagerFields m o = traverse go (o ^. opPager)
  where
    inp = o ^. opInput . _Identity . refAnn
    out = o ^. opOutput . _Identity . refAnn

    go :: Pager Id -> Either String (Pager Field)
    go = \case
      Only t -> Only <$> token t
      Next ks t -> Next <$> traverse (notation m out) ks <*> token t
      Many k ts -> Many <$> notation m out k <*> traverse token ts

    token :: Token Id -> Either String (Token Field)
    token (Token x y) =
      Token
        <$> notation m inp x
        <*> notation m out y

notation ::
  (HasMetadata a Identity) =>
  a ->
  Shape Solved ->
  Notation Id ->
  Either String (Notation Field)
notation m = go
  where
    go :: Shape Solved -> Notation Id -> Either String (Notation Field)
    go s = \case
      Access ks -> Access <$> deref ks
      IsEmptyList ks -> NonEmptyList <$> deref ks
      NonEmptyList ks -> NonEmptyList <$> deref ks
      NonEmptyText k -> NonEmptyText <$> key s k
      Choice x y -> Choice <$> go s x <*> go s y
      where
        deref ks =
          flip State.evalStateT s . forM ks $ \x -> do
            k <- State.get >>= lift . (`key` x)
            State.put (skip (shape k))
            pure k

    key :: Shape Solved -> Key Id -> Either String (Key Field)
    key s = \case
      Key n -> Key <$> field' n s
      Each n -> Each <$> field' n s
      Last n -> Last <$> field' n s

    field' :: Id -> Shape Solved -> Either String Field
    field' n = \case
      a :< Struct st ->
        note (missingErr n (identifier a) (HashMap.keys (st ^. members)))
          . List.find ((n ==) . _fieldId)
          $ mkFields m a st
      _ -> Left (descendErr n)

    shape :: Key Field -> Shape Solved
    shape =
      Lens.view (fieldRef . refAnn) . \case
        Key f -> f
        Each f -> f
        Last f -> f

    skip :: Shape a -> Shape a
    skip = \case
      _ :< List x -> x ^. listItem . refAnn
      _ :< Map x -> x ^. mapValue . refAnn
      x -> x

    missingErr a b xs =
      "Unable to find "
        ++ Text.unpack (memberId a)
        ++ " in members of "
        ++ Text.unpack (memberId b)
        ++ " "
        ++ show xs

    descendErr n =
      "Unable to descend into nested reference "
        ++ Text.unpack (memberId n)

data PP
  = Print
  | None
  deriving stock (Eq)

pp :: (Pretty a) => PP -> a -> Rendered
pp i d = Text.Lazy.fromStrict (Text.Encoding.decodeUtf8 printed)
  where
    printed =
      ByteString.Char8.dropWhile Char.isSpace . ByteString.Char8.pack $
        Exts.prettyPrintStyleMode style mode d

    style =
      Exts.style
        { Exts.mode = Exts.PageMode,
          Exts.lineLength = 80,
          Exts.ribbonsPerLine = 1.5
        }

    mode = case i of
      Print -> Exts.defaultMode
      None ->
        Exts.defaultMode
          { Exts.layout = Exts.PPNoLayout,
            Exts.spacing = False
          }
