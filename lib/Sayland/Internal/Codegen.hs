{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- | Description : Generate Haskell from Wayland xml protocol files.
--
-- This API is internal, so it is quite messy and is highly unstable
-- You can still use it if you want to implement your own protocols.
module Sayland.Internal.Codegen (module Sayland.Internal.Codegen) where

import Control.Applicative
import Control.Monad
import Data.Bifunctor (bimap, first)
import Data.Binary
import Data.Bits
import Data.Bool
import Data.ByteString qualified as BS
import Data.Char (isAlphaNum, isSpace, toUpper)
import Data.Coerce (coerce)
import Data.Functor
import Data.List (intercalate)
import Data.List qualified as L
import Data.Maybe (fromMaybe, mapMaybe, maybeToList)
import Data.String
import Data.Traversable (for)
import GHC.Generics (Generic)
import GHC.OverloadedLabels (IsLabel (fromLabel))
import Language.Haskell.TH
import Language.Haskell.TH.Quote (QuasiQuoter (quoteExp))
import Language.Haskell.TH.Syntax
import Sayland.Internal.Codegen.Spec qualified as Spec
import Sayland.Internal.Core
import Sayland.Internal.Prelude
import Sayland.Wire

-- Haddock {{{

-- | Haddock text of a description: its summary, with its body in a collapsed section below.
-- Fallback to the @summary@ attribute.
elemDoc :: Maybe Spec.Description -> Maybe String -> Maybe String
elemDoc desc summary = descDoc <|> sentence <$> summary
  where
    descDoc =
      desc >>= \d -> case (sentence <$> d.summary, body d.body) of
        (Just s, Just b) -> Just $ s <> "\n\n==== __Details__\n\n" <> b
        (s, b) -> s <|> b
    body s = if all isSpace s then Nothing else Just . haddockBody $ dedent s

-- | A summary as a sentence, so @create new surface@ becomes @Create new surface.@
sentence :: String -> String
sentence = inline . capitalise . punctuate . L.unwords . L.words
  where
    capitalise (c : cs) = toUpper c : cs
    capitalise [] = []
    punctuate t = if null t || "." `L.isSuffixOf` t then t else t <> "."

-- | The plain text of a description body as Haddock markup.
--
-- Haddock only sees a list after a blank line, and a nested list indented by 4 spaces,
-- while the XML nests lists by 2 spaces without blank lines. So a blank line goes before
-- every list item, and indentation is doubled.
haddockBody :: String -> String
haddockBody = intercalate "\n" . concatMap line . L.lines
  where
    line l =
      let (indent, text) = L.span (== ' ') l
          markup = (indent <> indent) <> inline text
       in if "- " `L.isPrefixOf` text || "* " `L.isPrefixOf` text then ["", markup] else [markup]

-- | Escape a line of text, except that a URL becomes a link and a @\'name\'@ becomes code.
inline :: String -> String
inline = L.unwords . fmap word . L.words
  where
    word w
      | "http://" `L.isPrefixOf` w || "https://" `L.isPrefixOf` w =
          let url = L.dropWhileEnd (`elem` (".,;:)" :: String)) w
           in "<" <> url <> ">" <> escapeHaddock (drop (length url) w)
    word ('\'' : rest)
      | (name@(_ : _), '\'' : after) <- L.span isNameChar rest = "@" <> name <> "@" <> escapeHaddock after
    word w = escapeHaddock w
    isNameChar c = isAlphaNum c || c == '_'

-- | Strip the common indentation the description body inherits from the XML file.
dedent :: String -> String
dedent s = intercalate "\n" $ strip <$> body
  where
    body = L.dropWhileEnd blank . dropWhile blank . L.lines $ concatMap expandTab s
    expandTab c = if c == '\t' then replicate 8 ' ' else [c]
    blank :: [Char] -> Bool = all isSpace
    indent = case filter (not . blank) body of
      [] -> 0
      ls -> L.minimum $ length . takeWhile (== ' ') <$> ls
    strip l = if blank l then "" else drop indent l

-- | Escape Haddock markup. Wayland descriptions are full of bs.
escapeHaddock :: String -> String
escapeHaddock = concatMap $ \c -> if c `elem` ("\\/'\"@<>[]#" :: String) then ['\\', c] else [c]

-- | Attach a Haddock comment to a name defined by the current splice.
docDecl :: Name -> Maybe String -> Q ()
docDecl n = mapM_ (addModFinalizer . putDoc (DeclDoc n))

-- | Attach a Haddock comment to the @i@th argument of a function or constructor.
docArg :: Name -> Int -> Maybe String -> Q ()
docArg n i = mapM_ (addModFinalizer . putDoc (ArgDoc n i))

-- }}}

-- | Defines an enum with its codec and `Show` instance, and for @error@ enums an `ErrorCode` instance.
--
-- > data Enum_wl_shm_format = Enum_wl_shm_format_argb8888 | ... deriving (Eq, Ord)
-- > putEnum_wl_shm_format = putWlUInt . \case Enum_wl_shm_format_argb8888 -> 0; ...
-- > instance IsLabel "argb8888" Enum_wl_shm_format where fromLabel = Enum_wl_shm_format_argb8888
--
-- A bitfield is instead a record of flags:
--
-- > data Enum_wl_seat_capability = Enum_wl_seat_capability {capability_pointer :: Bool, ...} deriving (Eq, Ord, Generic)
mkEnum :: String -> Spec.WlEnum -> Q [Dec]
mkEnum interfaceName enum = do
  docDecl typeName . Just . fromMaybe ("The @" <> enum.name <> "@ enum of @" <> interfaceName <> "@.") $ elemDoc enum.description Nothing
  docDecl putName . Just $ "Put a t'" <> nameBase typeName <> "'."
  docDecl getName . Just $ "Get a t'" <> nameBase typeName <> "'."
  if enum.bitfield then bitfield else plain
  where
    typeName = mkName $ "Enum_" <> interfaceName <> "_" <> enum.name
    putName = mkName $ "put" <> nameBase typeName
    getName = mkName $ "get" <> nameBase typeName
    ty = conT typeName
    entries = [(e.name, e.value) | e <- enum.entries]
    entryCon k = mkName $ nameBase typeName <> "_" <> k

    plain = do
      forM_ enum.entries $ \e -> docDecl (entryCon e.name) (elemDoc e.description e.summary)
      unknown <- newName "unknown"
      let toValue = lamCaseE [match (conP (entryCon k) []) (normalB . litE $ integerL v) [] | (k, v) <- entries]
          fromValue =
            lamCaseE
              $ [match (litP $ integerL v) (normalB [|Right $(conE $ entryCon k)|]) [] | (k, v) <- entries]
              <> [match (conP 'WlUInt [varP unknown]) (normalB [|Left (UnknownEnumValue $(varE unknown))|]) []]
          toString = lamCaseE [match (conP (entryCon k) []) (normalB $ stringE k) [] | (k, _) <- entries]
      decs <-
        sequence
          [ dataD (cxt []) typeName [] Nothing [normalC (entryCon k) [] | (k, _) <- entries] [derivClause (Just StockStrategy) [[t|Eq|], [t|Ord|]]]
          , sigD putName [t|$ty -> WirePut ()|]
          , valD (varP putName) (normalB [|putWlUInt . $toValue|]) []
          , sigD getName [t|WireGet (Either MessageError $ty)|]
          , valD (varP getName) (normalB [|either (Left . BodyTooShort) $fromValue <$> getWlUInt|]) []
          ]
      instances <-
        [d|
          instance Show $ty where
            showsPrec _ = showString . $toString
          |]
      errorInstance <-
        if enum.name /= "error"
          then pure []
          else
            [d|
              instance ErrorCode $ty where
                errorCode = $toValue
              |]
      labels <- concat <$> traverse (\(k, _) -> [d|instance IsLabel $(litT $ strTyLit k) $ty where fromLabel = $(conE $ entryCon k)|]) entries
      pure $ decs <> instances <> errorInstance <> labels

    bitfield = do
      fields <- traverse (newName . ("field_" <>) . fst) entries
      byte <- newName "byte"
      let flagsP = conP typeName (varP <$> fields)
          flagValues = listE [[|bool 0 $(litE $ integerL v) $(varE f)|] | (f, (_, v)) <- zip fields entries]
          flagNames = listE [[|($(stringE k), $(varE f))|] | (f, (k, _)) <- zip fields entries]
          bits = [if v == 0 then [|True|] else [|testBit $(varE byte) $(litE . integerL . round $ logBase (2 :: Float) (fromIntegral v))|] | (_, v) <- entries]
          fromByte = lamE [conP 'WlUInt [varP byte]] $ foldl appE (conE typeName) bits
          toString = lamE [flagsP] [|intercalate " .|. " [flag | (flag, True) <- $flagNames]|]
          field k = varBangType (mkName $ enum.name <> "_" <> k) $ bangType (bang noSourceUnpackedness noSourceStrictness) [t|Bool|]
      decs <-
        sequence
          [ dataD (cxt []) typeName [] Nothing [recC typeName [field k | (k, _) <- entries]] [derivClause (Just StockStrategy) [[t|Eq|], [t|Ord|], [t|Generic|]]]
          , sigD putName [t|$ty -> WirePut ()|]
          , funD putName [clause [flagsP] (normalB [|putWlUInt (sum $flagValues)|]) []]
          , sigD getName [t|WireGet (Either MessageError $ty)|]
          , valD (varP getName) (normalB [|bimap BodyTooShort $fromByte <$> getWlUInt|]) []
          ]
      instances <-
        [d|
          instance Show $ty where
            showsPrec _ = showString . $toString
          |]
      pure $ decs <> instances

-- | Name the Haskell type of an interface: its name with the first letter in uppercase, like @Wl_surface@.
wlFormatter :: String -> String
wlFormatter [] = []
wlFormatter (x : xs) = toUpper x : xs

-- | Generate everything a protocol file defines: for each interface its enums, an empty type named
-- after it (like @Wl_surface@) with its `Interface` instance, and its @Request_*@ and @Event_*@ messages.
-- Also the list of its globals, see `loadGlobals`.
generateProtocol :: FilePath -> Q [Dec]
generateProtocol path = do
  protocol <- readProtocol path
  interfaces <- concat <$> traverse (loadInterface wlFormatter) protocol.interfaces
  globals <- loadGlobals wlFormatter protocol
  pure $ interfaces <> globals

-- | Parse and validate a protocol file, recompiling when it changes. An invalid protocol fails the splice.
readProtocol :: FilePath -> Q Spec.Protocol
readProtocol path = do
  addDependentFile path
  bytes <- runIO $ BS.readFile path
  either (\err -> fail $ "sayland: invalid protocol file " <> path <> ": " <> err) pure $ Spec.parseProtocol bytes

-- | Generate the list of a protocol's globals for `globalTable`, like
-- @type Globals_fifo_v1 = '[Wp_fifo_manager_v1]@.
--
-- Globals are the interfaces that no message of the protocol creates with a @new_id@.
-- @wl_display@ isn't one, as it exists from the start.
loadGlobals :: (String -> String) -> Spec.Protocol -> Q [Dec]
loadGlobals formatter protocol = do
  docDecl name . Just $ "The globals of the @" <> protocol.name <> "@ protocol."
  pure <$> tySynD name [] (foldr (\i is -> [t|$(conT . mkName $ formatter i) : $is|]) [t|'[]|] globals)
  where
    name = mkName $ "Globals_" <> protocol.name
    globals = filter (`notElem` "wl_display" : created) $ (.name) <$> protocol.interfaces
    created =
      [ iface
      | int <- protocol.interfaces
      , msg <- int.requests <> int.events
      , Spec.ArgNewId (Just iface) <- (.argType) <$> msg.args
      ]

-- | Create message types (requests and events).
mkMessages :: (String -> String) -> String -> String -> [Spec.Message] -> Q [Dec]
mkMessages formatter interfaceName prefix events = do
  docDecl (mkName prefix') . Just $ prefix <> "s of the t'" <> formatter interfaceName <> "' interface."
  forM_ events $ \e -> do
    docDecl (conName e) (elemDoc e.description Nothing)
    forM_ (zip [0 ..] e.args) $ \(i, a) ->
      docArg (conName e) i (elemDoc a.description a.summary)
  pure [DataD [] (mkName prefix') [] Nothing constructors []]
  where
    prefix' = prefix <> "_" <> interfaceName
    conName (x :: Spec.Message) = mkName $ prefix' <> "_" <> x.name
    buildBang x = (Bang NoSourceUnpackedness NoSourceStrictness, (argCodec formatter (senderOf prefix) interfaceName x).argTy)
    buildRecord (x :: Spec.Message) = NormalC (conName x) $ buildBang <$> x.args
    constructors = fmap buildRecord events

-- | Let a label stand for each request of an interface, as the object it is sent to already says which interface it is of:
-- @sendMsg surface $ #attach buffer 0 0@.
--
-- The arguments are in the context instead of the instance head, so that they get inferred from the label:
--
-- > instance (a ~ Maybe (TObjectID Wl_buffer), b ~ Int32, c ~ Int32) => IsLabel "attach" (a -> b -> c -> Request_wl_surface) where
-- >   fromLabel = Request_wl_surface_attach
--
-- A label takes the new ID last, so that @newObject@ can fill it in: @newObject compositor #create_surface@.
mkRequestLabels :: (String -> String) -> Spec.Interface -> Q [Dec]
mkRequestLabels formatter int = for int.requests $ \request -> do
  args <- for request.args $ \arg -> (,arg) <$> newName arg.name
  let labelArgs = L.sortOn (isNewId . snd) args
      context = [[t|$(varT v) ~ $(pure (argCodec formatter Client int.name arg).argTy)|] | (v, arg) <- args]
      function = foldr (\(v, _) result -> [t|$(varT v) -> $result|]) (conT $ mkName requestType) labelArgs
      message = foldl' appE (conE . mkName $ requestType <> "_" <> request.name) (varE . fst <$> args)
  instanceD
    (cxt context)
    [t|IsLabel $(litT $ strTyLit request.name) $function|]
    [funD 'fromLabel [clause (varP . fst <$> labelArgs) (normalB message) []]]
  where
    requestType = "Request_" <> int.name
    isNewId arg = case arg.argType of
      Spec.ArgNewId _ -> True
      _ -> False

-- | Let a label stand for each event of an interface, for `Sayland.Object.addObjectHandler`:
-- @addObjectHandler surface #enter $ \\output -> ...@.
--
-- The handler's type is in the context instead of the instance head, so that its arguments get inferred from the label:
--
-- > instance (f ~ (ObjRef Wl_output -> Wayland Client ())) => IsLabel "enter" (EventLabel Wl_surface f) where
-- >   fromLabel = EventLabel $ \handler -> \case
-- >     Event_wl_surface_enter output -> Just (handler output)
-- >     _ -> Nothing
mkEventLabels :: (String -> String) -> Spec.Interface -> Q [Dec]
mkEventLabels formatter int = for int.events $ \event -> do
  args <- for event.args $ \arg -> (,arg) <$> newName arg.name
  f <- newName "f"
  handler <- newName "handler"
  let handlerType = foldr (\(_, arg) result -> [t|$(pure (argCodec formatter Server int.name arg).argTy) -> $result|]) [t|Wayland 'Client ()|] args
      this = match (conP (mkName $ "Event_" <> int.name <> "_" <> event.name) (varP . fst <$> args)) (normalB [|Just $(foldl' appE (varE handler) (varE . fst <$> args))|]) []
      others = [match wildP (normalB [|Nothing|]) [] | length int.events > 1]
  instanceD
    (cxt [[t|$(varT f) ~ $handlerType|]])
    [t|IsLabel $(litT $ strTyLit event.name) (EventLabel $(conT . mkName $ formatter int.name) $(varT f))|]
    [funD 'fromLabel [clause [] (normalB [|EventLabel $ \ $(varP handler) -> $(lamCaseE $ this : others)|]) []]]

-- | Generate the `showMessage` method of a `Message` instance.
mkShow :: String -> String -> String -> [(Word16, Spec.Message)] -> Q [Dec]
mkShow interfaceName prefix prefix2 events =
  mapM (mkShowC . snd) events <&> \m ->
    [ SigD (mkName prefix) (AppT (AppT ArrowT $ ConT ''AnyObjectID) $ AppT (AppT ArrowT $ ConT $ mkName $ prefix2 <> interfaceName) $ ConT ''String)
    , FunD (mkName prefix) $ bool m [Clause [WildP, WildP] (NormalB $ LitE $ StringL $ interfaceName <> "@?") []] (null m)
    ]
  where
    -- showMessage oid (Con a b) = "<interface>@" <> show oid <> ".<message>" <> " { " <> L.intercalate ", " ["a: " <> show a, "b: " <> show b] <> " }"
    -- Messages without arguments get no braces.
    mkShowC :: Spec.Message -> Q Clause
    mkShowC e = do
      oid <- newName "oid"
      vars <- traverse newName argNames
      let header = [|$(stringE $ interfaceName <> "#") <> show (fromAnyObjectID $(varE oid)) <> $(stringE $ "." <> e.name)|]
          field (n, v) = [|$(stringE $ n <> ": ") <> show $(varE v)|]
          fields = [|" { " <> L.intercalate ", " $(listE $ field <$> zip argNames vars) <> " }"|]
      clause [varP oid, conP (mkName $ prefix2 <> interfaceName <> "_" <> e.name) (varP <$> vars)] (normalB $ bool [|$header <> $fields|] header (null argNames)) []
      where
        argNames = (.name) <$> e.args

-- | Generate the `getOpcode` method of a `Message` instance.
mkOpcodeGetter :: String -> String -> String -> [(Word16, Spec.Message)] -> Q [Dec]
mkOpcodeGetter interfaceName prefix prefix2 events =
  mapM mkClause events <&> \m ->
    [ SigD (mkName prefix) (AppT (AppT ArrowT $ ConT $ mkName $ prefix2 <> interfaceName) $ ConT ''Word16)
    , FunD (mkName prefix) $ bool m [Clause [] (NormalB $ AppE (VarE (mkName "error")) $ LitE $ StringL "no events (empty mkEvents output)") []] (null m)
    ]
  where
    mkClause :: (Word16, Spec.Message) -> Q Clause
    mkClause (opcode, msg) = pure $ Clause [ConP (mkName $ prefix2 <> interfaceName <> "_" <> msg.name) [] [WildP | _ <- msg.args]] (NormalB $ LitE $ IntegerL $ fromIntegral opcode) []

-- | Generate the `putMessage` method of a `Message` instance.
mkPut :: (String -> String) -> String -> String -> String -> [(Word16, Spec.Message)] -> Q [Dec]
mkPut formatter interfaceName prefix prefix2 events =
  ( \m ->
      [ SigD (mkName prefix) (AppT (AppT ArrowT $ ConT $ mkName $ prefix2 <> interfaceName) $ AppT (ConT ''WirePut) (TupleT 0))
      , FunD (mkName prefix) $ bool m [Clause [] (NormalB $ AppE (VarE (mkName "error")) $ LitE $ StringL "no events (empty mkEvents output)") []] (null m)
      ]
  )
    <$> traverse mkClause events
  where
    mkClause :: (Word16, Spec.Message) -> Q Clause
    mkClause (_opcode, msg) = do
      putters <- traverse (\a -> (argCodec formatter (senderOf prefix2) interfaceName a).putter) msg.args
      pure
        $ Clause
          [ConP (mkName $ prefix2 <> interfaceName <> "_" <> msg.name) [] $ fmap (VarP . mkName . ("arg_" <>)) argNames]
          (NormalB . foldr (\x acc -> InfixE (Just x) (VarE '(>>)) (Just acc)) (AppE (VarE 'pure) (ConE '())) $ zipWith (\p n -> AppE p (VarE $ mkName $ "arg_" <> n)) putters argNames)
          []
      where
        argNames = (.name) <$> msg.args

-- | Generate the `messageRefs` method of a `Message` instance.
mkRefs :: String -> String -> [(Word16, Spec.Message)] -> Q [Dec]
mkRefs interfaceName prefix2 events = do
  clauses <- traverse (mkClause . snd) events
  pure [FunD 'messageRefs $ bool clauses [Clause [WildP] (NormalB $ ListE []) []] (null clauses)]
  where
    mkClause :: Spec.Message -> Q Clause
    mkClause msg =
      clause
        [conP (mkName $ prefix2 <> interfaceName <> "_" <> msg.name) [maybe wildP (const . varP . mkName $ "arg_" <> a.name) (argRefs a) | a <- msg.args]]
        (normalB [|concat $(listE $ mapMaybe argRefs msg.args)|])
        []

-- | Generate the `getMessage` method of a `Message` instance. An opcode the interface does not have is an `UnknownOpcode`.
mkParser :: (String -> String) -> String -> String -> String -> [(Word16, Spec.Message)] -> Q [Dec]
mkParser formatter interfaceName prefix prefix2 events = do
  opcode <- newName "opcode"
  sequence
    [ sigD name [t|Resolver -> Word16 -> WireGet (Either MessageError $(conT $ mkName $ prefix2 <> interfaceName))|]
    , funD name $ fmap mkClause events <> [clause [wildP, varP opcode] (normalB [|pure (Left (UnknownOpcode $(varE opcode)))|]) []]
    ]
  where
    name = mkName prefix
    -- Every arg is got, then the first error (if any) is the result:
    -- getMessage <opcode> = do
    --   arg1 <- <get arg 1>
    --   arg2 <- <get arg 2>
    --   pure (pure <Constructor> <*> arg1 <*> arg2) -- inner pure and <*> in Either
    mkClause :: (Word16, Spec.Message) -> Q Clause
    mkClause (opcode, msg) = do
      vars <- traverse (const $ newName "arg") msg.args
      let binds = zipWith (\v a -> bindS (varP v) (argCodec formatter (senderOf prefix2) interfaceName a).getter) vars msg.args
          built = foldl' (\acc v -> [|$acc <*> $(varE v)|]) [|pure $(conE con)|] vars
      clause [conP 'Resolver [varP resolveName], litP . integerL $ fromIntegral opcode] (normalB . doE $ binds <> [noBindS [|pure $built|]]) []
      where
        con = mkName $ prefix2 <> interfaceName <> "_" <> msg.name

-- | Create message instances for messages of an interface.
mkMessageInstances :: (String -> String) -> String -> String -> [(Word16, Spec.Message)] -> Q [Dec]
mkMessageInstances formatter interfaceName prefix2 events = do
  put' <- mkPut formatter interfaceName "putMessage" prefix2 events
  get' <- mkParser formatter interfaceName "getMessage" prefix2 events
  let sender' = [FunD 'sender [Clause [WildP] (NormalB . ConE $ if prefix2 == "Request_" then 'Client else 'Server) []]]
  opc' <- mkOpcodeGetter interfaceName "getOpcode" prefix2 events
  show' <- mkShow interfaceName "showMessage" prefix2 events
  refs' <- mkRefs interfaceName prefix2 events
  pure [InstanceD Nothing [] (AppT (ConT ''Message) $ ConT . mkName $ prefix2 <> interfaceName) $ put' <> get' <> opc' <> show' <> sender' <> refs']

-- | Create all definitions for a single interface: its enums, its type, its message types, their `Message` instances,
-- the labels of its requests, and its `Interface` instance.
loadInterface :: (String -> String) -> Spec.Interface -> Q [Dec]
loadInterface formatter int = do
  let iface = mkName $ formatter int.name
  docDecl iface (elemDoc int.description Nothing)

  enums <- concat <$> traverse (mkEnum int.name) int.enums
  messages <-
    concat
      <$> sequence
        [ mkMessages formatter int.name "Request" int.requests
        , mkMessages formatter int.name "Event" int.events
        , mkMessageInstances formatter int.name "Event_" $ zip [0 ..] int.events
        , mkMessageInstances formatter int.name "Request_" $ zip [0 ..] int.requests
        ]
  labels <- (<>) <$> mkRequestLabels formatter int <*> mkEventLabels formatter int
  let ty = conT iface
      event = conT . mkName $ "Event_" <> int.name
      request = conT . mkName $ "Request_" <> int.name
      version = litE . integerL $ toInteger int.version
      wlName = quoteExp wl int.name -- Checked while compiling to not contain NUL.
  interface <-
    [d|
      instance Interface $ty where
        type Event $ty = $event
        type Request $ty = $request
        getInterfaceVersion _ = $version
        getInterfaceName _ = $wlName
      |]
  pure $ DataD [] iface [] Nothing [] [] : enums <> messages <> labels <> interface

-- | Name of the type of an enum argument of the interface with the given name.
-- @enum="iface.name"@ refers to another interface's enum.
enumTypeName :: String -> Spec.EnumRef -> String
enumTypeName intName ref = "Enum_" <> fromMaybe intName ref.interface <> "_" <> ref.name

-- | The name `mkParser` binds the t'Resolver' to, for the getters of object args.
resolveName :: Name
resolveName = mkName "_resolve"

-- | The resolver of the getters of object args.
resolve :: Q Exp
resolve = varE resolveName

-- | The references an @\<arg\>@ with the given name holds, as @[ObjRef ()]@, if it is an object arg.
argRefs :: Spec.Arg -> Maybe (Q Exp)
argRefs arg = case arg.argType of
  Spec.ArgObject True (Just _) -> Just [|coerce (maybeToList $(var))|]
  Spec.ArgObject False (Just _) -> Just [|[coerce $(var)]|]
  _ -> Nothing
  where
    var = varE . mkName $ "arg_" <> arg.name

-- | How an @\<arg\>@ is in Haskell, from the XML: its type, a putter @type -> WirePut ()@,
-- and a getter @WireGet (Either MessageError type)@ that fails on anything the type rules out.
data ArgCodec = ArgCodec {argTy :: Type, putter :: Q Exp, getter :: Q Exp}

-- | Which side sends the messages of a @Request@ or @Event@ prefix.
senderOf :: String -> Perspective
senderOf prefix = if "Request" `L.isPrefixOf` prefix then Client else Server

-- | The t'ArgCodec' of an @\<arg\>@ sent by the given side, of the interface with the given name.
argCodec :: (String -> String) -> Perspective -> String -> Spec.Arg -> ArgCodec
argCodec formatter from intName arg = case arg.argType of
  Spec.ArgInt (Just ref) -> enumCodec ref
  Spec.ArgUInt (Just ref) -> enumCodec ref
  Spec.ArgNewId (Just x) -> ArgCodec (tObject x) [|putWlObjectID . Just . toObjectID|] [|bimap InvalidObjectID (TObjectID . $fromCon) <$> getObjectID|]
  Spec.ArgNewId Nothing -> ArgCodec (AppT (ConT ''WlNewId) fromT) [|putWlNewId|] [|first InvalidNewId <$> getWlNewId|]
  -- Messages carry plain numbers and descriptors but they are wrapped here in wire types.
  -- This is done so that users don't have to coerce all the time, these newtypes only differ in how they are encoded.
  Spec.ArgUInt Nothing | intName == "wl_registry", arg.name == "name" -> mayRunOut ''GlobalName [|\(GlobalName n) -> putWlUInt (WlUInt n)|] [|fmap (\(WlUInt n) -> GlobalName n) <$> getWlUInt|]
  Spec.ArgInt Nothing -> mayRunOut ''Int32 [|putWlInt . WlInt|] [|fmap (\(WlInt i) -> i) <$> getWlInt|]
  Spec.ArgUInt Nothing -> mayRunOut ''Word32 [|putWlUInt . WlUInt|] [|fmap (\(WlUInt w) -> w) <$> getWlUInt|]
  Spec.ArgFixed -> mayRunOut ''WlFixed [|putWlFixed|] [|getWlFixed|]
  Spec.ArgArray -> mayRunOut ''WlArray [|putWlArray|] [|getWlArray|]
  Spec.ArgFd -> ArgCodec (ConT ''Fd) [|putWlFd . WlFd|] [|maybe (Left MissingFd) (\(WlFd fd) -> Right fd) <$> getWlFd|]
  Spec.ArgString True -> ArgCodec (ConT ''WlString) [|putWlString|] [|first InvalidString <$> getWlString|]
  Spec.ArgString False -> ArgCodec (ConT ''WlText) [|putWlString . Just|] [|(maybe (Left NullString) Right <=< first InvalidString) <$> getWlString|]
  Spec.ArgObject True (Just x) -> ArgCodec (AppT (ConT ''Maybe) $ tRef x) [|putWlObjectID . fmap toObjectID|] [|(traverse ($resolve . TObjectID) <=< first BodyTooShort) <$> getWlObjectID|]
  Spec.ArgObject False (Just x) -> ArgCodec (tRef x) [|putWlObjectID . Just . toObjectID|] [|($resolve . TObjectID <=< first InvalidObjectID) <$> getAnyObjectID|]
  Spec.ArgObject True Nothing -> mayRunOut ''WlObjectID [|putWlObjectID|] [|getWlObjectID|]
  Spec.ArgObject False Nothing -> ArgCodec (ConT ''AnyObjectID) [|putWlObjectID . Just|] [|first InvalidObjectID <$> getAnyObjectID|]
  where
    enumCodec ref = let n = enumTypeName intName ref in ArgCodec (ConT $ mkName n) (varE . mkName $ "put" <> n) (varE . mkName $ "get" <> n)
    tObject = AppT (ConT ''TObjectID) . ConT . mkName . formatter
    tRef = AppT (ConT ''ObjRef) . ConT . mkName . formatter
    -- A @new_id@ is in the range of the side that sends it.
    (fromCon, fromT) = case from of
      Client -> (conE 'FromClient, PromotedT 'Client)
      Server -> (conE 'FromServer, PromotedT 'Server)
    -- A getter that can only run out of bytes.
    mayRunOut ty p g = ArgCodec (ConT ty) p [|first BodyTooShort <$> $g|]

-- vim: foldmethod=marker
