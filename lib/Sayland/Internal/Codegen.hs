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
import Data.Char (isSpace, toUpper)
import Data.Functor
import Data.List (intercalate)
import Data.List qualified as L
import Data.Maybe (catMaybes, fromMaybe)
import Data.Proxy
import Data.String
import GHC.Generics (Generic)
import GHC.TypeError (Unsatisfiable)
import Language.Haskell.TH
import Language.Haskell.TH.Quote (QuasiQuoter (quoteExp))
import Language.Haskell.TH.Syntax
import Sayland.Internal.Codegen.Spec qualified as Spec
import Sayland.Internal.Core
import Sayland.Internal.Prelude
import Sayland.Wire
import Text.Show qualified

-- | Interfaces created by a @new_id@ argument somewhere in this protocol.
createdInterfaces :: Spec.Protocol -> [String]
createdInterfaces p =
  [ iface
  | int <- p.interfaces
  , msg <- int.requests <> int.events
  , Spec.ArgNewId (Just iface) <- (.argType) <$> msg.args
  ]

-- | Whether an interface has a usable 'Object' instance. I.e it exists, and it isn't an 'Unsatisfiable' placeholder.
-- Also throw error if an object is `Unsatisfiable` but the global instance of it isn't.
isImplemented :: Name -> Q Bool
isImplemented ty =
  reifyInstances ''Object [ConT ty] >>= \case
    [InstanceD _ ctx _ _]
      | any isUnsatisfiable ctx -> do
          hasGlobal <- isInstance ''Global [ConT ty]
          unless hasGlobal
            . fail
            $ "sayland: "
            <> nameBase ty
            <> " is a global with an Unsatisfiable `Object` instance. declare the same for `Global`."
          pure False
      | otherwise -> pure True
    _ -> pure False
  where
    isUnsatisfiable (AppT (ConT n) _) = n == ''Unsatisfiable
    isUnsatisfiable _ = False

-- | Generates the table for the given protocol, using formatter to format
-- interface type names - as they are to be defined by the user. Only globals are
-- listed: an interface created by a @new_id@ is not registry-bindable. Also emits
-- the `Global` instances for those globals whose only field is @wlid@.
generateProtocolTable :: Spec.Protocol -> (String -> String) -> Q [Dec]
generateProtocolTable p formatter = do
  let names = (.name) <$> p.interfaces
      tname = mkName $ p.name <> "Table"
  implementedGlobals <-
    let
      created = createdInterfaces p
      globals = filter (\n -> n /= "wl_display" && n `notElem` created) names
     in
      filterM (\n -> lookupTypeName (formatter n) >>= maybe (pure False) isImplemented) globals
  instances <- concat <$> traverse globalInstance implementedGlobals
  defs <- traverse entry implementedGlobals
  docDecl tname . Just $ "The implemented globals of the @" <> p.name <> "@ protocol, to advertise and bind."
  pure
    $ instances
    <> [ SigD tname (ConT ''ProtocolTable)
       , ValD (VarP tname) (NormalB $ ListE defs) []
       ]
  where
    globalInstance n =
      lookupTypeName (formatter n) >>= \case
        Just ty -> deriveGlobal ty
        Nothing -> fail $ "sayland: protocol declares global `" <> n <> "` but no type `" <> formatter n <> "` is in scope."
    entry x = do
      oid <- newName "oid"
      pure
        $ TupE
          [ Just $ AppE (VarE 'getInterfaceName) (proxy x)
          , -- InterfaceEntry <version> <constructor>
            Just
              $ AppE
                (AppE (ConE 'InterfaceEntry) (AppE (VarE 'getInterfaceVersion) (proxy x)))
              $ LamE [VarP oid]
              $ AppE (AppE (VarE '(<$>)) (ConE 'SomeObject))
              $ SigE
                (AppE (VarE 'global) (AppE (ConE 'TObjectID) (VarE oid)))
                (AppT (ConT ''IO) (ConT . mkName $ formatter x))
          ]
    proxy x = SigE (ConE 'Proxy) (AppT (ConT ''Proxy) (ConT . mkName $ formatter x))

-- Haddock {{{

-- | Haddock text of a description, its summary as the first paragraph. Fallback to the @summary@ attribute.
elemDoc :: Maybe Spec.Description -> Maybe String -> Maybe String
elemDoc desc summary = escapeHaddock <$> (descDoc <|> oneLine <$> summary)
  where
    descDoc =
      desc >>= \d -> case catMaybes [oneLine <$> d.summary, nonBlank $ dedent d.body] of
        [] -> Nothing
        ps -> Just $ intercalate "\n\n" ps
    oneLine = L.unwords . L.words
    nonBlank s = if all isSpace s then Nothing else Just s

-- | Strip the common indentation the description body inherits from the XML file.
dedent :: String -> String
dedent s = intercalate "\n" $ strip <$> body
  where
    body = L.dropWhileEnd blank . dropWhile blank $ L.lines s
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

-- | @instance Global T@, for globals whose only field is @wlid@ the default
-- method coerces the id. Reports warns for globals that need to be handwritten.
deriveGlobal :: Name -> Q [Dec]
deriveGlobal ty = do
  (_cn, fields) <- soleRecordCon ty
  case fields of
    [("wlid", _)] -> pure [InstanceD Nothing [] (AppT (ConT ''Global) (ConT ty)) []]
    fs
      | "wlid" `notElem` fmap fst fs ->
          fail $ "sayland: " <> nameBase ty <> " has no `wlid` field"
      | otherwise -> do
          declared <- isInstance ''Global [ConT ty]
          unless declared
            . reportWarning
            . intercalate "\n"
            $ [ "sayland: " <> nameBase ty <> " is a global with fields beyond `wlid`, so its"
              , "  `Global` instance cannot be derived. Write one above the `generateTables`"
              , "  splice, e.g."
              , ""
              , "    instance Global " <> nameBase ty <> " where"
              , "      global i = " <> nameBase ty <> " i <$> newIORef ..."
              , ""
              , "  fields to initialise: " <> intercalate ", " [f | (f, _) <- fs, f /= "wlid"]
              ]
          pure []
  where
    -- Strip the @$sel:wlid:Wl_seat@ mangling DuplicateRecordFields can introduce.
    fieldBase :: Name -> String
    fieldBase n = case nameBase n of
      '$' : 's' : 'e' : 'l' : ':' : rest -> takeWhile (/= ':') rest
      b -> b

    -- Constructor of a record with its fields.
    soleRecordCon :: Name -> Q (Name, [(String, Type)])
    soleRecordCon typ = do
      con <-
        reify typ >>= \case
          TyConI (NewtypeD _ _ _ _ c _) -> pure c
          TyConI (DataD _ _ _ _ [c] _) -> pure c
          TyConI (DataD _ _ _ _ cs _) ->
            fail $ "sayland: " <> nameBase typ <> " has " <> show (length cs) <> " constructors, expected 1"
          _ -> fail $ "sayland: " <> nameBase typ <> " is not a data or newtype declaration"
      case con of
        RecC cn fields -> pure (cn, [(fieldBase f, t) | (f, _, t) <- fields])
        _ -> fail $ "sayland: " <> nameBase typ <> " is not a record"

-- | Defines an enum-like along with a function to look up the value of each element.
-- example output:
-- data Enum_[interface]_[name] = A | B | C | D ... deriving (Eq, Ord)
-- enumName' A = 1 ...
--
-- if the enum is a bitfield, instead generates the following:
-- data Enum_[interface]_[name] = Enum_[interface]_[name] {[name]_[entry] :: Bool, [name]_[entry2] :: Bool, ...} deriving (Eq, Ord, Generic)
mkEnum :: String -> Spec.WlEnum -> Q [Dec]
mkEnum interfaceName enum = do
  bool
    ( do
        forM_ enum.entries $ \e -> docDecl (mkName $ enumName'' <> e.name) (elemDoc e.description e.summary)
        docDecl (mkName enumName') enumDoc
        docCodec
        codec <- enumCodec
        pure
          $ [DataD [] (mkName enumName') [] Nothing constructors [DerivClause (Just StockStrategy) [ConT ''Eq, ConT ''Ord]]]
          <> codec
          <> [ InstanceD
                 Nothing
                 []
                 (AppT (ConT ''Show) $ ConT $ mkName enumName')
                 [FunD 'Text.Show.showsPrec show_clauses]
             ]
          <> errorInstance
    )
    ( do
        docDecl (mkName enumName') enumDoc
        docCodec
        codec <- bitfieldCodec
        pure
          $ [DataD [] (mkName enumName') [] Nothing bitfieldConstructor [DerivClause (Just StockStrategy) [ConT ''Eq, ConT ''Ord, ConT ''Generic]]]
          <> codec
          <> [ InstanceD
                 Nothing
                 []
                 (AppT (ConT ''Show) $ ConT $ mkName enumName')
                 [FunD 'Text.Show.showsPrec bitfield_show_clauses]
             ]
    )
    enum.bitfield
  where
    enumName = enum.name
    -- Many enums, like most @error@ enums, have no description in the XML.
    enumDoc = Just . fromMaybe ("The @" <> enumName <> "@ enum of @" <> interfaceName <> "@.") $ elemDoc enum.description Nothing
    enumKV = [(e.name, e.value) | e <- enum.entries]
    enumKeys = fmap fst enumKV

    enumName' = "Enum_" <> interfaceName <> "_" <> enumName
    enumName'' = enumName' <> "_"
    constructors = (`NormalC` []) . mkName . (enumName'' <>) <$> fmap fst enumKV

    putName = mkName $ "put" <> enumName'
    getName = mkName $ "get" <> enumName'
    enumT = conT $ mkName enumName'
    docCodec = do
      docDecl putName . Just $ "Put a t'" <> enumName' <> "'."
      docDecl getName . Just $ "Get a t'" <> enumName' <> "'."
    codecSigs =
      [ sigD putName [t|$enumT -> WirePut ()|]
      , sigD getName [t|WireGet (Either MessageError $enumT)|]
      ]

    -- putEnum_[interface]_[name] A = putWlUInt 1
    -- getEnum_[interface]_[name] = (\case Left short -> ...; Right 1 -> Right A; Right unknown -> ...) <$> getWlUInt
    enumCodec = do
      short <- newName "short"
      unknown <- newName "unknown"
      let entryCon k = mkName $ enumName'' <> k
          matches =
            [match (conP 'Left [varP short]) (normalB [|Left (BodyTooShort $(varE short))|]) []]
              <> [match (conP 'Right [litP $ integerL v]) (normalB [|Right $(conE $ entryCon k)|]) [] | (k, v) <- enumKV]
              <> [match (conP 'Right [conP 'WlUInt [varP unknown]]) (normalB [|Left (UnknownEnumValue $(varE unknown))|]) []]
      sequence
        $ codecSigs
        <> [ funD putName [clause [conP (entryCon k) []] (normalB [|putWlUInt $(litE $ integerL v)|]) [] | (k, v) <- enumKV]
           , valD (varP getName) (normalB [|$(lamCaseE matches) <$> getWlUInt|]) []
           ]

    show_clauses =
      [ Clause
          [WildP, ConP (mkName $ enumName'' <> k) [] []]
          (NormalB $ AppE (VarE 'Text.Show.showString) (LitE (StringL k)))
          []
      | (k, _) <- enumKV
      ]

    errorInstance =
      [ InstanceD
          Nothing
          []
          (AppT (ConT ''ErrorCode) (ConT $ mkName enumName'))
          [ FunD
              'errorCode
              [ Clause [ConP (mkName $ enumName'' <> k) [] []] (NormalB $ LitE $ IntegerL v) []
              | (k, v) <- enumKV
              ]
          ]
      | enumName == "error"
      ]

    bitfieldConstructor = [RecC (mkName enumName') [(mkName $ enumName <> "_" <> name, Bang NoSourceUnpackedness NoSourceStrictness, ConT ''Bool) | name <- enumKeys]]

    -- putEnum_[interface]_[name] (Enum_[interface]_[name] a b) = putWlUInt (sum [bool 0 1 a, bool 0 2 b])
    -- getEnum_[interface]_[name] = bimap BodyTooShort (\(WlUInt byte) -> Enum_[interface]_[name] (testBit byte 0) (testBit byte 1)) <$> getWlUInt
    bitfieldCodec = do
      fields <- traverse (newName . ("field_" <>)) enumKeys
      byte <- newName "byte"
      let flags = listE [[|bool 0 $(litE $ integerL v) $(varE f)|] | (f, (_, v)) <- zip fields enumKV]
          bits = [if v == 0 then [|True|] else [|testBit $(varE byte) $(litE . integerL . round $ logBase (2 :: Float) (fromIntegral v))|] | (_, v) <- enumKV]
      sequence
        $ codecSigs
        <> [ funD putName [clause [conP (mkName enumName') (varP <$> fields)] (normalB [|putWlUInt (sum $flags)|]) []]
           , valD (varP getName) (normalB [|bimap BodyTooShort $(lamE [conP 'WlUInt [varP byte]] $ foldl appE (conE $ mkName enumName') bits) <$> getWlUInt|]) []
           ]
    bitfield_show_clauses =
      [ Clause
          [WildP, RecP (mkName enumName') [(mkName $ enumName <> "_" <> field, VarP (mkName $ "field_" <> field)) | field <- enumKeys]]
          ( NormalB
              $ AppE (VarE 'Text.Show.showString)
              $ AppE (AppE (VarE 'intercalate) $ LitE $ StringL " .|. ")
              $ AppE (AppE (VarE 'fmap) $ VarE 'fst)
              $ AppE (AppE (VarE 'filter) $ VarE 'snd)
              $ ListE [TupE [Just $ LitE $ StringL field, Just $ VarE $ mkName $ "field_" <> field] | field <- enumKeys]
          )
          []
      ]

-- | Name the Haskell type of an interface: its name with the first letter in uppercase, like @Wl_surface@.
wlFormatter :: String -> String
wlFormatter [] = []
wlFormatter (x : xs) = toUpper x : xs

-- | Parse and validate a protocol file, recompiling when it changes. An invalid protocol fails the splice.
readProtocol :: FilePath -> Q Spec.Protocol
readProtocol path = do
  addDependentFile path
  bytes <- runIO $ BS.readFile path
  either (\err -> fail $ "sayland: invalid protocol file " <> path <> ": " <> err) pure $ Spec.parseProtocol bytes

-- | Load the interfaces of a protocol file, using formatter to format their type names.
loadProtocolFile :: (String -> String) -> FilePath -> Q [Dec]
loadProtocolFile formatter path = do
  protocol <- readProtocol path
  concat <$> traverse (loadInterface formatter) protocol.interfaces

-- | Load the enums of every interface in a protocol file. Splice it before the interface types, which can use the enums.
loadProtocolFileEnums :: FilePath -> Q [Dec]
loadProtocolFileEnums path = do
  protocol <- readProtocol path
  concat <$> traverse loadInterfaceEnums protocol.interfaces

-- | Generate the t'ProtocolTable' of the protocol in a file, see `generateProtocolTable`.
-- Splice it after the `Object` instances, as the tables only list implemented globals.
generateTables :: (String -> String) -> FilePath -> Q [Dec]
generateTables formatter path = do
  protocol <- readProtocol path
  generateProtocolTable protocol formatter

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

-- | Generate the `getMessage` method of a `Message` instance. An opcode the interface does not have is an `UnknownOpcode`.
mkParser :: (String -> String) -> String -> String -> String -> [(Word16, Spec.Message)] -> Q [Dec]
mkParser formatter interfaceName prefix prefix2 events = do
  opcode <- newName "opcode"
  sequence
    [ sigD name [t|Word16 -> WireGet (Either MessageError $(conT $ mkName $ prefix2 <> interfaceName))|]
    , funD name $ fmap mkClause events <> [clause [varP opcode] (normalB [|pure (Left (UnknownOpcode $(varE opcode)))|]) []]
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
      clause [litP . integerL $ fromIntegral opcode] (normalB . doE $ binds <> [noBindS [|pure $built|]]) []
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
  pure [InstanceD Nothing [] (AppT (ConT ''Message) $ ConT . mkName $ prefix2 <> interfaceName) $ put' <> get' <> opc' <> show' <> sender']

-- | Create all definitions for a single interface - the class, parsers, builders, enums, opcodes etc.
loadInterface :: (String -> String) -> Spec.Interface -> Q [Dec]
loadInterface formatter int = do
  ifaceName <-
    lookupTypeName (formatter name') >>= \case
      Just n -> pure n
      Nothing -> fail $ "sayland: protocol declares interface `" <> name' <> "` but no type `" <> formatter name' <> "` is in scope."

  docDecl ifaceName (elemDoc int.description Nothing)
  -- Checked while compiling to not contain NUL.
  wlName <- quoteExp wl name'

  concat
    <$> sequence
      [ -- WaylandEvent
        mkMessages formatter name' "Request" int.requests
      , mkMessages formatter name' "Event" int.events
      , mkMessageInstances formatter name' "Event_" $ zip [0 ..] int.events
      , mkMessageInstances formatter name' "Request_" $ zip [0 ..] int.requests
      , -- Interface instance
        pure
          [ InstanceD
              Nothing
              []
              (AppT (ConT ''Interface) ifaceT)
              [ TySynInstD $ TySynEqn Nothing (AppT (ConT ''Event) ifaceT) (ConT $ mkName $ "Event_" <> name')
              , TySynInstD $ TySynEqn Nothing (AppT (ConT ''Request) ifaceT) (ConT $ mkName $ "Request_" <> name')
              , FunD
                  'getInterfaceVersion
                  [Clause [WildP] (NormalB $ LitE $ IntegerL version') []]
              , FunD
                  'getInterfaceName
                  [Clause [WildP] (NormalB wlName) []]
              ]
          ]
      ]
  where
    name' = int.name
    ifaceT = ConT . mkName $ formatter name'
    version' = toInteger int.version

-- | Generate the enums of one interface, see `mkEnum`.
loadInterfaceEnums :: Spec.Interface -> Q [Dec]
loadInterfaceEnums int = concat <$> mapM (mkEnum int.name) int.enums

-- | Name of the type of an enum argument of the interface with the given name.
-- @enum="iface.name"@ refers to another interface's enum.
enumTypeName :: String -> Spec.EnumRef -> String
enumTypeName intName ref = "Enum_" <> fromMaybe intName ref.interface <> "_" <> ref.name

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
  Spec.ArgObject True (Just x) -> ArgCodec (AppT (ConT ''Maybe) $ tObject x) [|putWlObjectID . fmap toObjectID|] [|bimap BodyTooShort (fmap TObjectID) <$> getWlObjectID|]
  Spec.ArgObject False (Just x) -> ArgCodec (tObject x) [|putWlObjectID . Just . toObjectID|] [|bimap InvalidObjectID TObjectID <$> getAnyObjectID|]
  Spec.ArgObject True Nothing -> mayRunOut ''WlObjectID [|putWlObjectID|] [|getWlObjectID|]
  Spec.ArgObject False Nothing -> ArgCodec (ConT ''AnyObjectID) [|putWlObjectID . Just|] [|first InvalidObjectID <$> getAnyObjectID|]
  where
    enumCodec ref = let n = enumTypeName intName ref in ArgCodec (ConT $ mkName n) (varE . mkName $ "put" <> n) (varE . mkName $ "get" <> n)
    tObject = AppT (ConT ''TObjectID) . ConT . mkName . formatter
    -- A @new_id@ is in the range of the side that sends it.
    (fromCon, fromT) = case from of
      Client -> (conE 'FromClient, PromotedT 'Client)
      Server -> (conE 'FromServer, PromotedT 'Server)
    -- A getter that can only run out of bytes.
    mayRunOut ty p g = ArgCodec (ConT ty) p [|first BodyTooShort <$> $g|]

-- vim: foldmethod=marker
