-- | Description : Wayland xml protocol files, parsed for "Sayland.Internal.Codegen".
--
-- For now only parts of a protocol are parsed.
-- The xml is assumed to be a valid protocol.
module Sayland.Internal.Codegen.Spec (module Sayland.Internal.Codegen.Spec) where

import Data.ByteString (ByteString)
import Data.Functor ((<&>))
import Data.Word (Word32)
import Sayland.Internal.Prelude
import Text.XML.Light

-- | A @\<protocol\>@.
data Protocol = Protocol
  { name :: String
  , interfaces :: [Interface]
  }

-- | An @\<interface\>@.
data Interface = Interface
  { name :: String
  , version :: Word32
  , description :: Maybe Description
  , requests :: [Message]
  , events :: [Message]
  , enums :: [WlEnum]
  }

-- | A @\<request\>@ or an @\<event\>@.
data Message = Message
  { name :: String
  , description :: Maybe Description
  , args :: [Arg]
  }

-- | An @\<arg\>@ of a message.
data Arg = Arg
  { name :: String
  , argType :: ArgType
  , summary :: Maybe String
  , description :: Maybe Description
  }

-- | The @type@ of an arg, along with the attributes that type uses.
data ArgType
  = -- | An @int@, holding the value of an enum if it has one.
    ArgInt (Maybe EnumRef)
  | -- | A @uint@, holding the value of an enum if it has one.
    ArgUInt (Maybe EnumRef)
  | ArgFixed
  | -- | A @string@, which can be null if @allow-null@ is set.
    ArgString Bool
  | -- | An @object@, which can be null if @allow-null@ is set, of the interface if one is given.
    ArgObject Bool (Maybe String)
  | -- | A @new_id@ of the interface. Without one, the interface is sent along with the id.
    ArgNewId (Maybe String)
  | ArgArray
  | ArgFd

-- | The @enum@ attribute of an arg: @name@, or @interface.name@ for the enum of another interface.
data EnumRef = EnumRef
  { interface :: Maybe String
  , name :: String
  }

-- | An @\<enum\>@.
data WlEnum = WlEnum
  { name :: String
  , bitfield :: Bool
  , description :: Maybe Description
  , entries :: [Entry]
  }

-- | An @\<entry\>@ of an enum.
data Entry = Entry
  { name :: String
  , value :: Integer
  , summary :: Maybe String
  , description :: Maybe Description
  }

-- | A @\<description\>@.
data Description = Description
  { summary :: Maybe String
  , body :: String
  -- ^ The text as it is in the file, indentation included.
  }

-- | Parse the @\<protocol\>@ of a protocol file.
parseProtocol :: ByteString -> Either String Protocol
parseProtocol bytes = case filter ((== qname "protocol") . elName) . onlyElems $ parseXML bytes of
  [el] -> do
    name <- attr "name" el
    interfaces <- traverse parseInterface $ findChildren (qname "interface") el
    pure Protocol{name, interfaces}
  _ -> Left "expected one <protocol> element"

parseInterface :: Element -> Either String Interface
parseInterface el = do
  name <- attr "name" el
  version <- read <$> attr "version" el
  requests <- traverse parseMessage $ findChildren (qname "request") el
  events <- traverse parseMessage $ findChildren (qname "event") el
  enums <- traverse parseEnum $ findChildren (qname "enum") el
  pure Interface{name, version, description = parseDescription el, requests, events, enums}

parseMessage :: Element -> Either String Message
parseMessage el = do
  name <- attr "name" el
  args <- traverse parseArg $ findChildren (qname "arg") el
  pure Message{name, description = parseDescription el, args}

parseArg :: Element -> Either String Arg
parseArg el = do
  name <- attr "name" el
  argType <-
    attr "type" el >>= \case
      "int" -> pure $ ArgInt enumRef
      "uint" -> pure $ ArgUInt enumRef
      "fixed" -> pure ArgFixed
      "string" -> pure $ ArgString nullable
      "object" -> pure $ ArgObject nullable interface
      "new_id" -> pure $ ArgNewId interface
      "array" -> pure ArgArray
      "fd" -> pure ArgFd
      ty -> Left $ "arg `" <> name <> "` has the unknown type `" <> ty <> "`"
  pure Arg{name, argType, summary = findAttr (qname "summary") el, description = parseDescription el}
  where
    nullable = findAttr (qname "allow-null") el == Just "true"
    interface = findAttr (qname "interface") el
    enumRef =
      findAttr (qname "enum") el <&> \e -> case span (/= '.') e of
        (enumName, "") -> EnumRef{interface = Nothing, name = enumName}
        (interfaceName, _ : enumName) -> EnumRef{interface = Just interfaceName, name = enumName}

parseEnum :: Element -> Either String WlEnum
parseEnum el = do
  name <- attr "name" el
  entries <- traverse parseEntry $ findChildren (qname "entry") el
  pure WlEnum{name, bitfield = findAttr (qname "bitfield") el == Just "true", description = parseDescription el, entries}

parseEntry :: Element -> Either String Entry
parseEntry el = do
  name <- attr "name" el
  -- `read` takes both decimal and 0x prefixed hexadecimal values.
  value <- read <$> attr "value" el
  pure Entry{name, value, summary = findAttr (qname "summary") el, description = parseDescription el}

-- | The @\<description\>@ of an element, if it has one.
parseDescription :: Element -> Maybe Description
parseDescription el =
  findChild (qname "description") el <&> \d ->
    Description{summary = findAttr (qname "summary") d, body = strContent d}

-- | An XML name without a namespace.
qname :: String -> QName
qname x = QName x Nothing Nothing

-- | Look up a required attribute.
attr :: String -> Element -> Either String String
attr n el =
  maybe
    (Left $ "element `" <> qName (elName el) <> "` has no `" <> n <> "` attribute")
    pure
    (findAttr (qname n) el)
