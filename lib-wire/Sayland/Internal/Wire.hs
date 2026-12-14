{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

-- | Description : Decoding and encoding wire protocol values.
module Sayland.Internal.Wire (module Sayland.Internal.Wire) where

import Control.Applicative ((<|>))
import Control.Exception (Exception)
import Control.Monad
import Control.Monad.State.Strict (MonadTrans (lift), State, StateT)
import Control.Monad.State.Strict qualified as State
import Data.Bifunctor
import Data.Binary
import Data.Binary.Put
import Data.Bits (Bits, FiniteBits (finiteBitSize), shiftL, (.|.))
import Data.ByteString qualified as BS
import Data.ByteString.Builder.Extra (smallChunkSize, toLazyByteStringWith, untrimmedStrategy)
import Data.ByteString.Lazy qualified as BSL
import Data.Functor
import Data.Int
import Data.Proxy
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Foreign.Storable (Storable (sizeOf))
import GHC.ByteOrder (ByteOrder (..), targetByteOrder)
import GHC.Exts (IsString (fromString))
import GHC.TypeLits
import Language.Haskell.TH.Quote (QuasiQuoter (..))
import Language.Haskell.TH.Syntax qualified as TH
import System.Posix (Fd)
import Prelude

-- | WireGet monad. The state is the bytes and the file descriptors not taken yet.
-- It cannot fail by itself: a getter that can go wrong says so in its result.
type WireGet = State (BS.ByteString, [Fd])

-- | WirePut monad, appends file descriptors to the PutM monad.
type WirePut = StateT [Fd] PutM

-- | Sum type representing a perspective.
data Perspective = Client | Server
  deriving stock (Eq)

-- | Run a `WirePut`, returning the bytes and the file descriptors it put, in the order they were put.
runWirePut :: WirePut () -> (BS.ByteString, [Fd])
runWirePut p = (BSL.toStrict bytes, reverse fds) -- `WlFd` conses, so the state is newest first.
  where
    putter = State.execStateT p []
    -- Only the fds: the bytes `runPutM` would make are never forced.
    fds = fst (runPutM putter)
    bytes = toLazyByteStringWith (untrimmedStrategy firstBufferSize smallChunkSize) BSL.empty (execPut putter)
    -- Most messages are a few words, so the first buffer is small. By default it is about 4 KiB.
    firstBufferSize :: Int
    firstBufferSize = 128

-- | Run a `WireGet`, taking file descriptors from the front of the list.
-- Returns the bytes and the file descriptors it did not take.
runWireGet :: WireGet a -> [Fd] -> BS.ByteString -> (a, BS.ByteString, [Fd])
runWireGet g fds bytes = (result, restBytes, restFds)
  where
    (result, (restBytes, restFds)) = State.runState g (bytes, fds)

-- | Take the next @n@ bytes. t'NotEnoughBytes', taking nothing, if fewer are left.
getBytes :: Int -> WireGet (Either NotEnoughBytes BS.ByteString)
getBytes n = State.state $ \(bytes, fds) ->
  if BS.length bytes < n
    then (Left NotEnoughBytes, (bytes, fds))
    else let (taken, rest) = BS.splitAt n bytes in (Right taken, (rest, fds))

-- | Take a word in host byte order, as many bytes as the word has.
getHostWord :: forall a -> (Storable a, Bits a, Num a) => WireGet (Either NotEnoughBytes a)
getHostWord a = fmap combine <$> getBytes wordSize
  where
    wordSize = sizeOf (0 :: a)
    -- Shift the bytes in from the most significant one: the last in little-endian order, the first in big-endian.
    combine :: BS.ByteString -> a
    combine = case targetByteOrder of
      LittleEndian -> BS.foldr' (flip shiftIn) 0
      BigEndian -> BS.foldl' shiftIn 0
    shiftIn word byte = word `shiftL` finiteBitSize byte .|. fromIntegral byte

-- | Wayland @int@. 32-bit signed integer, put in host byte order.
-- Only used for decoding/encoding, messages carry a plain `Int32`.
newtype WlInt = WlInt Int32 deriving newtype (Show, Eq, Ord, Num, Integral, Enum, Real)

-- | Wayland @uint@. 32-bit unsigned integer, put in host byte order.
-- Only used for decoding/encoding, messages carry a plain `Word32`.
newtype WlUInt = WlUInt Word32 deriving newtype (Show, Eq, Ord, Num, Integral, Enum, Real)

-- | Wayland @fixed@. 24.8 bit signed fixed-point number.
newtype WlFixed = WlFixed Int32 deriving newtype (Show, Eq, Ord)

-- | The non null t'Text' content of a `WlString`, encoded in UTF-8. Cannot contain NUL terminators.
newtype WlText = WlText Text deriving newtype (Show, Eq, Ord, Semigroup, Monoid)

instance IsString WlText where
  fromString = wlTextLossy . T.pack

pattern WlTextString :: String -> WlText
pattern WlTextString string <- WlText (T.unpack -> string)

-- | Fails on text containing NUL, which a wl_string can't carry.
wlText :: Text -> Either TextContainsNul WlText
wlText text = case T.findIndex (== '\0') text of
  Just index -> Left (TextContainsNul index)
  Nothing -> Right (WlText text)

-- | Any t'Text' as a t'WlText', replacing each NUL with U+FFFD. For text only known at runtime.
wlTextLossy :: Text -> WlText
wlTextLossy = WlText . T.map (\ch -> if ch == '\0' then '\xFFFD' else ch)

-- | The t'Text' of a t'WlText'.
fromWlText :: WlText -> Text
fromWlText (WlText text) = text

-- | Wayland @string@.
-- UTF-8 encoded Text, prefixed with a 32-bit integer specifying its length (in bytes), followed by the string contents and a NUL terminator, padded to 32 bits with zero bytes.
-- The `Maybe` represents nullability. A `Nothing` value is a null string of len 0.
type WlString = Maybe WlText

-- | The first object ID each side allocates. 1 is the client's @wl_display@.
type family FirstID (p :: Perspective) :: Nat where
  FirstID Client = 0x00000001
  FirstID Server = 0xff000000

-- | The last object ID each side allocates.
type family LastID (p :: Perspective) :: Nat where
  LastID Client = 0xfeffffff
  LastID Server = 0xffffffff

-- | A perspective whose object ID range is known at runtime.
type IDRange p = (KnownNat (FirstID p), KnownNat (LastID p))

type role ObjectID nominal

-- | The ID of an object side @p@ allocated, so in @p@'s range and never 0 (null).
-- "Sayland.Wire" does not export the constructor, so the range checks below are the only way to make one.
newtype ObjectID (p :: Perspective) = ObjectID Word32 deriving newtype (Show, Eq, Ord)

-- | Make a valid t'ObjectID'. Checked at compile time. Use with type applications @mkObjectID \@Client \@5@
-- A number outside @p@'s range is a type error.
mkObjectID :: forall p n. (KnownNat n, FirstID p <= n, n <= LastID p) => ObjectID p
mkObjectID = ObjectID . fromIntegral . natVal $ Proxy @n

-- | Make an t'ObjectID', checked at runtime. `Nothing` if the number is outside @p@'s range.
objectID :: forall p. (IDRange p) => Word32 -> Maybe (ObjectID p)
objectID n = if natVal (Proxy @(FirstID p)) <= i && i <= natVal (Proxy @(LastID p)) then Just (ObjectID n) else Nothing
  where
    i = toInteger n

-- | Get the next t'ObjectID'. `Nothing` past the end of @p@'s range.
-- After 0xffffffff, @n + 1@ wraps to 0, which is in no range.
succObjectID :: (IDRange p) => ObjectID p -> Maybe (ObjectID p)
succObjectID (ObjectID n) = objectID (n + 1)

-- | The number of an t'ObjectID'.
fromObjectID :: ObjectID p -> Word32
fromObjectID (ObjectID n) = n

-- | The ID of an object either side allocated.
data AnyObjectID = FromClient (ObjectID Client) | FromServer (ObjectID Server)
  deriving stock (Show, Eq, Ord)

-- | The number of an `AnyObjectID`.
fromAnyObjectID :: AnyObjectID -> Word32
fromAnyObjectID (FromClient oid) = fromObjectID oid
fromAnyObjectID (FromServer oid) = fromObjectID oid

-- | The wayland @object@. A null object is `Nothing`.
type WlObjectID = Maybe AnyObjectID

-- | `Nothing` for 0, the null object, the only number in neither side's range.
mkWlObjectID :: Word32 -> WlObjectID
mkWlObjectID n = FromClient <$> objectID n <|> FromServer <$> objectID n

-- | Wayland @array@.
-- A blob of arbitrary data, prefixed with a 32-bit integer specifying its length (in bytes), then the verbatim contents of the array, padded to 32 bits with zero bytes.
newtype WlArray = WlArray BS.ByteString deriving newtype (Show, Eq, Ord)

-- | Wayland @fd@. Only the wire putters and getters use it. Messages carry a plain `Fd`.
-- 0-bit value on the primary transport, but transfers a file descriptor to the other end using the ancillary data in the Unix domain socket message (msg_control).
-- This is the reason why we don't use a `Binary` instance for wire types, as we need additional state to house fds.
newtype WlFd = WlFd Fd deriving newtype (Show, Eq, Ord)

type role WlNewId nominal

-- | Wayland @new_id@ of no fixed interface, allocated by @p@, the side that sends it.
-- A 32-bit object ID. Preceded by a non null @string@ specifying the interface name, and a @uint@ specifying the version.
data WlNewId (p :: Perspective) = WlNewId WlText Word32 (ObjectID p) deriving stock (Show, Eq)

-- | Put a t'WlUInt'.
putWlUInt :: WlUInt -> WirePut ()
putWlUInt (WlUInt w) = lift (putWord32host w)

-- | Get a t'WlUInt'.
getWlUInt :: WireGet (Either NotEnoughBytes WlUInt)
getWlUInt = fmap WlUInt <$> getHostWord Word32

-- | Put a t'WlInt'.
putWlInt :: WlInt -> WirePut ()
putWlInt (WlInt w) = lift (putInt32host w)

-- | Get a t'WlInt'.
getWlInt :: WireGet (Either NotEnoughBytes WlInt)
getWlInt = fmap WlInt <$> getHostWord Int32

-- | Put a t'WlFixed'.
putWlFixed :: WlFixed -> WirePut ()
putWlFixed (WlFixed w) = lift (putInt32host w)

-- | Get a t'WlFixed'.
getWlFixed :: WireGet (Either NotEnoughBytes WlFixed)
getWlFixed = fmap WlFixed <$> getHostWord Int32

-- | Put a t'WlArray', padded to 4 bytes.
putWlArray :: WlArray -> WirePut ()
putWlArray (WlArray bs) = lift $ do
  putWord32host (fromIntegral $ BS.length bs)
  putByteString bs
  putByteString (BS.replicate (padTo4 $ BS.length bs) 0)

-- | Get a t'WlArray', skipping its padding.
getWlArray :: WireGet (Either NotEnoughBytes WlArray)
getWlArray =
  getWlUInt >>= \case
    Left short -> pure (Left short)
    Right (WlUInt len) -> do
      contents <- getBytes (fromIntegral len)
      padding <- getBytes (padTo4 (fromIntegral len))
      pure (WlArray <$> contents <* padding)

-- | A `WlString` is a t'WlArray' following some rules. Empty array is null. Otherwise the UTF-8 encoded text followed by a NUL terminator.
putWlString :: WlString -> WirePut ()
putWlString Nothing = putWlArray (WlArray "")
putWlString (Just (WlText text)) = putWlArray (WlArray (encodeUtf8 text <> "\0"))

-- | Get a `WlString`, or what is wrong with it.
getWlString :: WireGet (Either StringError WlString)
getWlString =
  getWlArray <&> \case
    Left short -> Left (StringTooShort short)
    Right (WlArray raw) -> case BS.unsnoc raw of
      Nothing -> Right Nothing
      Just (contents, 0) -> do
        text <- first (const NotUtf8) (decodeUtf8' contents)
        Just <$> first ContainsNul (wlText text)
      Just _ -> Left NotTerminated

-- | Put a t'WlNewId': its interface name, version and ID.
putWlNewId :: WlNewId p -> WirePut ()
putWlNewId (WlNewId n v i) = putWlString (Just n) >> putWlUInt (WlUInt v) >> putObjectID i

-- | Get a t'WlNewId', or what is wrong with it.
getWlNewId :: (IDRange p) => WireGet (Either NewIdError (WlNewId p))
getWlNewId = do
  name <- getWlString
  version <- getWlUInt
  newId <- getObjectID
  pure $ WlNewId <$> (first NewIdName name >>= maybe (Left NewIdNullName) Right) <*> bimap NewIdTooShort (\(WlUInt v) -> v) version <*> first NewIdObjectID newId

-- | Put a t'WlFd'. Its file descriptor is sent alongside the bytes, not in them.
putWlFd :: WlFd -> WirePut ()
putWlFd (WlFd f) = State.modify' (f :)

-- | Take the next received file descriptor. `Nothing` if none is left.
getWlFd :: WireGet (Maybe WlFd)
getWlFd =
  State.get >>= \case
    (_, []) -> pure Nothing
    (bytes, f : fs) -> Just (WlFd f) <$ State.put (bytes, fs)

-- | Get the ID of an object side @p@ allocated, like a @new_id@ that @p@ sends.
getObjectID :: (IDRange p) => WireGet (Either ObjectIDError (ObjectID p))
getObjectID =
  getWlUInt <&> \case
    Left short -> Left (ObjectIDTooShort short)
    Right (WlUInt n) -> maybe (Left $ ObjectIDOutOfRange n) Right (objectID n)

-- | Like `getWlObjectID` but the null object is an error.
getAnyObjectID :: WireGet (Either ObjectIDError AnyObjectID)
getAnyObjectID =
  getWlObjectID <&> \case
    Left short -> Left (ObjectIDTooShort short)
    Right Nothing -> Left ObjectIDIsNul
    Right (Just oid) -> Right oid

-- | Put an t'ObjectID'.
putObjectID :: ObjectID p -> WirePut ()
putObjectID = putWlUInt . WlUInt . fromObjectID

-- | Get a `WlObjectID`. 0 is the null object, `Nothing`.
getWlObjectID :: WireGet (Either NotEnoughBytes WlObjectID)
getWlObjectID = fmap (\(WlUInt n) -> mkWlObjectID n) <$> getWlUInt

-- | Put a `WlObjectID`. `Nothing` is sent as 0.
putWlObjectID :: WlObjectID -> WirePut ()
putWlObjectID = putWlUInt . WlUInt . maybe 0 fromAnyObjectID

-- | Number needed to round n up to the next multiple of 4.
-- Used to determine 0 byte padding for types such as `WlString` or t'WlArray'.
padTo4 :: Int -> Int
padTo4 n = negate n `mod` 4

-- | The header size is always 8 in Wayland.
headerSize :: Word16
headerSize = 8

-- | The size of the largest message, header included, as in libwayland (@WL_MAX_MESSAGE_SIZE@).
maxMessageSize :: Int
maxMessageSize = 4096

-- | `WireGet` parser for a Wayland header.
getHeader :: WireGet (Either NotEnoughBytes (WlObjectID, Word16, Word16))
getHeader = do
  oid <- getWlObjectID
  opcode <- getHostWord Word16
  size <- getHostWord Word16
  pure ((,,) <$> oid <*> opcode <*> size)

-- | `WirePut` a Wayland header. Reverses `getHeader`.
putHeader :: (AnyObjectID, Word16, Word16) -> WirePut ()
putHeader (oid, opcode, size) = putWlUInt (WlUInt (fromAnyObjectID oid)) >> lift (putWord16host opcode >> putWord16host size)

-- | Create a wayland message. It takes an objectID, operation code and a message body.
-- The header is derived automatically.
encodeMessage :: AnyObjectID -> Word16 -> BS.ByteString -> BS.ByteString
encodeMessage oid opcode body = fst . runWirePut $ do
  putHeader (oid, opcode, headerSize + fromIntegral (BS.length body))
  lift (putByteString body)

-- | Length of a message body as a count of 32-bit words.
newtype BodyWords = BodyWords Word16 deriving newtype (Show, Eq, Ord)

-- | @wl_string@ in Wayland cannot contain NUL, because strings are NUL terminated.
newtype TextContainsNul = TextContainsNul Int deriving stock (Show, Eq)

instance Exception TextContainsNul

-- | Returned when the bytes run out before a `WireGet` is done.
data NotEnoughBytes = NotEnoughBytes deriving stock (Show, Eq)

instance Exception NotEnoughBytes

-- | A message size no message can have: in a header that was received, or of a message that was not sent.
data InvalidSize = SizeTooSmall Word16 | SizeUnaligned Word16 | SizeTooLarge Int
  deriving stock (Show, Eq)

instance Exception InvalidSize

-- | What decoding a wl_string can get wrong.
data StringError
  = StringTooShort NotEnoughBytes
  | NotTerminated
  | NotUtf8
  | ContainsNul TextContainsNul
  deriving stock (Show, Eq)

instance Exception StringError

-- | What decoding a wl_new_id without a fixed interface can get wrong.
data NewIdError
  = -- | The version ran out of bytes
    NewIdTooShort NotEnoughBytes
  | -- | Wraps getWlString's error for the interface name.
    NewIdName StringError
  | -- | The interface name was null.
    NewIdNullName
  | -- | Wraps getObjectID's error for the ID.
    NewIdObjectID ObjectIDError
  deriving stock (Show, Eq)

instance Exception NewIdError

-- | What decoding a non null object can get wrong.
data ObjectIDError
  = ObjectIDTooShort NotEnoughBytes
  | -- | Expected a non null object but a null one was received.
    ObjectIDIsNul
  | -- | The number is outside the range of the side that allocated the object.
    ObjectIDOutOfRange Word32
  deriving stock (Show, Eq)

instance Exception ObjectIDError

-- | What splitting a stream into messages can get wrong. Used by `decodeMessage`
data DecodeError
  = Incomplete
  | InvalidSize InvalidSize
  deriving stock (Show, Eq)

instance Exception DecodeError

-- | t'WlText' literals, checked while compiling. @[wl|wl_compositor|] :: WlText@
-- Text containing NUL is a compile error. Everything between the bars is the text, spaces included.
-- If you wish to create a WlString, wrap in `Just`. For a null WlString just use `Nothing`
--
-- In a pattern it matches exactly that text:
--
-- > Event_wl_registry_global name [wl|wl_output|] version -> ...
wl :: QuasiQuoter
wl =
  QuasiQuoter
    { quoteExp = checked >=> \(WlText text) -> [|WlText $(TH.lift text)|]
    , quotePat = \s -> checked s >> [p|WlTextString $(pure . TH.LitP $ TH.StringL s)|]
    , quoteType = unsupported "types"
    , quoteDec = unsupported "declarations"
    }
  where
    checked s = case wlText (T.pack s) of
      Left (TextContainsNul index) -> fail ("sayland: [wl|...|] contains NUL at index " <> show index)
      Right text -> pure text
    unsupported what _ = fail ("sayland: [wl|...|] only makes expressions and patterns, not " <> what)

-- | Parse the size of a body.
parseBodyWords :: Word16 -> Either InvalidSize BodyWords
parseBodyWords size
  | size < headerSize = Left (SizeTooSmall size)
  | size `mod` 4 /= 0 = Left (SizeUnaligned size)
  | fromIntegral size > maxMessageSize = Left (SizeTooLarge (fromIntegral size))
  | otherwise = Right (BodyWords ((size - headerSize) `div` 4))

-- | Size of the body in bytes.
bodySize :: BodyWords -> Int
bodySize (BodyWords n) = 4 * fromIntegral n

-- | Parse the first message out of a t'Data.ByteString.ByteString', returning its object, opcode and body, and the bytes after it.
decodeMessage :: BS.ByteString -> Either DecodeError (WlObjectID, Word16, BS.ByteString, BS.ByteString)
decodeMessage s = case runWireGet getHeader [] header of
  (Left NotEnoughBytes, _, _) -> Left Incomplete
  (Right (oid, opcode, rawSize), _, _) -> do
    bodyLength <- bimap InvalidSize bodySize (parseBodyWords rawSize)
    let (body, rest) = BS.splitAt bodyLength afterHeader
    if BS.length body < bodyLength then Left Incomplete else Right (oid, opcode, body, rest)
  where
    (header, afterHeader) = BS.splitAt (fromIntegral headerSize) s

-- | Which side allocated an ID.
allocatedBy :: AnyObjectID -> Perspective
allocatedBy = \case
  FromClient _ -> Client
  FromServer _ -> Server
