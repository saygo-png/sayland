{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_HADDOCK not-home #-}

-- | Description: Internals of Sayland.Protocols.DmaBuf
module Sayland.Internal.Protocols.DmaBuf (module Sayland.Internal.Protocols.DmaBuf) where

import Control.Exception (bracket, finally, try)
import Control.Monad
import Control.Monad.IO.Class (liftIO)
import Data.Binary
import Data.Bits (Bits (shiftL), (.|.))
import Data.Unique (newUnique)
import Foreign (Storable (peek), castPtr, nullPtr, plusPtr)
import MMAP (MmapException (..), mapPrivate, mkMmapFlags, mmap, munmap, protRead)
import Sayland.Internal.Core
import Sayland.Internal.Prelude
import Sayland.Internal.Protocols.DmaBuf.Generated
import Sayland.Internal.Protocols.Wayland
import Sayland.Internal.Protocols.Wayland.Generated
import Sayland.Wire
import System.Posix (closeFd)

-- Objects {{{

-- | The object implementing t'Zwp_linux_dmabuf_v1'.
newtype ZwpLinuxDmabufV1 = ZwpLinuxDmabufV1 {ref :: ObjRef Zwp_linux_dmabuf_v1}

data Dmabuf = Dmabuf
  { dmabufFd :: Fd
  , dmabufPlaneIdx :: Word32
  , dmabufOffset :: Word32
  , dmabufStride :: Word32
  }

data DmabufBuffer = DmabufBuffer
  { dmabufs :: [Dmabuf]
  , format :: Word32
  , modifier :: Word64
  , flags :: Enum_zwp_linux_buffer_params_v1_flags
  , fdsOpen :: IORef ()
  -- ^ The compositor closes the fds once this is garbage collected.
  }

-- | The object implementing t'Zwp_linux_buffer_params_v1'.
data ZwpLinuxBufferParamsV1 = ZwpLinuxBufferParamsV1 {ref :: ObjRef Zwp_linux_buffer_params_v1, dmabufSet :: IORef [Dmabuf], paramsModifier :: IORef Word64, sampling_device :: IORef (Maybe WlArray)}

data Tranche = Tranche
  { targetDevice :: WlArray
  , trancheFlags :: Enum_zwp_linux_dmabuf_feedback_v1_tranche_flags
  , trancheFormats :: [WlArray]
  }

emptyTranche :: Tranche
emptyTranche = Tranche{targetDevice = WlArray "", trancheFlags = Enum_zwp_linux_dmabuf_feedback_v1_tranche_flags False False, trancheFormats = []}

data Feedback = Feedback
  { formatTable :: [(Word32, Word64)]
  , tranches :: [Tranche]
  , pendingTranche :: Tranche
  }

-- | The object implementing t'Zwp_linux_dmabuf_feedback_v1'.
data ZwpLinuxDmabufFeedbackV1 = ZwpLinuxDmabufFeedbackV1
  { ref :: ObjRef Zwp_linux_dmabuf_feedback_v1
  , feedbackSurface :: Maybe (ObjRef Wl_surface)
  , feedbackState :: IORef Feedback
  , pendingFeedbackState :: IORef Feedback
  }

-- | Builder for a feedback object with no format table or tranches yet.
newFeedback :: Maybe (ObjRef Wl_surface) -> Wayland p (ObjRef Zwp_linux_dmabuf_feedback_v1 -> ZwpLinuxDmabufFeedbackV1)
newFeedback feedbackSurface = do
  let empty = Feedback{formatTable = [], tranches = [], pendingTranche = emptyTranche}
  feedbackState <- newIORef empty
  pendingFeedbackState <- newIORef empty
  pure $ \ref -> ZwpLinuxDmabufFeedbackV1{..}

-- }}}

-- Implementations {{{
-- ZwpLinuxDmabufV1 {{{
instance Global ZwpLinuxDmabufV1

instance Object ZwpLinuxDmabufV1 where
  type IfaceOf ZwpLinuxDmabufV1 = Zwp_linux_dmabuf_v1
  onRequest dmabuf msg@Request_zwp_linux_dmabuf_v1_destroy =
    forwardAndDrop dmabuf msg
  onRequest dmabuf msg@(Request_zwp_linux_dmabuf_v1_create_params paramsId) = do
    dmabufSet <- newIORef []
    paramsModifier <- newIORef 0
    sampling_device <- newIORef Nothing
    void . registerObject msg paramsId $ \ref -> ZwpLinuxBufferParamsV1{..}
    forwardMessage dmabuf msg
  onRequest dmabuf msg@(Request_zwp_linux_dmabuf_v1_get_surface_feedback feedbackId surface) = do
    void . registerObject msg feedbackId =<< newFeedback (Just surface)
    forwardMessage dmabuf msg
  onRequest dmabuf msg@(Request_zwp_linux_dmabuf_v1_get_default_feedback feedbackId) = do
    void . registerObject msg feedbackId =<< newFeedback Nothing
    forwardMessage dmabuf msg

  onEvent dmabuf msg = do
    case msg of
      Event_zwp_linux_dmabuf_v1_format{} -> logDebug "deprecated since v4, superseded by feedback"
      Event_zwp_linux_dmabuf_v1_modifier{} -> logDebug "deprecated since v4, superseded by feedback"
    forwardMessage dmabuf msg

-- }}}

-- ZwpLinuxBufferParamsV1 {{{
instance Object ZwpLinuxBufferParamsV1 where
  type IfaceOf ZwpLinuxBufferParamsV1 = Zwp_linux_buffer_params_v1
  onRequest params msg@Request_zwp_linux_buffer_params_v1_destroy =
    forwardAndDrop params msg
  onRequest params msg@(Request_zwp_linux_buffer_params_v1_add dmabufFd dmabufPlaneIdx dmabufOffset dmabufStride modifier_hi modifier_lo) = do
    let dmabufModifier :: Word64 = shiftL (fromIntegral modifier_hi) 32 .|. fromIntegral modifier_lo
    -- The first plane sets the modifier, and every other plane must use the same one.
    planes <- readIORef params.dmabufSet
    if null planes
      then atomicWriteIORef params.paramsModifier dmabufModifier
      else do
        modifier <- readIORef params.paramsModifier
        unless (dmabufModifier == modifier)
          $ protocolViolation Unrecoverable msg params Enum_zwp_linux_buffer_params_v1_error_invalid_format [wl|zwp_linux_buffer_params_v1.add: all planes must use the same modifier|]
    atomicModifyIORef' params.dmabufSet $ \ds -> (Dmabuf{dmabufFd, dmabufOffset, dmabufStride, dmabufPlaneIdx} : ds, ())
    forwardMessage params msg
  onRequest params msg@Request_zwp_linux_buffer_params_v1_create{} =
    forwardMessage params msg
  onRequest params msg@(Request_zwp_linux_buffer_params_v1_create_immed bufferId width height format flags) = do
    modifier <- readIORef params.paramsModifier
    dmabufs <- atomicModifyIORef' params.dmabufSet ([],)
    fdsOpen <- newIORef ()
    -- On the client the fds belong to the application.
    onServer . void . liftIO . mkWeakIORef fdsOpen $ forM_ dmabufs (closeFd . (.dmabufFd))
    identity <- liftIO newUnique
    void . registerObject msg bufferId $ \ref -> WlBuffer{ref, width, height, buffer = Buffer DmabufBuffer{..}, identity}
    forwardMessage params msg
  onRequest params msg@(Request_zwp_linux_buffer_params_v1_set_sampling_device dev) = do
    atomicWriteIORef params.sampling_device $ Just dev
    forwardMessage params msg

  onEvent obj msg = case msg of
    Event_zwp_linux_buffer_params_v1_created _ -> do
      -- The created wl_buffer is not registered yet.
      stub obj msg
      forwardMessage obj msg
    Event_zwp_linux_buffer_params_v1_failed -> forwardMessage obj msg

-- }}}

-- ZwpLinuxDmabufFeedbackV1 {{{
instance Object ZwpLinuxDmabufFeedbackV1 where
  type IfaceOf ZwpLinuxDmabufFeedbackV1 = Zwp_linux_dmabuf_feedback_v1
  onRequest feedback msg@Request_zwp_linux_dmabuf_feedback_v1_destroy =
    forwardAndDrop feedback msg

  onEvent feedback msg@Event_zwp_linux_dmabuf_feedback_v1_done = do
    fstate <- readIORef feedback.pendingFeedbackState
    atomicWriteIORef feedback.feedbackState fstate
    forwardMessage feedback msg
  onEvent feedback msg@(Event_zwp_linux_dmabuf_feedback_v1_format_table fd size) = do
    -- The client reads the table and closes the fd. The compositor only sends it.
    onClient $ do
      -- The compositor shares the table read-only. Each entry is a u32 format, 4 bytes of padding, then a u64 modifier.
      let entries = fromIntegral size `div` 16
          readTable
            | entries == 0 = pure []
            | otherwise =
                bracket
                  (mmap nullPtr (fromIntegral size) protRead (mkMmapFlags mapPrivate mempty) fd 0)
                  (\ptr -> munmap ptr (fromIntegral size))
                  $ \ptr ->
                    -- From the last entry back, so the list is built without a stack frame per entry.
                    let go n table
                          | n < 0 = pure table
                          | otherwise = do
                              let entry = ptr `plusPtr` (16 * n)
                              format <- peek $ castPtr entry
                              modifier <- peek $ entry `plusPtr` 8
                              go (n - 1) ((format, modifier) : table)
                     in go (entries - 1) []
      result <- liftIO $ try readTable `finally` closeFd fd
      case result of
        Left MmapException -> logWarn "could not map the dmabuf format table"
        Right formatTable -> atomicModifyIORef' feedback.pendingFeedbackState $ (,()) . (\x -> x{formatTable})
    forwardMessage feedback msg
  onEvent feedback msg@(Event_zwp_linux_dmabuf_feedback_v1_main_device _) = do
    stubDeprecated feedback msg -- deprecated since v6
    forwardMessage feedback msg
  onEvent feedback msg@Event_zwp_linux_dmabuf_feedback_v1_tranche_done = do
    atomicModifyIORef' feedback.pendingFeedbackState $ \s -> (s{tranches = s.tranches <> [s.pendingTranche], pendingTranche = emptyTranche}, ())
    forwardMessage feedback msg
  onEvent feedback msg@(Event_zwp_linux_dmabuf_feedback_v1_tranche_flags trancheFlags) = do
    atomicModifyIORef' feedback.pendingFeedbackState $ \s -> (s{pendingTranche = s.pendingTranche{trancheFlags}}, ())
    forwardMessage feedback msg
  onEvent feedback msg@(Event_zwp_linux_dmabuf_feedback_v1_tranche_formats format) = do
    atomicModifyIORef' feedback.pendingFeedbackState $ \s -> (s{pendingTranche = s.pendingTranche{trancheFormats = format : s.pendingTranche.trancheFormats}}, ())
    forwardMessage feedback msg
  onEvent feedback msg@(Event_zwp_linux_dmabuf_feedback_v1_tranche_target_device targetDevice) = do
    atomicModifyIORef' feedback.pendingFeedbackState $ \s -> (s{pendingTranche = s.pendingTranche{targetDevice}}, ())
    forwardMessage feedback msg

-- }}}
-- }}}

-- | The implemented globals of the @linux_dmabuf_v1@ protocol, to advertise and bind.
linux_dmabuf_v1Table :: ProtocolTable
linux_dmabuf_v1Table = globalTable Globals_linux_dmabuf_v1

-- vim: foldmethod=marker
