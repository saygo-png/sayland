{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_HADDOCK not-home #-}

-- | Description: Internals of Sayland.Protocols.WlrLayerShell
module Sayland.Internal.Protocols.WlrLayerShell (module Sayland.Internal.Protocols.WlrLayerShell) where

import Control.Monad (join, unless, void, when)
import Data.Foldable (toList, traverse_)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Maybe (isJust)
import Data.Typeable (cast)
import Sayland.Internal.Core
import Sayland.Internal.Object
import Sayland.Internal.Prelude
import Sayland.Internal.Protocols.Wayland
import Sayland.Internal.Protocols.Wayland.Generated
import Sayland.Internal.Protocols.WlrLayerShell.Generated
import Sayland.Wire

-- Objects {{{

-- | The object implementing t'Zwlr_layer_shell_v1'.
newtype ZwlrLayerShellV1 = ZwlrLayerShellV1 {ref :: ObjRef Zwlr_layer_shell_v1}

-- | The object implementing t'Zwlr_layer_surface_v1'.
data ZwlrLayerSurfaceV1 = ZwlrLayerSurfaceV1
  { ref :: ObjRef Zwlr_layer_surface_v1
  , surface :: ObjRef Wl_surface
  , output :: Maybe (ObjRef Wl_output)
  -- ^ `Nothing` lets the compositor pick the output.
  , namespace :: WlText
  , layerState :: TVar LayerState
  -- ^ The state as of the surface's last applied commit.
  , pending :: TMVar LayerPending
  -- ^ Empty when there is nothing to answer.
  , acked :: TVar (Maybe LayerConfigure)
  }

-- | The double-buffered state of a layer surface, applied on commit.
data LayerState = LayerState
  { layer :: Enum_zwlr_layer_shell_v1_layer
  , requestedSize :: (Word32, Word32)
  -- ^ Width and height, 0 for one the compositor picks.
  , anchor :: Enum_zwlr_layer_surface_v1_anchor
  , exclusiveZone :: Int32
  , margin :: Margin
  , keyboardInteractivity :: Enum_zwlr_layer_surface_v1_keyboard_interactivity
  }
  deriving stock (Eq, Show)

data Margin = Margin {top :: Int32, right :: Int32, bottom :: Int32, left :: Int32}
  deriving stock (Eq, Show)

data LayerConfigure = LayerConfigure {serial :: Word32, width :: Word32, height :: Word32}
  deriving stock (Eq, Show)

-- | What the client of a layer surface has to answer.
data LayerPending
  = -- | The configure events not acked yet, oldest first.
    LayerUnacked (NonEmpty LayerConfigure)
  | -- | The compositor no longer shows the surface.
    LayerClosed
  deriving stock (Eq, Show)

initialLayerState :: Enum_zwlr_layer_shell_v1_layer -> LayerState
initialLayerState layer =
  LayerState
    { layer
    , requestedSize = (0, 0)
    , anchor = Enum_zwlr_layer_surface_v1_anchor{anchor_top = False, anchor_bottom = False, anchor_left = False, anchor_right = False}
    , exclusiveZone = 0
    , margin = Margin{top = 0, right = 0, bottom = 0, left = 0}
    , keyboardInteractivity = Enum_zwlr_layer_surface_v1_keyboard_interactivity_none
    }

-- }}}

-- Implementations {{{
-- zwlr_layer_shell_v1 {{{
instance Global ZwlrLayerShellV1

instance Object ZwlrLayerShellV1 where
  type IfaceOf ZwlrLayerShellV1 = Zwlr_layer_shell_v1
  onRequest shell msg@(Request_zwlr_layer_shell_v1_get_layer_surface layerSurfaceId surface output layer namespace) = do
    surfaceObj <- readObjRef surface >>= maybe (protocolViolation Unrecoverable msg wlDisplayId Err_invalid_object [wl|zwlr_layer_shell_v1: wl_surface no longer exists|]) pure
    SurfaceRole role <- readIORef surfaceObj.role
    unless (isJust (cast role :: Maybe ()))
      $ protocolViolation Unrecoverable msg shell Enum_zwlr_layer_shell_v1_error_role [wl|get_layer_surface: wl_surface already has a role|]
    committed <- isJust . (.sBuffer) <$> readTVarIO surfaceObj.state
    attached <- isJust . join . (.cuBuffer) <$> readIORef surfaceObj.pendingState
    when (committed || attached)
      $ protocolViolation Unrecoverable msg shell Enum_zwlr_layer_shell_v1_error_already_constructed [wl|get_layer_surface: wl_surface has a buffer|]
    layerState <- newTVarIO $ initialLayerState layer
    pending <- atomically newEmptyTMVar
    acked <- newTVarIO Nothing
    layerSurface <- registerObject msg layerSurfaceId $ \ref -> ZwlrLayerSurfaceV1{ref, surface, output, namespace, layerState, pending, acked}
    atomicWriteIORef surfaceObj.role $ SurfaceRole layerSurface
    forwardMessage shell msg
  onRequest shell msg@Request_zwlr_layer_shell_v1_destroy =
    forwardAndDrop shell msg

  onEvent _ = \case {}

-- }}}

-- zwlr_layer_surface_v1 {{{

changeOnCommit :: ZwlrLayerSurfaceV1 -> Request_zwlr_layer_surface_v1 -> (LayerState -> LayerState) -> Wayland p Outbox
changeOnCommit layerSurface msg change = do
  let onApply cu = cu{cuOnApply = cu.cuOnApply <> [modifyTVar' layerSurface.layerState change]}
  readObjRef layerSurface.surface >>= traverse_ (\surface -> atomicModifyIORef' surface.pendingState $ \cu -> (onApply cu, ()))
  forwardMessage layerSurface msg

instance Object ZwlrLayerSurfaceV1 where
  type IfaceOf ZwlrLayerSurfaceV1 = Zwlr_layer_surface_v1
  onRequest layerSurface msg@(Request_zwlr_layer_surface_v1_set_size width height) =
    changeOnCommit layerSurface msg $ \s -> s{requestedSize = (width, height)}
  onRequest layerSurface msg@(Request_zwlr_layer_surface_v1_set_anchor anchor) =
    changeOnCommit layerSurface msg $ \s -> s{anchor}
  onRequest layerSurface msg@(Request_zwlr_layer_surface_v1_set_exclusive_zone zone) =
    changeOnCommit layerSurface msg $ \s -> s{exclusiveZone = zone}
  onRequest layerSurface msg@(Request_zwlr_layer_surface_v1_set_margin top right bottom left) =
    changeOnCommit layerSurface msg $ \s -> s{margin = Margin{top, right, bottom, left}}
  onRequest layerSurface msg@(Request_zwlr_layer_surface_v1_set_keyboard_interactivity keyboardInteractivity) =
    changeOnCommit layerSurface msg $ \s -> s{keyboardInteractivity}
  onRequest layerSurface msg@(Request_zwlr_layer_surface_v1_set_layer layer) =
    changeOnCommit layerSurface msg $ \s -> s{layer}
  onRequest layerSurface msg@Request_zwlr_layer_surface_v1_get_popup{} = do
    stub layerSurface msg
    forwardMessage layerSurface msg
  onRequest layerSurface msg@(Request_zwlr_layer_surface_v1_ack_configure serial) = do
    -- Acking a configure also drops the ones before it.
    found <-
      atomically $ tryReadTMVar layerSurface.pending >>= \case
        Just (LayerUnacked configures) -> case break ((== serial) . (.serial)) (toList configures) of
          (_, configure : later) -> do
            maybe (void $ tryTakeTMVar layerSurface.pending) (writeTMVar layerSurface.pending . LayerUnacked) (nonEmpty later)
            writeTVar layerSurface.acked (Just configure)
            pure True
          (_, []) -> pure False
        -- The ack may have been sent before the client got closed.
        Just LayerClosed -> pure True
        Nothing -> pure False
    unless found
      $ protocolViolation Unrecoverable msg layerSurface Enum_zwlr_layer_surface_v1_error_invalid_surface_state [wl|ack_configure: no configure event has this serial|]
    forwardMessage layerSurface msg
  onRequest layerSurface msg@Request_zwlr_layer_surface_v1_destroy = do
    readObjRef layerSurface.surface >>= traverse_ (\surface -> atomicWriteIORef surface.role $ SurfaceRole ())
    forwardAndDrop layerSurface msg

  onEvent layerSurface msg@(Event_zwlr_layer_surface_v1_configure serial width height) = do
    let configure = pure LayerConfigure{serial, width, height}
    atomically $ tryTakeTMVar layerSurface.pending >>= putTMVar layerSurface.pending . \case
      Just (LayerUnacked configures) -> LayerUnacked (configures <> configure)
      Just LayerClosed -> LayerClosed
      Nothing -> LayerUnacked configure
    forwardMessage layerSurface msg
  onEvent layerSurface msg@Event_zwlr_layer_surface_v1_closed = do
    atomically $ writeTMVar layerSurface.pending LayerClosed
    forwardMessage layerSurface msg

-- }}}
-- }}}

-- | The implemented globals of the @wlr_layer_shell_unstable_v1@ protocol, to advertise and bind.
wlr_layer_shell_unstable_v1Table :: ProtocolTable
wlr_layer_shell_unstable_v1Table = globalTable Globals_wlr_layer_shell_unstable_v1

-- vim: foldmethod=marker
