{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_HADDOCK not-home #-}

-- | Description: Internals of Sayland.Protocols.XdgShell
module Sayland.Internal.Protocols.XdgShell (module Sayland.Internal.Protocols.XdgShell) where

import Control.Monad
import Data.Data (cast)
import Data.Int
import Data.Maybe
import Sayland.Internal.Codegen
import Sayland.Internal.Core
import Sayland.Internal.Object
import Sayland.Internal.Prelude
import Sayland.Internal.Protocols.Wayland
import Sayland.Wire

$(generateProtocol "xml-protocols/xdg-shell.xml")

-- Objects {{{

-- | The object implementing t'Xdg_wm_base'.
newtype XdgWmBase = XdgWmBase {wlid :: TObjectID Xdg_wm_base}

-- TODO: xdgRole might be unnecessary, instead WlSurface.role should be used.

-- | The object implementing t'Xdg_surface'.
data XdgSurface = XdgSurface {wlid :: TObjectID Xdg_surface, wl_surface :: TObjectID Wl_surface, xdgRole :: IORef (Maybe XDGRole)}

-- | The object implementing t'Xdg_toplevel'.
data XdgToplevel = XdgToplevel
  { toplevel_xdg_surface :: TObjectID Xdg_surface
  , wlid :: TObjectID Xdg_toplevel
  , size :: IORef (Int32, Int32)
  , parent :: IORef (Maybe (TObjectID Xdg_toplevel))
  }

-- | The object implementing t'Xdg_popup'.
data XdgPopup = XdgPopup
  { popup_xdg_surface :: TObjectID Xdg_surface
  , wlid :: TObjectID Xdg_popup
  , parent :: Maybe (TObjectID Xdg_surface)
  , positioner :: TObjectID Xdg_positioner
  }

-- | The role an t'Xdg_surface' was given.
data XDGRole = XDGToplevel XdgToplevel | XDGPopup XdgPopup

-- | The object implementing t'Xdg_positioner'.
data XdgPositioner = XdgPositioner {wlid :: TObjectID Xdg_positioner, state :: IORef PositionerState}

-- | State tracking for t'Xdg_positioner'. 'Nothing' means the protocol default.
data PositionerState = PositionerState
  { psSize, psParentSize :: Maybe (Int32, Int32)
  , psAnchorRect :: Maybe Rectangle
  , psAnchor :: Maybe Enum_xdg_positioner_anchor
  , psGravity :: Maybe Enum_xdg_positioner_gravity
  , psConstraintAdjustment :: Maybe Enum_xdg_positioner_constraint_adjustment
  , psOffset :: Maybe (Int32, Int32)
  , psReactive :: Bool
  , psParentConfigure :: Maybe Word32
  }

-- }}}

-- Implementations {{{
-- XdgWmBase {{{

instance Global XdgWmBase

instance Object XdgWmBase where
  type IfaceOf XdgWmBase = Xdg_wm_base
  onRequest wm_base msg@Request_xdg_wm_base_destroy =
    forwardAndDrop wm_base msg
  onRequest wm_base msg@(Request_xdg_wm_base_create_positioner positionerId) = do
    state <- newIORef $ PositionerState Nothing Nothing Nothing Nothing Nothing Nothing Nothing False Nothing
    registerObject msg XdgPositioner{wlid = positionerId, state}
    forwardMessage wm_base msg
  onRequest wm_base msg@(Request_xdg_wm_base_get_xdg_surface xdgSurfaceId surfaceId) = do
    getInterface surfaceId >>= \case
      Just _ -> do
        -- TODO there are 3 checks to be made beforehand.
        ref <- newIORef Nothing
        registerObject msg XdgSurface{wlid = xdgSurfaceId, wl_surface = surfaceId, xdgRole = ref}
        forwardMessage wm_base msg
      Nothing -> protocolViolation Unrecoverable msg wlDisplayId Err_invalid_object [wl|xdg_wm_base: get_xdg_surface called on a non-surface object|]
  onRequest wm_base msg@Request_xdg_wm_base_pong{} =
    forwardMessage wm_base msg

  onEvent wm_base msg@(Event_xdg_wm_base_ping serial) = do
    forwarded <- forwardMessage wm_base msg
    pong <- onClient . emitMsg wm_base $ Request_xdg_wm_base_pong serial
    pure $ forwarded <> pong

-- }}}

-- XdgPositioner {{{

instance Object XdgPositioner where
  type IfaceOf XdgPositioner = Xdg_positioner
  onRequest positioner msg@Request_xdg_positioner_destroy =
    forwardAndDrop positioner msg
  onRequest positioner msg = do
    let set f = atomicModifyIORef' positioner.state $ \s -> (f s, ())
        invalidInput = protocolViolation Unrecoverable msg positioner Enum_xdg_positioner_error_invalid_input
    case msg of
      Request_xdg_positioner_set_size w h -> do
        when (w <= 0 || h <= 0) $ invalidInput [wl|xdg_positioner.set_size: size must be positive|]
        set $ \s -> s{psSize = Just (w, h)}
      Request_xdg_positioner_set_anchor_rect x y w h -> do
        when (w < 0 || h < 0) $ invalidInput [wl|xdg_positioner.set_anchor_rect: size must not be negative|]
        set $ \s -> s{psAnchorRect = Just Rectangle{position = (x, y), size = (w, h)}}
      Request_xdg_positioner_set_anchor a -> set $ \s -> s{psAnchor = Just a}
      Request_xdg_positioner_set_gravity g -> set $ \s -> s{psGravity = Just g}
      Request_xdg_positioner_set_constraint_adjustment c -> set $ \s -> s{psConstraintAdjustment = Just c}
      Request_xdg_positioner_set_offset x y -> set $ \s -> s{psOffset = Just (x, y)}
      Request_xdg_positioner_set_reactive -> set $ \s -> s{psReactive = True}
      Request_xdg_positioner_set_parent_size w h -> set $ \s -> s{psParentSize = Just (w, h)}
      Request_xdg_positioner_set_parent_configure serial -> set $ \s -> s{psParentConfigure = Just serial}
    forwardMessage positioner msg

  onEvent _ = \case {}

-- }}}

-- XdgSurface {{{

instance Object XdgSurface where
  type IfaceOf XdgSurface = Xdg_surface
  onRequest xdg_surface msg@Request_xdg_surface_destroy = do
    roleAlive <-
      readIORef xdg_surface.xdgRole >>= \case
        Nothing -> pure False
        Just (XDGToplevel toplevel) -> isJust <$> getInterface toplevel.wlid
        Just (XDGPopup popup) -> isJust <$> getInterface popup.wlid
    when roleAlive
      $ protocolViolation Unrecoverable msg xdg_surface Enum_xdg_surface_error_defunct_role_object [wl|destroyed before its role object|]
    getInterface xdg_surface.wl_surface >>= \case
      Just surfaceObj -> atomicWriteIORef surfaceObj.role $ SurfaceRole ()
      Nothing -> pass
    forwardAndDrop xdg_surface msg
  onRequest xdg_surface msg@(Request_xdg_surface_get_toplevel toplevelId) = do
    surfaceObj <- getInterface xdg_surface.wl_surface >>= maybe (protocolViolation Unrecoverable msg wlDisplayId Err_invalid_object [wl|xdg_surface: wl_surface no longer exists|]) pure
    SurfaceRole role <- readIORef surfaceObj.role
    unless (isJust (cast role :: Maybe ()))
      $ protocolViolation Unrecoverable msg xdg_surface Enum_xdg_surface_error_already_constructed [wl|surface already has a role|]
    size <- newIORef (0, 0)
    parent <- newIORef Nothing
    let toplevelObject = XdgToplevel{wlid = toplevelId, toplevel_xdg_surface = xdg_surface.wlid, size, parent}
    registerObject msg toplevelObject
    atomicWriteIORef xdg_surface.xdgRole $ Just $ XDGToplevel toplevelObject
    atomicWriteIORef surfaceObj.role $ SurfaceRole toplevelObject
    forwardMessage xdg_surface msg
  onRequest xdg_surface msg@(Request_xdg_surface_get_popup popupId popupParent popupPositioner) = do
    surfaceObj <- getInterface xdg_surface.wl_surface >>= maybe (protocolViolation Unrecoverable msg wlDisplayId Err_invalid_object [wl|xdg_surface: wl_surface no longer exists|]) pure
    SurfaceRole role <- readIORef surfaceObj.role
    unless (isJust (cast role :: Maybe ()))
      $ protocolViolation Unrecoverable msg xdg_surface Enum_xdg_surface_error_already_constructed [wl|xdg_surface: surface already has a role|]
    let popupObject = XdgPopup{wlid = popupId, parent = popupParent, positioner = popupPositioner, popup_xdg_surface = xdg_surface.wlid}
    registerObject msg popupObject
    atomicWriteIORef xdg_surface.xdgRole $ Just $ XDGPopup popupObject
    atomicWriteIORef surfaceObj.role $ SurfaceRole popupObject
    forwardMessage xdg_surface msg
  onRequest xdg_surface msg@Request_xdg_surface_set_window_geometry{} = do
    stub xdg_surface msg
    forwardMessage xdg_surface msg
  onRequest xdg_surface msg@Request_xdg_surface_ack_configure{} =
    forwardMessage xdg_surface msg

  onEvent xdg_surface msg@(Event_xdg_surface_configure serial) = do
    forwarded <- forwardMessage xdg_surface msg
    ack <- onClient . emitMsg xdg_surface $ Request_xdg_surface_ack_configure serial
    pure $ forwarded <> ack

-- }}}

-- XdgToplevel {{{

instance Object XdgToplevel where
  type IfaceOf XdgToplevel = Xdg_toplevel
  onRequest toplevel msg@Request_xdg_toplevel_destroy =
    forwardAndDrop toplevel msg
  onRequest toplevel msg = do
    case msg of
      -- A null parent (id 0) unsets it.
      Request_xdg_toplevel_set_parent parent -> atomicWriteIORef toplevel.parent parent
      _ -> stub toplevel msg
    forwardMessage toplevel msg

  onEvent toplevel msg = do
    case msg of
      Event_xdg_toplevel_configure w h _ -> atomicWriteIORef toplevel.size (w, h)
      _ -> stub toplevel msg
    forwardMessage toplevel msg

-- }}}

-- XdgPopup {{{

instance Object XdgPopup where
  type IfaceOf XdgPopup = Xdg_popup
  onRequest popup msg@Request_xdg_popup_destroy =
    forwardAndDrop popup msg
  onRequest popup msg = do
    stub popup msg
    forwardMessage popup msg

  onEvent obj msg = do
    stub obj msg
    forwardMessage obj msg

-- }}}
-- }}}

-- | The implemented globals of the @xdg_shell@ protocol, to advertise and bind.
xdg_shellTable :: ProtocolTable
xdg_shellTable = globalTable Globals_xdg_shell

-- vim: foldmethod=marker
