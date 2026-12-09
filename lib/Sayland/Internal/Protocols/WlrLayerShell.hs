{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_HADDOCK not-home #-}

-- | Description: Internals of Sayland.Protocols.WlrLayerShell
module Sayland.Internal.Protocols.WlrLayerShell (module Sayland.Internal.Protocols.WlrLayerShell) where

import Sayland.Internal.Codegen
import Sayland.Internal.Core
import Sayland.Internal.Prelude
import Sayland.Internal.Protocols.Wayland
import Sayland.Internal.Protocols.XdgShell

$(loadProtocolFileEnums "xml-protocols/wlr-layer-shell-unstable-v1.xml")

-- Interfaces {{{
newtype Zwlr_layer_shell_v1 = Zwlr_layer_shell_v1 {wlid :: TObjectID Zwlr_layer_shell_v1}

newtype Zwlr_layer_surface_v1 = Zwlr_layer_surface_v1 {wlid :: TObjectID Zwlr_layer_surface_v1}

-- }}}

$(loadProtocolFile wlFormatter "xml-protocols/wlr-layer-shell-unstable-v1.xml")

-- Implementations {{{
-- zwlr_layer_shell_v1 {{{
instance Global Zwlr_layer_shell_v1

instance Object Zwlr_layer_shell_v1 where
  type IfaceOf Zwlr_layer_shell_v1 = Zwlr_layer_shell_v1
  onRequest shell msg@(Request_zwlr_layer_shell_v1_get_layer_surface layerSurfaceId _surfaceId _outputId _layer _namespace) = do
    registerObject msg Zwlr_layer_surface_v1{wlid = layerSurfaceId}
    forwardMessage shell msg
  onRequest shell msg@Request_zwlr_layer_shell_v1_destroy =
    forwardAndDrop shell msg

  onEvent _ = \case {}

-- }}}

-- TODO: Zwlr_layer_surface_v1 {{{
instance Object Zwlr_layer_surface_v1 where
  type IfaceOf Zwlr_layer_surface_v1 = Zwlr_layer_surface_v1
  onRequest obj msg@Request_zwlr_layer_surface_v1_destroy =
    forwardAndDrop obj msg
  onRequest obj msg = do
    stub obj msg
    forwardMessage obj msg

  onEvent obj msg = do
    stub obj msg
    forwardMessage obj msg

-- }}}
-- }}}

-- | The implemented globals of the @wlr_layer_shell_unstable_v1@ protocol, to advertise and bind.
wlr_layer_shell_unstable_v1Table :: ProtocolTable
wlr_layer_shell_unstable_v1Table = globalTable Globals_wlr_layer_shell_unstable_v1

-- vim: foldmethod=marker
