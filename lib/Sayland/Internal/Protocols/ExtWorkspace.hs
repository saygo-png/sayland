{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_HADDOCK not-home #-}

-- | Description: Internals of Sayland.Protocols.ExtWorkspace
module Sayland.Internal.Protocols.ExtWorkspace (module Sayland.Internal.Protocols.ExtWorkspace) where

import Control.Monad
import Control.Monad.IO.Class
import Data.Foldable
import Data.Maybe
import Sayland.Internal.Codegen
import Sayland.Internal.Core
import Sayland.Internal.Object
import Sayland.Internal.Prelude
import Sayland.Internal.Protocols.Wayland
import Sayland.Wire

$(generateProtocol "xml-protocols/ext-workspace-v1.xml")

-- Objects {{{

-- | The object implementing t'Ext_workspace_manager_v1'.
data ExtWorkspaceManagerV1 = ExtWorkspaceManagerV1 {wlid :: TObjectID Ext_workspace_manager_v1, stopped :: TVar Bool}

-- | The object implementing t'Ext_workspace_group_handle_v1'.
data ExtWorkspaceGroupHandleV1 = ExtWorkspaceGroupHandleV1
  { wlid :: TObjectID Ext_workspace_group_handle_v1
  , groupWorkspaces :: TVar [ExtWorkspaceHandleV1]
  , alive :: TVar Bool
  }

-- | The object implementing t'Ext_workspace_handle_v1'.
data ExtWorkspaceHandleV1 = ExtWorkspaceHandleV1
  { wlid :: TObjectID Ext_workspace_handle_v1
  , workspaceGroups :: TVar [ExtWorkspaceGroupHandleV1]
  , hasId :: TVar Bool
  , alive :: TVar Bool
  }

-- | Add a workspace to a group, unless either was destroyed.
addToGroup :: ExtWorkspaceGroupHandleV1 -> ExtWorkspaceHandleV1 -> STM ()
addToGroup group workspace = do
  groupAlive <- readTVar group.alive
  workspaceAlive <- readTVar workspace.alive
  when (groupAlive && workspaceAlive) $ do
    removeFromGroup group workspace
    modifyTVar' group.groupWorkspaces (workspace :)
    modifyTVar' workspace.workspaceGroups (group :)

-- | Remove a workspace from a group.
removeFromGroup :: ExtWorkspaceGroupHandleV1 -> ExtWorkspaceHandleV1 -> STM ()
removeFromGroup group workspace = do
  modifyTVar' group.groupWorkspaces $ filter (\w -> w.wlid /= workspace.wlid)
  modifyTVar' workspace.workspaceGroups $ filter (\g -> g.wlid /= group.wlid)

-- | Remove all workspaces from a group.
removeAllWorkspaces :: ExtWorkspaceGroupHandleV1 -> STM ()
removeAllWorkspaces group = readTVar group.groupWorkspaces >>= traverse_ (removeFromGroup group)

-- | Remove a workspace from all of its groups.
removeFromAllGroups :: ExtWorkspaceHandleV1 -> STM ()
removeFromAllGroups workspace = readTVar workspace.workspaceGroups >>= traverse_ (`removeFromGroup` workspace)

-- | Look up the workspace an event refers to. Only the compositor checks it exists,
-- a client can receive an event referring to a workspace it already destroyed.
getWorkspace :: (Message m) => m -> TObjectID Ext_workspace_handle_v1 -> Wayland p (Maybe ExtWorkspaceHandleV1)
getWorkspace msg workspaceId = do
  workspace <- getInterface workspaceId
  when (isNothing workspace)
    . onServer
    $ protocolViolation Unrecoverable msg wlDisplayId Err_invalid_object [wl|ext_workspace_group_handle_v1: workspace does not exist|]
  pure workspace

-- }}}

-- Implementations {{{
-- ExtWorkspaceManagerV1 {{{
instance Global ExtWorkspaceManagerV1 where
  global i = ExtWorkspaceManagerV1 i <$> newTVarIO False

instance Object ExtWorkspaceManagerV1 where
  type IfaceOf ExtWorkspaceManagerV1 = Ext_workspace_manager_v1
  onRequest manager msg = do
    stopped <- atomically $ case msg of
      Request_ext_workspace_manager_v1_commit -> readTVar manager.stopped
      Request_ext_workspace_manager_v1_stop -> swapTVar manager.stopped True
    when stopped
      $ protocolViolation Recoverable msg wlDisplayId Err_invalid_object [wl|ext_workspace_manager_v1: request after stop|]
    forwardMessage manager msg

  onEvent manager msg@(Event_ext_workspace_manager_v1_workspace_group groupId) = do
    group <- atomically $ do
      groupWorkspaces <- newTVar []
      alive <- newTVar True
      pure ExtWorkspaceGroupHandleV1{wlid = groupId, groupWorkspaces, alive}
    registerObject msg group
    forwardMessage manager msg
  onEvent manager msg@(Event_ext_workspace_manager_v1_workspace workspaceId) = do
    workspace <- atomically $ do
      workspaceGroups <- newTVar []
      hasId <- newTVar False
      alive <- newTVar True
      pure ExtWorkspaceHandleV1{wlid = workspaceId, workspaceGroups, hasId, alive}
    registerObject msg workspace
    forwardMessage manager msg
  onEvent manager msg@Event_ext_workspace_manager_v1_done =
    forwardMessage manager msg
  onEvent manager msg@Event_ext_workspace_manager_v1_finished =
    forwardAndDrop manager msg

-- }}}

-- ExtWorkspaceGroupHandleV1 {{{
instance Object ExtWorkspaceGroupHandleV1 where
  type IfaceOf ExtWorkspaceGroupHandleV1 = Ext_workspace_group_handle_v1
  onRequest group msg@Request_ext_workspace_group_handle_v1_create_workspace{} =
    forwardMessage group msg
  onRequest group msg@Request_ext_workspace_group_handle_v1_destroy = do
    atomically $ writeTVar group.alive False >> removeAllWorkspaces group
    forwardAndDrop group msg

  onEvent group msg@Event_ext_workspace_group_handle_v1_capabilities{} =
    forwardMessage group msg
  onEvent group msg@Event_ext_workspace_group_handle_v1_output_enter{} =
    forwardMessage group msg
  onEvent group msg@Event_ext_workspace_group_handle_v1_output_leave{} =
    forwardMessage group msg
  onEvent group msg@(Event_ext_workspace_group_handle_v1_workspace_enter workspaceId) = do
    workspace <- getWorkspace msg workspaceId
    for_ workspace $ atomically . addToGroup group
    forwardMessage group msg
  onEvent group msg@(Event_ext_workspace_group_handle_v1_workspace_leave workspaceId) = do
    workspace <- getWorkspace msg workspaceId
    for_ workspace $ atomically . removeFromGroup group
    forwardMessage group msg
  onEvent group msg@Event_ext_workspace_group_handle_v1_removed = do
    workspaces <- liftIO $ readTVarIO group.groupWorkspaces
    unless (null workspaces)
      $ protocolViolation Recoverable msg group Err_implementation [wl|ext_workspace_group_handle_v1.removed: group still has workspaces|]
    atomically $ removeAllWorkspaces group
    forwardMessage group msg

-- }}}

-- ExtWorkspaceHandleV1 {{{
instance Object ExtWorkspaceHandleV1 where
  type IfaceOf ExtWorkspaceHandleV1 = Ext_workspace_handle_v1
  onRequest workspace msg@Request_ext_workspace_handle_v1_destroy = do
    atomically $ writeTVar workspace.alive False >> removeFromAllGroups workspace
    forwardAndDrop workspace msg
  onRequest workspace msg@Request_ext_workspace_handle_v1_activate =
    forwardMessage workspace msg
  onRequest workspace msg@Request_ext_workspace_handle_v1_deactivate =
    forwardMessage workspace msg
  onRequest workspace msg@(Request_ext_workspace_handle_v1_assign groupId) =
    getInterface groupId >>= \case
      Just ExtWorkspaceGroupHandleV1{} -> forwardMessage workspace msg
      Nothing -> protocolViolation Unrecoverable msg wlDisplayId Err_invalid_object [wl|ext_workspace_handle_v1.assign: workspace group does not exist|]
  onRequest workspace msg@Request_ext_workspace_handle_v1_remove =
    forwardMessage workspace msg

  onEvent workspace msg@Event_ext_workspace_handle_v1_id{} = do
    hadId <- atomically $ swapTVar workspace.hasId True
    when hadId
      $ protocolViolation Recoverable msg workspace Err_implementation [wl|ext_workspace_handle_v1.id: sent more than once|]
    forwardMessage workspace msg
  onEvent workspace msg@Event_ext_workspace_handle_v1_name{} =
    forwardMessage workspace msg
  onEvent workspace msg@Event_ext_workspace_handle_v1_coordinates{} =
    forwardMessage workspace msg
  onEvent workspace msg@Event_ext_workspace_handle_v1_state{} =
    forwardMessage workspace msg
  onEvent workspace msg@Event_ext_workspace_handle_v1_capabilities{} =
    forwardMessage workspace msg
  onEvent workspace msg@Event_ext_workspace_handle_v1_removed = do
    groups <- liftIO $ readTVarIO workspace.workspaceGroups
    unless (null groups)
      $ protocolViolation Recoverable msg workspace Err_implementation [wl|ext_workspace_handle_v1.removed: workspace still belongs to a group|]
    atomically $ removeFromAllGroups workspace
    forwardMessage workspace msg

-- }}}
-- }}}

-- | The implemented globals of the @ext_workspace_v1@ protocol, to advertise and bind.
ext_workspace_v1Table :: ProtocolTable
ext_workspace_v1Table = globalTable Globals_ext_workspace_v1

-- vim: foldmethod=marker
