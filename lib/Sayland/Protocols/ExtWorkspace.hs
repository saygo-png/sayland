-- | Description: Implementation of @wayland-protocols\/staging\/ext-workspace-v1@.
module Sayland.Protocols.ExtWorkspace (
  -- * Implementation
  module Sayland.Internal.Protocols.ExtWorkspace,

  -- * Generated
  module Sayland.Internal.Protocols.ExtWorkspace.Generated,
) where

import Sayland.Internal.Protocols.ExtWorkspace hiding (addToGroup, getWorkspace, removeAllWorkspaces, removeFromAllGroups, removeFromGroup)
import Sayland.Internal.Protocols.ExtWorkspace.Generated
