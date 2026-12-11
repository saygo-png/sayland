-- | Description: Implementation of @core\/wayland@.
module Sayland.Protocols.Wayland (
  -- * Implementation
  module Sayland.Internal.Protocols.Wayland,

  -- * Generated
  module Sayland.Internal.Protocols.Wayland.Generated,
) where

import Sayland.Internal.Protocols.Wayland hiding (applyContentUpdate, checkPeerIDOrder, contents, destroyHandedOver, handSourceOver, lastCommittedStack, mapShmPool, synchronizedParent, updateReady, wlDisplayId)
import Sayland.Internal.Protocols.Wayland.Generated
