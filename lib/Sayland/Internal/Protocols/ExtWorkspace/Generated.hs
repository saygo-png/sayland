{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

-- | Description: Generated from @xml-protocols\/ext-workspace-v1.xml@.
module Sayland.Internal.Protocols.ExtWorkspace.Generated (module Sayland.Internal.Protocols.ExtWorkspace.Generated) where

import Sayland.Internal.Codegen
import Sayland.Internal.Core
import Sayland.Internal.Protocols.Wayland.Generated

$(generateProtocol "xml-protocols/ext-workspace-v1.xml")
