{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

-- | Description: Generated from @xml-protocols\/xdg-shell.xml@.
module Sayland.Internal.Protocols.XdgShell.Generated (module Sayland.Internal.Protocols.XdgShell.Generated) where

import Sayland.Internal.Codegen
import Sayland.Internal.Core
import Sayland.Internal.Prelude
import Sayland.Internal.Protocols.Wayland.Generated

$(generateProtocol "xml-protocols/xdg-shell.xml")
