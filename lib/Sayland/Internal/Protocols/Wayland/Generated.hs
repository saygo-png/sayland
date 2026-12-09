{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

-- | Description: Generated from @xml-protocols\/wayland.xml@.
module Sayland.Internal.Protocols.Wayland.Generated (module Sayland.Internal.Protocols.Wayland.Generated) where

import Sayland.Internal.Codegen
import Sayland.Internal.Core
import Sayland.Internal.Prelude

$(generateProtocol "xml-protocols/wayland.xml")
