{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

-- | Description: Generated from @xml-protocols\/fifo-v1.xml@.
module Sayland.Internal.Protocols.Fifo.Generated (module Sayland.Internal.Protocols.Fifo.Generated) where

import Sayland.Internal.Codegen
import Sayland.Internal.Core
import Sayland.Internal.Prelude
import Sayland.Internal.Protocols.Wayland.Generated

$(generateProtocol "xml-protocols/fifo-v1.xml")
