{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

-- | Description: Generated from @xml-protocols\/linux-dmabuf-v1.xml@.
module Sayland.Internal.Protocols.DmaBuf.Generated (module Sayland.Internal.Protocols.DmaBuf.Generated) where

import Sayland.Internal.Codegen
import Sayland.Internal.Core
import Sayland.Internal.Protocols.Wayland.Generated

$(generateProtocol "xml-protocols/linux-dmabuf-v1.xml")
