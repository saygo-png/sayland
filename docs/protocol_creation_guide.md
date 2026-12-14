# Protocol Implementation

This doc explains how to implement a protocol (such as wayland-core, xdg-shell, etc.) in Sayland.

Let's assume your protocol is [Fifo Protocol](https://wayland.app/protocols/fifo-v1) in `xml-protocols/fifo-v1.xml`.

A protocol is three modules:

- `Sayland.Internal.Protocols.Fifo.Generated` holds everything generated from the XML.
- `Sayland.Internal.Protocols.Fifo` holds the hand-written objects that implement the interfaces.
- `Sayland.Protocols.Fifo` is the public API, which re-exports both, in a section each.

## The generated module

Create `lib/Sayland/Internal/Protocols/Fifo/Generated.hs`. It only splices the protocol in:

```hs
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

-- | Description: Generated from @xml-protocols\/fifo-v1.xml@.
module Sayland.Internal.Protocols.Fifo.Generated (module Sayland.Internal.Protocols.Fifo.Generated) where

import Sayland.Internal.Codegen
import Sayland.Internal.Core
import Sayland.Internal.Prelude
import Sayland.Internal.Protocols.Wayland.Generated -- fifo refers to wl_surface.

$(generateProtocol "xml-protocols/fifo-v1.xml")
```

For each interface this generates its enums (`Enum_wp_fifo_v1_error`), its messages (`Request_wp_fifo_v1`,
`Event_wp_fifo_v1`), and an empty type named after it (`Wp_fifo_v1`) with an `Interface` instance.
Those types are what IDs and references refer to: `TObjectID Wp_fifo_v1`, `ObjRef Wp_fifo_v1`.
Each request and each value of an enum that isn't a bitfield gets a label, so `#set_barrier` can be written for
`Request_wp_fifo_v1_set_barrier` wherever the type is known. Patterns still need the full name.
The label of a request takes the new ID last, so `newObject` can fill it in: `newObject manager $ #get_fifo surface.ref`.
It also generates the list of the protocol's globals (`Globals_fifo_v1`).
If the protocol refers to interfaces of another protocol, import that protocol's generated module.

To read what the splice generates, run `cabal run unrollTH`.

## The implementation module

Create `lib/Sayland/Internal/Protocols/Fifo.hs`. This is where the hand-written code goes:

```hs
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_HADDOCK not-home #-}

-- | Description: Internals of Sayland.Protocols.Fifo
module Sayland.Internal.Protocols.Fifo (module Sayland.Internal.Protocols.Fifo) where

import Control.Monad (void, when)
import Data.Typeable (cast)
import Sayland.Internal.Core
import Sayland.Internal.Object
import Sayland.Internal.Prelude
import Sayland.Internal.Protocols.Fifo.Generated
import Sayland.Internal.Protocols.Wayland -- for the WlSurface object
import Sayland.Internal.Protocols.Wayland.Generated -- for the Wl_surface interface
```

Define an object for every interface: a record named in CamelCase, holding its ID and any state it keeps.
`Wp_fifo_manager_v1` has no state, but every object carries a `ref`.
It's also a Wayland global, because it has no creation requests. It's what a client binds to to access other interfaces defined in the protocol.

The fields of `WpFifoV1` come from the signature of its creation request `wp_fifo_manager_v1::get_fifo` defined in the xml.
A nice way to view these signatures is using [wayland.app](https://wayland.app/protocols/fifo-v1#wp_fifo_manager_v1:request:get_fifo).
It formats them like this: `get_fifo(id: new_id<wp_fifo_v1>, surface: object<wl_surface>)`
We translate `new_id<wp_fifo_v1>` to `TObjectID Wp_fifo_v1`, and `surface: object<wl_surface>` to `ObjRef Wl_surface`.
An object keeps a reference to itself, `ref`, and references to the objects it needs, like the surface.

```hs
-- Objects {{{
newtype WpFifoManagerV1 = WpFifoManagerV1 {ref :: ObjRef Wp_fifo_manager_v1}

data WpFifoV1 = WpFifoV1 {ref :: ObjRef Wp_fifo_v1, fifoSurface :: ObjRef Wl_surface}

-- }}}
```

A protocol can add state to `wl_surface` without core knowing about it.
The fifo barrier belongs to the surface, so it is kept in the surface's extensions, one value per type:

```hs
newtype FifoBarrier = FifoBarrier (TVar Bool)

fifoBarrier :: WlSurface -> STM (TVar Bool)
fifoBarrier surface = (\(FifoBarrier up) -> up) <$> surfaceExtension surface (FifoBarrier <$> newTVar False)
```

Implement an `Object` instance for all your objects, with `IfaceOf` naming the interface each one implements.
You can find more details on how to do this in the [implementing objects guide](./implementing_objects.md).
A global also needs a `Global` instance. Its default suits objects whose only field is `ref`:

```hs
instance Global WpFifoManagerV1

instance Object WpFifoManagerV1 where
  type IfaceOf WpFifoManagerV1 = Wp_fifo_manager_v1
  onRequest manager msg@Request_wp_fifo_manager_v1_destroy =
    forwardAndDrop manager msg
  onRequest manager msg@(Request_wp_fifo_manager_v1_get_fifo fifoId surface) = do
    objects <- readTVarIO . (.objects) =<< getConnectionEnv
    let isFifoOfSurface (_, SomeObject object) = maybe False (\fifo -> fifo.fifoSurface == surface) (cast @_ @WpFifoV1 object)
    when (any isFifoOfSurface objects)
      $ protocolViolation Unrecoverable msg manager Enum_wp_fifo_manager_v1_error_already_exists "get_fifo: the surface already has a fifo object"
    void . registerObject msg fifoId $ \ref -> WpFifoV1{ref, fifoSurface = surface}
    forwardMessage manager msg

  onEvent _ = \case {}
```

A request that is part of the next content update adds to the surface's pending `ContentUpdate`.
`cuOnApply` runs when the update is applied, and `cuConstraints` hold the update back on the compositor until they
return `True`. A constraint says how it treats a desync and a sync content update:

```hs
instance Object WpFifoV1 where
  type IfaceOf WpFifoV1 = Wp_fifo_v1
  onRequest fifo msg@Request_wp_fifo_v1_set_barrier = do
    readObjRef fifo.fifoSurface >>= \case
      Just surface -> do
        barrier <- atomically $ fifoBarrier surface
        atomicModifyIORef' surface.pendingState $ \cu -> (cu{cuOnApply = cu.cuOnApply <> [writeTVar barrier True]}, ())
        forwardMessage fifo msg
      Nothing -> mempty <$ protocolViolation Recoverable msg fifo Enum_wp_fifo_v1_error_surface_destroyed "set_barrier: the associated surface no longer exists"
  onRequest fifo msg@Request_wp_fifo_v1_wait_barrier = do
    readObjRef fifo.fifoSurface >>= \case
      Just surface -> do
        barrier <- atomically $ fifoBarrier surface
        let waitForBarrier =
              Constraint
                { whenDesync = const $ not <$> readTVar barrier
                , whenSync = const $ pure True
                }
        atomicModifyIORef' surface.pendingState $ \cu -> (cu{cuConstraints = cu.cuConstraints <> [waitForBarrier]}, ())
        forwardMessage fifo msg
      Nothing -> mempty <$ protocolViolation Recoverable msg fifo Enum_wp_fifo_v1_error_surface_destroyed "wait_barrier: the associated surface no longer exists"
  onRequest fifo msg@Request_wp_fifo_v1_destroy =
    forwardAndDrop fifo msg

  onEvent _ = \case {}
```

And finally define the table of globals a compositor should advertise for this protocol, from the generated list:

```hs
-- | The implemented globals of the @fifo_v1@ protocol, to advertise and bind.
fifo_v1Table :: ProtocolTable
fifo_v1Table = globalTable Globals_fifo_v1
```

This doesn't compile until every global in the list has a `Global` instance.
To leave one unimplemented, exclude it: ``globalTable (Globals_wayland `Without` Wl_shell)``.

## The public module

Create `lib/Sayland/Protocols/Fifo.hs`, which re-exports both modules, each under its own Haddock section:

```hs
-- | Description: Implementation of @wayland-protocols/staging/fifo-v1@.
module Sayland.Protocols.Fifo (
  -- * Implementation
  module Sayland.Internal.Protocols.Fifo,

  -- * Generated
  module Sayland.Internal.Protocols.Fifo.Generated,
) where

import Sayland.Internal.Protocols.Fifo
import Sayland.Internal.Protocols.Fifo.Generated
```

You can add `hiding` to the implementation import to hide internal functions specific to a protocol.
For most protocol implementations you want to export the whole thing.

Then add the three modules to `sayland.cabal`, the public module and the table to `Sayland.hs`.
