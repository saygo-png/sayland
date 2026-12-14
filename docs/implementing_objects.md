# Implementing objects

An `Object` is the hand-written implementation of a Wayland interface, and the state it keeps.
The interface itself, like `Wp_fifo_manager_v1`, is an empty type generated from the protocol's XML along with its
messages. The object is a record of your own, named in CamelCase, like `WpFifoManagerV1`.
`IfaceOf` says which interface an object implements, and every interface has at most one object.

Here is an example object:

```hs
newtype WpFifoManagerV1 = WpFifoManagerV1 {ref :: ObjRef Wp_fifo_manager_v1}

instance Object WpFifoManagerV1 where
  type IfaceOf WpFifoManagerV1 = Wp_fifo_manager_v1
  onRequest manager msg@Request_wp_fifo_manager_v1_destroy =
    forwardAndDrop manager msg
  onRequest manager msg@(Request_wp_fifo_manager_v1_get_fifo fifoId surface) = do
    void . registerObject msg fifoId $ \ref -> WpFifoV1{ref, fifoSurface = surface}
    forwardMessage manager msg

  onEvent _ = \case {}
```

Every object has a `ref`, an `ObjRef` to itself. Object arguments of messages are `ObjRef`s too, as in
`ObjRef Wl_surface`, and `readObjRef` gives you the object behind one. Unlike a bare ID, a reference never finds a
later object that was given the same ID: once its object is destroyed, `readObjRef` gives `Nothing`, and a message to
or naming it is not sent: `sendMsg` throws `DestroyedObject`. A compositor rejects a request naming an object that
does not exist when it reads it, so a handler does not need to check that its object arguments exist.

`registerObject` takes the ID of a new object and a function building the object from its reference.
`dropObject` removes an object, for the message destroying it; `forwardAndDrop` forwards that message too.

Objects have two methods on them; `onRequest` and `onEvent`. The first runs on requests, the other on events.
Requests and events are collectively called messages.
These methods are also referred to as handlers.

Handlers are defined for both compositors and clients at the same time! This is done because a lot of the behaviour is actually shared between both.
To deal with the differences we use functions that understand the relation of who is sending what.

`forwardMessage` only sends a message when the handler is run by a sender of the event/request
In the above example on `Request_wp_fifo_manager_v1_destroy`: `forwardMessage` only sends a message on the client.
The function does nothing when ran on the server. This is because it's a request, and only clients send requests.

`protocolError` and `protocolErrorG` always throw, but on the server side these errors are caught and sent to the client instead.

There are also 2 escape hatch functions that allow you to write code on only one side
`onServer` for server code and `onClient` for client code.
If you wish, you could write all the logic explicitly for both sides using these functions.
To send messages while doing this you can use `sendMessage` which is a "dumb" version of `forwardMessage` that ignores sides.
You can still use `protocolError` and `protocolErrorG` in this style.

If you wish to not implement an interface write:

```hs
instance (Unsatisfiable (Text "Your reason for not implementing")) => Object WpFifoManagerV1 where
  type IfaceOf WpFifoManagerV1 = Wp_fifo_manager_v1
```

This provides compile time errors for people who attempt to use this interface.
If the interface is a global, declare the same instance for `Global`, and leave it out of the protocol's table using `Without`.
Generally this should only be used for deprecated interfaces which aren't supposed to be used anymore.

If you want to avoid implementing just some events or requests, use the `stub` function and `forwardMessage`.
Though this generally shouldn't be done as it makes the implementation partial.
Either implement fully or don't in most cases.

```hs
instance Object XdgPopup where
  type IfaceOf XdgPopup = Xdg_popup
  onRequest obj msg@Request_xdg_popup_destroy = do
    stub obj msg
    forwardMessage obj msg
```

The exception to this rule is interfaces which have deprecated messages. In that case use `stubDeprecated` instead

## General guidelines

### Avoid catchall matches

```hs
  onEvent obj msg = do
    -- ...
```

This is because as protocols change they will add or remove methods, and these catchalls will not reflect that in warnings.
Match every event and request explicitly. If an interface has no events or requests, match with an empty lambdaCase.
The exception here is `stub` as it already marks something as unfinished.

### Write Vim folds

We divide protocol modules into objects and implementations using Vim fold markers. These are the comments like `-- Implementations {{{` and `-- }}}`.
Look at existing protocols to see how to format and use them.

### Don't use Prelude

We use a custom Prelude. You can import it from `Sayland.Internal.Prelude` Prelude.
There are custom hlint rules to indicate proper use of it.
