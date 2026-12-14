-- | Description : Non protocol specific object management and communication.
module Sayland.Object (addObjectHandler, addAnyObjectHandler, addAnyObjectHandlerWithID, newObjectID, withNewObjectID, registerObject, dropObject, forwardAndDrop, newObject, getInterface, getInterfaceSTM, readObjRef, readObjRefSTM, sendMsg, emitMsg, receiveMsg, ObjectIDsExhausted (..)) where

import Sayland.Internal.Object
import Sayland.Internal.Protocols.Wayland (dropObject, forwardAndDrop, registerObject)
