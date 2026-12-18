module System.IO.GPIOD.ReservedLine
  ( ReservedLine(..)
  , InputLine(..)
  , OutputLine(..)
  , EventHandler
  , unregisterEventHandler
  , eventHandlerHasPendingEvents
  , waitEventHandler
  , watchLineEvents
  , watchLineEventsUnlinked
  ) where

import Control.Concurrent
import Control.Concurrent.Async
import Control.Concurrent.STM.TVar
import Control.Monad
import Control.Monad.STM
import Data.Bits
import Data.Foldable
import Foreign.Marshal.Alloc
import Foreign.Marshal.Array
import Foreign.Ptr
import Foreign.Storable
-- import System.Posix.Types (Fd)
import qualified GHC.IO.Device as Device
import GHC.IO.FD
import GHC.IO.IOMode

import System.IO.GPIOD.Line (Line, ActiveState(..), withLinePtr)
import System.IO.GPIOD.LineEvent
import System.IO.GPIOD.Error
import System.IO.GPIOD.LineRequest.RequestType
import qualified System.IO.LibGPIOD as LibGPIOD

-- | A line that's been reserved for use.
--
-- This has no finalizer of its own, because closing a chip releases and frees
-- all of its lines. GHC doesn't order finalizers, so one here could run after the
-- chip's and use freed memory.
newtype ReservedLine (rt :: RequestType) = ReservedLine Line

withReservedLinePtr :: ReservedLine rt -> (Ptr LibGPIOD.GPIODLine -> IO a) -> IO a
withReservedLinePtr (ReservedLine l) = withLinePtr l

class InputLine rt where
  getValue :: ReservedLine rt -> IO (Either (GPIODError '[]) ActiveState)

instance InputLine 'Input where
  getValue = unsafeGetValue

instance InputLine ('Events e) where
  getValue = unsafeGetValue

class OutputLine rt where
  setValue :: ReservedLine rt -> ActiveState -> IO (Either (GPIODError '[LineOperationNotPermitted]) ())

instance OutputLine 'Output where
  setValue = unsafeSetValue

unsafeGetValue :: ReservedLine rt
               -> IO (Either (GPIODError '[]) ActiveState)
unsafeGetValue rl = withReservedLinePtr rl $ \ptr ->
  fromCIntIO "getValue" (LibGPIOD.gpiod_line_get_value ptr) $ \cint ->
    pure $ if cint `testBit` 0 then High else Low

unsafeSetValue :: ReservedLine rt
               -> ActiveState
               -> IO (Either (GPIODError '[LineOperationNotPermitted]) ())
unsafeSetValue rl as = withReservedLinePtr rl $ \ptr -> do
  let v = case as of
        High -> 1
        Low -> 0
  fromCIntIO "setValue" (LibGPIOD.gpiod_line_set_value ptr v) $ \_cint ->
    pure ()

data EventHandler =
  EventHandler Line (Async ()) (TVar Bool)

unregisterEventHandler :: EventHandler -> IO ()
unregisterEventHandler (EventHandler _ a _) = cancel a

waitEventHandler :: EventHandler -> IO ()
waitEventHandler (EventHandler _ a _) = wait a

-- | Whether the handler is awake and working through events.
--
-- This can be 'False' when an event has already happened, because it only
-- becomes 'True' once the handler's thread has woken up. To find out the state
-- of a line straight after changing something, read it with 'getValue'.
eventHandlerHasPendingEvents :: EventHandler -> STM Bool
eventHandlerHasPendingEvents (EventHandler _ _ tvar) = readTVar tvar

-- | Runs a callback for each event on a line, in a separate thread.
--
-- Call 'unregisterEventHandler' before releasing the line. Otherwise the thread
-- keeps reading from the line's file descriptor, which the system can reuse for
-- an unrelated file.
--
-- If the callback throws an exception then it's rethrown in the calling thread,
-- so code that relies on the callback can't be left waiting for it. Use
-- 'watchLineEventsUnlinked' if the caller can carry on without it.
watchLineEvents :: (Either (GPIODError '[]) LineEvent -> IO ())
                -> ReservedLine ('Events edt)
                -> IO EventHandler
watchLineEvents f rl = do
  eh@(EventHandler _ a _) <- watchLineEventsUnlinked f rl
  link a
  pure eh

-- | Like 'watchLineEvents', but an exception in the callback only stops the
-- callback from running again. 'waitEventHandler' rethrows the exception.
watchLineEventsUnlinked :: (Either (GPIODError '[]) LineEvent -> IO ())
                        -> ReservedLine ('Events edt)
                        -> IO EventHandler
watchLineEventsUnlinked f (ReservedLine l) = do
  withLinePtr l $ \lptr -> do
    cintFd <- LibGPIOD.gpiod_line_event_get_fd lptr
    let fd = FD cintFd 0
    tvar <- newTVarIO True
    a <- async $ do
      threadWaitLoop tvar fd do
        r <- alloca $ \leptr -> do
          fromCIntIO "watchLineEvents" (LibGPIOD.gpiod_line_event_read_fd (fdFD fd) leptr) $ \_c -> do
              peek leptr
        f (fmap fromGPIODLineEvent r)
    pure $ EventHandler l a tvar

threadWaitLoop :: TVar Bool -> FD -> IO () -> IO ()
threadWaitLoop tvar fd f = do
  isReady <- Device.ready fd False 0
  if isReady
    then do
      f
      threadWaitLoop tvar fd f
    else do
      atomically $ writeTVar tvar False
      threadWaitRead $ fromIntegral $ fdFD fd
      atomically $ writeTVar tvar True
      threadWaitLoop tvar fd f

