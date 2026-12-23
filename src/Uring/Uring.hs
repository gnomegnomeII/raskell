module Uring.Uring where

import Foreign.C.Types (CLong (..))
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.C.Error (throwErrnoIfMinus1)

foreign import ccall unsafe "syscall"
  c_syscall_setup :: CLong -> CLong -> Ptr () -> IO CLong

foreign import ccall unsafe "syscall"
  c_syscall_enter :: CLong -> CLong -> CLong -> CLong -> Ptr () -> CLong -> IO CLong

foreign import ccall unsafe "close"
  c_close :: CLong -> IO CLong

ioUringSetup :: Int -> IO CLong
ioUringSetup entries =
  allocaBytes 120 (\params -> c_syscall_setup 425 (fromIntegral entries) params)

ioUringAvailable :: IO Bool
ioUringAvailable = do
  fd <- ioUringSetup 8
  if fd < 0
    then return False
    else do
      _ <- c_close fd
      return True

ioUringSubmit :: CLong -> Int -> Int -> IO CLong
ioUringSubmit fd toSubmit minComplete =
  c_syscall_enter fd (fromIntegral toSubmit) (fromIntegral minComplete) 0 nullPtr 0