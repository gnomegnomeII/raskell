module Runtime.Slim where

import Data.IORef
import Data.Word (Word8)
import Data.Int (Int64)
import Foreign.Ptr
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Storable (pokeByteOff)
import Control.Monad (when)

data Arena = Arena
  { arBase :: Ptr Word8
  , arSize :: Int64
  , arUsed :: IORef Int64
  }

newArena :: Int64 -> IO Arena
newArena size = do
  base <- mallocBytes (fromIntegral size)
  used <- newIORef 0
  return (Arena base size used)

allocFast :: Arena -> Int64 -> IO (Ptr Word8)
allocFast arena n = do
  used <- readIORef (arUsed arena)
  let aligned = (used + 7) `div` 8 * 8
      next = aligned + n
  when (next > arSize arena) $ error "arena exhausted"
  writeIORef (arUsed arena) next
  return (arBase arena `plusPtr` fromIntegral aligned)

allocZeroed :: Arena -> Int64 -> IO (Ptr Word8)
allocZeroed arena n = do
  ptr <- allocFast arena n
  let zero i | i >= n = return ()
             | otherwise = pokeByteOff ptr (fromIntegral i) (0 :: Word8) >> zero (i + 1)
  zero 0
  return ptr

arenaUsed :: Arena -> IO Int64
arenaUsed = readIORef . arUsed

withArena :: Int64 -> (Arena -> IO a) -> IO a
withArena size action = do
  arena <- newArena size
  action arena

data SlimValue
  = SlimInt !Int64
  | SlimBool !Bool
  | SlimNil

slimTag :: SlimValue -> Int
slimTag (SlimInt _) = 0
slimTag (SlimBool _) = 1
slimTag SlimNil = 2

data SlimStack = SlimStack
  { ssData :: IORef [SlimValue]
  , ssMax :: Int
  , ssDepth :: IORef Int
  }

newSlimStack :: Int -> IO SlimStack
newSlimStack maxDepth = do
  dataRef <- newIORef []
  depthRef <- newIORef 0
  return (SlimStack dataRef maxDepth depthRef)

slimPush :: SlimStack -> SlimValue -> IO ()
slimPush stack v = do
  depth <- readIORef (ssDepth stack)
  when (depth >= ssMax stack) $ error "stack overflow"
  modifyIORef' (ssData stack) (v :)
  writeIORef (ssDepth stack) (depth + 1)

slimPop :: SlimStack -> IO SlimValue
slimPop stack = do
  depth <- readIORef (ssDepth stack)
  when (depth <= 0) $ error "stack underflow"
  xs <- readIORef (ssData stack)
  case xs of
    (v : rest) -> do
      writeIORef (ssData stack) rest
      writeIORef (ssDepth stack) (depth - 1)
      return v
    [] -> error "stack underflow"

slimDepth :: SlimStack -> IO Int
slimDepth = readIORef . ssDepth