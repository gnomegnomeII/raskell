module VM.Stack where

import Data.Array.IO (IOArray, newArray)
import Data.Array.Base (unsafeRead, unsafeWrite)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)

data Stack a = Stack
  { stArr :: IOArray Int a
  , stTop :: IORef Int
  , stCap :: Int
  }

newStack :: Int -> a -> IO (Stack a)
newStack cap initVal = do
  arr <- newArray (0, cap - 1) initVal
  top <- newIORef 0
  return (Stack arr top cap)

push :: Stack a -> a -> IO ()
push stack v = do
  n <- readIORef (stTop stack)
  if n >= stCap stack
    then error "stack overflow"
    else do
      unsafeWrite (stArr stack) n v
      writeIORef (stTop stack) (n + 1)

pop :: Stack a -> IO a
pop stack = do
  n <- readIORef (stTop stack)
  if n <= 0
    then error "stack underflow"
    else do
      let n' = n - 1
      writeIORef (stTop stack) n'
      unsafeRead (stArr stack) n'

peek :: Stack a -> IO a
peek stack = do
  n <- readIORef (stTop stack)
  if n <= 0
    then error "stack underflow"
    else unsafeRead (stArr stack) (n - 1)

depth :: Stack a -> IO Int
depth = readIORef . stTop

popN :: Stack a -> Int -> IO [a]
popN stack k
  | k <= 0 = return []
  | otherwise = do
      v <- pop stack
      vs <- popN stack (k - 1)
      return (v : vs)