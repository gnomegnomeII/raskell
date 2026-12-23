module Main where

import Runtime.Slim
import qualified VM.Stack as VMS
import Runtime.Runtime (alloc, withRegion)
import Data.IORef
import Control.Monad (forM_, when)
import System.CPUTime (getCPUTime)
import Text.Printf (printf)

timeIt :: String -> Int -> IO a -> IO a
timeIt label n action = do
  t0 <- getCPUTime
  result <- action
  t1 <- getCPUTime
  let seconds = fromIntegral (t1 - t0) / 1e12 :: Double
      opsPerSec = fromIntegral n / seconds
  printf "%-28s %8.3f s   %10.2f M ops/s\n" label seconds (opsPerSec / 1e6)
  return result

stackBench :: Int -> IO ()
stackBench n = do
  slim <- newSlimStack 64
  let loop i = when (i < n) $ do
        slimPush slim (SlimInt (fromIntegral i))
        _ <- slimPop slim
        loop (i + 1)
  _ <- timeIt "SlimStack push/pop" n (loop 0)
  ref <- newIORef 0
  let loopOld i = when (i < n) $ do
        modifyIORef' ref (+ 1)
        _ <- readIORef ref
        loopOld (i + 1)
  _ <- timeIt "IORef counter (reference)" n (loopOld 0)
  return ()

arenaBench :: Int -> IO ()
arenaBench n = do
  _ <- timeIt "Slim arena alloc" n (withArena 64000000 $ \arena ->
         forM_ [1 .. n] $ \_ -> allocFast arena 32 >> return ())
  _ <- timeIt "Region alloc (old)" n (withRegion "bench" 64000000 $
         forM_ [1 .. n] $ \_ -> alloc 32 >> return ())
  return ()

stackBenchArray :: Int -> IO ()
stackBenchArray n = do
  stack <- VMS.newStack 64 (SlimInt 0)
  let loop i = when (i < n) $ do
        VMS.push stack (SlimInt (fromIntegral i))
        _ <- VMS.pop stack
        loop (i + 1)
  _ <- timeIt "VM.Stack (array) push/pop" n (loop 0)
  return ()

main :: IO ()
main = do
  putStrLn "Raskell runtime benchmark"
  putStrLn "========================="
  stackBench 10000000
  stackBenchArray 10000000
  arenaBench 1000000
