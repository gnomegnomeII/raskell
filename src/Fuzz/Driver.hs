module Main (main) where

import Data.Word (Word64)
import Fuzz.Gen (generate, renderProgram)
import Fuzz.Run (Options(..), runSuite, shrinkOne)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, putStr, stderr)

usage :: String
usage = unlines
  [ "usage:"
  , "  rhfuzz gen --seed N [--out FILE]        print/write a generated program"
  , "  rhfuzz run COUNT --seed N --vm P --native P --outdir D [--timeout S] [--shrink K]"
  , "  rhfuzz shrink --seed N --index I --vm P --native P --outdir D [--timeout S] [--shrink K]"
  ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("gen" : rest) -> cmdGen rest
    ("run" : rest) -> cmdRun rest
    ("shrink" : rest) -> cmdShrink rest
    _ -> hPutStrLn stderr usage >> exitFailure

cmdShrink :: [String] -> IO ()
cmdShrink args =
  case readInt (lookupFlag "--index" args "0") of
    Just idx -> do
      let seed = readWord64 (lookupFlag "--seed" args "0")
          vm = lookupFlag "--vm" args "./rawhaskell-bin"
          native = lookupFlag "--native" args "native/raskellcc"
          outdir = lookupFlag "--outdir" args "fuzz_out"
          tmo = readIntSafe (lookupFlag "--timeout" args "20") 20
          shrink = readIntSafe (lookupFlag "--shrink" args "12") 12
          o = Options 1 seed vm native outdir tmo shrink
      shrinkOne o idx
    Nothing -> hPutStrLn stderr usage >> exitFailure

cmdGen :: [String] -> IO ()
cmdGen args = do
  let seedStr = lookupFlag "--seed" args "0"
      out = lookupFlag "--out" args ""
      seed = readWord64 seedStr
      src = renderProgram (generate seed)
  if null out
    then putStr src
    else writeFile out src

cmdRun :: [String] -> IO ()
cmdRun args = case args of
  (c : rest) | Just n <- readInt c -> do
    let seed = readWord64 (lookupFlag "--seed" rest "0")
        vm = lookupFlag "--vm" rest "./rawhaskell-bin"
        native = lookupFlag "--native" rest "native/raskellcc"
        outdir = lookupFlag "--outdir" rest "fuzz_out"
        tmo = readIntSafe (lookupFlag "--timeout" rest "20") 20
        shrink = readIntSafe (lookupFlag "--shrink" rest "12") 12
        o = Options n seed vm native outdir tmo shrink
    runSuite o
  _ -> hPutStrLn stderr usage >> exitFailure

lookupFlag :: String -> [String] -> String -> String
lookupFlag _ [] d = d
lookupFlag k (x : xs) d
  | x == k = case xs of
      (v : _) -> v
      [] -> d
  | otherwise = lookupFlag k xs d

readInt :: String -> Maybe Int
readInt s = case reads s of
  [(n, "")] | n >= 0 -> Just n
  _ -> Nothing

readIntSafe :: String -> Int -> Int
readIntSafe s d = case readInt s of
  Just n -> n
  Nothing -> d

readWord64 :: String -> Word64
readWord64 s = case reads s of
  [(n, "")] | n >= 0 -> n
  _ -> 0