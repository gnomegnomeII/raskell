module Distributed.Node where

import Foreign
import Foreign.C.Types
import Foreign.Ptr
import Data.Word (Word8, Word16, Word32)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Control.Monad (forever, unless, when)
import Control.Exception (SomeException, catch)
import Session.Session
import VM.VM (Value, marshalValue, unmarshalValue)

foreign import ccall unsafe "socket" c_socket :: CInt -> CInt -> CInt -> IO CInt
foreign import ccall unsafe "bind" c_bind :: CInt -> Ptr () -> CInt -> IO CInt
foreign import ccall unsafe "listen" c_listen :: CInt -> CInt -> IO CInt
foreign import ccall unsafe "accept" c_accept :: CInt -> Ptr () -> Ptr () -> IO CInt
foreign import ccall unsafe "read" c_read :: CInt -> Ptr Word8 -> CSize -> IO CInt
foreign import ccall unsafe "write" c_write :: CInt -> Ptr Word8 -> CSize -> IO CInt
foreign import ccall unsafe "close" c_close :: CInt -> IO CInt

startNode :: Int -> IO ()
startNode port = do
  sock <- c_socket 2 1 0
  when (sock < 0) $ error "cannot create socket"
  rc <- allocaBytes 16 $ \addr -> do
    fillBytes addr 0 16
    pokeByteOff addr 0 (2 :: Word16)
    pokeByteOff addr 2 (htons port)
    pokeByteOff addr 4 (0x0100007F :: Word32)
    c_bind sock addr 16
  when (rc < 0) $ error ("cannot bind port " ++ show port)
  _ <- c_listen sock 16
  putStrLn ("Raskell node listening on 127.0.0.1:" ++ show port)
  forever $ do
    client <- c_accept sock nullPtr nullPtr
    handleClient client `catch` (\ (_ :: SomeException) -> return ())
    _ <- c_close client
    return ()

htons :: Int -> Word16
htons p = fromIntegral ((p `mod` 256) * 256 + p `div` 256)

handleClient :: CInt -> IO ()
handleClient fd = do
  mLen <- readWord32 fd
  case mLen of
    Nothing -> return ()
    Just len -> do
      payload <- readExactly fd (fromIntegral len)
      let source = map (toEnum . fromIntegral) (BS.unpack payload)
      result <- runRemote source
      bytes <- marshalValue result
      writeWord32 fd (fromIntegral (BS.length bytes))
      writeAll fd bytes

runRemote :: String -> IO Value
runRemote source = do
  session0 <- emptySession
  session <- loadPrelude session0
  (_, result) <- runSource session source []
  return result

readWord32 :: CInt -> IO (Maybe Word32)
readWord32 fd = do
  bytes <- readExactly fd 4
  if BS.length bytes < 4
    then return Nothing
    else return (Just (foldl (\acc b -> acc * 256 + fromIntegral b) 0 (BS.unpack bytes)))

readExactly :: CInt -> Int -> IO BS.ByteString
readExactly fd n = go BS.empty
  where
    go acc
      | BS.length acc >= n = return acc
      | otherwise = do
          chunk <- readChunk fd 4096
          if BS.null chunk then return acc else go (acc `BS.append` chunk)

readChunk :: CInt -> Int -> IO BS.ByteString
readChunk fd n = allocaBytes n $ \buf -> do
  got <- c_read fd buf (fromIntegral n)
  if got <= 0 then return BS.empty else BS.pack <$> peekArray (fromIntegral got) buf

writeWord32 :: CInt -> Word32 -> IO ()
writeWord32 fd n =
  writeAll fd (BS.pack [ fromIntegral (n `div` 16777216)
                        , fromIntegral ((n `div` 65536) `mod` 256)
                        , fromIntegral ((n `div` 256) `mod` 256)
                        , fromIntegral (n `mod` 256) ])

writeAll :: CInt -> BS.ByteString -> IO ()
writeAll fd bytes =
  BS.useAsCString bytes $ \ptr ->
    unless (BS.null bytes) $ do
      _ <- c_write fd (castPtr ptr) (fromIntegral (BS.length bytes))
      return ()