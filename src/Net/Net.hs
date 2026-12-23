module Net.Net where

import Foreign
import Foreign.C
import Foreign.C.Types
import Foreign.Ptr
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (peekArray)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.IORef
import qualified Data.Map as Map
import System.IO.Unsafe (unsafePerformIO)

data Conn = Conn
  { connSSL :: Ptr ()
  , connCtx :: Ptr ()
  , connBIO :: Ptr ()
  , connHost :: String
  }

foreign import ccall unsafe "BIO_new_connect" c_BIO_new_connect :: CString -> IO (Ptr ())
foreign import ccall unsafe "BIO_read" c_BIO_read :: Ptr () -> Ptr Word8 -> CInt -> IO CInt
foreign import ccall unsafe "BIO_write" c_BIO_write :: Ptr () -> Ptr Word8 -> CInt -> IO CInt
foreign import ccall unsafe "BIO_free" c_BIO_free :: Ptr () -> IO CInt
foreign import ccall unsafe "TLS_client_method" c_TLS_client_method :: IO (Ptr ())
foreign import ccall unsafe "SSL_CTX_new" c_SSL_CTX_new :: Ptr () -> IO (Ptr ())
foreign import ccall unsafe "SSL_CTX_free" c_SSL_CTX_free :: Ptr () -> IO ()
foreign import ccall unsafe "SSL_CTX_set_default_verify_paths" c_verify_paths :: Ptr () -> IO CInt
foreign import ccall unsafe "SSL_CTX_set_verify" c_set_verify :: Ptr () -> CInt -> Ptr () -> IO ()
foreign import ccall unsafe "SSL_new" c_SSL_new :: Ptr () -> IO (Ptr ())
foreign import ccall unsafe "SSL_set_bio" c_SSL_set_bio :: Ptr () -> Ptr () -> Ptr () -> IO ()
foreign import ccall unsafe "SSL_ctrl" c_SSL_ctrl :: Ptr () -> CInt -> CLong -> Ptr () -> IO CLong
foreign import ccall unsafe "SSL_connect" c_SSL_connect :: Ptr () -> IO CInt
foreign import ccall unsafe "SSL_get_verify_result" c_get_verify :: Ptr () -> IO CLong
foreign import ccall unsafe "SSL_read" c_SSL_read :: Ptr () -> Ptr Word8 -> CInt -> IO CInt
foreign import ccall unsafe "SSL_write" c_SSL_write :: Ptr () -> Ptr Word8 -> CInt -> IO CInt
foreign import ccall unsafe "SSL_free" c_SSL_free :: Ptr () -> IO ()
foreign import ccall unsafe "SHA256" c_sha256 :: Ptr Word8 -> CULong -> Ptr Word8 -> IO (Ptr Word8)
foreign import ccall unsafe "RAND_bytes" c_rand :: Ptr Word8 -> CInt -> IO CInt

openConn :: String -> Int -> Bool -> IO (Either String Conn)
openConn host port useTLS =
  withCString (host ++ ":" ++ show port) $ \addr -> do
    bio <- c_BIO_new_connect addr
    if bio == nullPtr
      then return (Left ("cannot connect to " ++ host ++ ":" ++ show port))
      else if not useTLS
        then return (Right (Conn nullPtr nullPtr bio host))
        else do
          meth <- c_TLS_client_method
          ctx <- c_SSL_CTX_new meth
          _ <- c_verify_paths ctx
          c_set_verify ctx 1 nullPtr
          ssl <- c_SSL_new ctx
          c_SSL_set_bio ssl bio bio
          _ <- withCString host (\h -> c_SSL_ctrl ssl 55 0 (castPtr h))
          rc <- c_SSL_connect ssl
          if rc /= 1
            then do
              c_SSL_free ssl
              c_SSL_CTX_free ctx
              return (Left "TLS handshake failed")
            else do
              vr <- c_get_verify ssl
              if vr /= 0
                then do
                  c_SSL_free ssl
                  c_SSL_CTX_free ctx
                  return (Left ("certificate verification failed (" ++ show vr ++ ")"))
                else return (Right (Conn ssl ctx bio host))

sendConn :: Conn -> BS.ByteString -> IO Int
sendConn conn s
  | BS.null s = return 0
  | otherwise = unsafeUseAsCStringLen s $ \(p, n) ->
      if connSSL conn == nullPtr
        then fromIntegral <$> c_BIO_write (connBIO conn) (castPtr p) (fromIntegral n)
        else fromIntegral <$> c_SSL_write (connSSL conn) (castPtr p) (fromIntegral n)

recvConn :: Conn -> Int -> IO BS.ByteString
recvConn conn n = allocaBytes n $ \buf -> do
  got <- if connSSL conn == nullPtr
    then c_BIO_read (connBIO conn) buf (fromIntegral n)
    else c_SSL_read (connSSL conn) buf (fromIntegral n)
  if got <= 0
    then return BS.empty
    else BS.pack <$> peekArray (fromIntegral got) buf

closeConn :: Conn -> IO ()
closeConn conn = do
  if connSSL conn /= nullPtr then c_SSL_free (connSSL conn) else return ()
  if connCtx conn /= nullPtr then c_SSL_CTX_free (connCtx conn) else return ()
  if connSSL conn == nullPtr then c_BIO_free (connBIO conn) >> return () else return ()

recvAll :: Conn -> IO BS.ByteString
recvAll conn = go BS.empty
  where
    go acc = do
      chunk <- recvConn conn 8192
      if BS.null chunk then return acc else go (acc `BS.append` chunk)

{-# NOINLINE handleTable #-}
handleTable :: IORef (Map.Map Int Conn)
handleTable = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE handleCounter #-}
handleCounter :: IORef Int
handleCounter = unsafePerformIO (newIORef 1)

registerConn :: Conn -> IO Int
registerConn conn = do
  n <- atomicModifyIORef' handleCounter (\k -> (k + 1, k))
  modifyIORef' handleTable (Map.insert n conn)
  return n

lookupConn :: Int -> IO (Maybe Conn)
lookupConn n = Map.lookup n <$> readIORef handleTable

unregisterConn :: Int -> IO ()
unregisterConn n = modifyIORef' handleTable (Map.delete n)

sha256Hex :: BS.ByteString -> IO String
sha256Hex input = allocaBytes 32 $ \out ->
  unsafeUseAsCStringLen input $ \(p, n) -> do
    _ <- c_sha256 (castPtr p) (fromIntegral n) out
    digest <- peekArray 32 out
    return (concatMap hexByte digest)
  where
    hexByte :: Word8 -> String
    hexByte b =
      let n = fromIntegral b :: Int
          h = "0123456789abcdef"
      in [h !! (n `div` 16), h !! (n `mod` 16)]

randomBytesIO :: Int -> IO BS.ByteString
randomBytesIO n = allocaBytes n $ \buf -> do
  _ <- c_rand buf (fromIntegral n)
  BS.pack <$> peekArray n buf

base64Encode :: BS.ByteString -> String
base64Encode input = go (map fromIntegral (BS.unpack input) :: [Int])
  where
    table = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
    enc :: Int -> Char
    enc b = table !! b
    go (a : b : c : rest) =
      enc (a `shr` 2)
      : enc (((a `and3` 3) `shl` 4) + (b `shr` 4))
      : enc (((b `and15` 15) `shl` 2) + (c `shr` 6))
      : enc (c `and63` 63)
      : go rest
    go [a, b] = [ enc (a `shr` 2), enc (((a `and3` 3) `shl` 4) + (b `shr` 4)), enc ((b `and15` 15) `shl` 2), '=' ]
    go [a] = [ enc (a `shr` 2), enc ((a `and3` 3) `shl` 4), '=', '=' ]
    go [] = []
    shr x k = x `div` (2 ^ k)
    shl x k = (x * (2 ^ k)) `mod` 256
    and3 x k = x `mod` (2 ^ k)
    and15 x k = x `mod` (2 ^ k)
    and63 x k = x `mod` (2 ^ k)

base64Decode :: String -> BS.ByteString
base64Decode str = BS.pack (go (filter (/= '=') str))
  where
    idx c = case lookup c (zip table [0 ..]) of
      Just n -> n
      Nothing -> 0
    table = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
    w8 :: Int -> Word8
    w8 = fromIntegral
    go (a : b : c : d : rest) =
      let n = idx a * 262144 + idx b * 4096 + idx c * 64 + idx d
      in w8 (n `div` 65536) : w8 ((n `div` 256) `mod` 256) : w8 (n `mod` 256) : go rest
    go [a, b, c] =
      let n = idx a * 262144 + idx b * 4096 + idx c * 64
      in [w8 (n `div` 65536), w8 ((n `div` 256) `mod` 256)]
    go [a, b] =
      let n = idx a * 262144 + idx b * 4096
      in [w8 (n `div` 65536)]
    go _ = []