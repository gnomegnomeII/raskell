module SQLite.SQLite where

import Foreign
import Foreign.C
import Foreign.C.Types
import Foreign.Ptr
import Data.IORef
import Data.Int (Int64)
import qualified Data.Map as Map
import System.IO.Unsafe (unsafePerformIO)

data DB = DB (Ptr ())

foreign import ccall unsafe "sqlite3_open" c_open :: CString -> Ptr (Ptr ()) -> IO CInt
foreign import ccall unsafe "sqlite3_close" c_close :: Ptr () -> IO CInt
foreign import ccall unsafe "sqlite3_prepare_v2" c_prepare :: Ptr () -> CString -> CInt -> Ptr (Ptr ()) -> Ptr (Ptr CChar) -> IO CInt
foreign import ccall unsafe "sqlite3_step" c_step :: Ptr () -> IO CInt
foreign import ccall unsafe "sqlite3_finalize" c_finalize :: Ptr () -> IO CInt
foreign import ccall unsafe "sqlite3_column_count" c_col_count :: Ptr () -> IO CInt
foreign import ccall unsafe "sqlite3_column_name" c_col_name :: Ptr () -> CInt -> IO CString
foreign import ccall unsafe "sqlite3_column_type" c_col_type :: Ptr () -> CInt -> IO CInt
foreign import ccall unsafe "sqlite3_column_text" c_col_text :: Ptr () -> CInt -> IO CString
foreign import ccall unsafe "sqlite3_column_int64" c_col_i64 :: Ptr () -> CInt -> IO Int64
foreign import ccall unsafe "sqlite3_column_double" c_col_dbl :: Ptr () -> CInt -> IO Double
foreign import ccall unsafe "sqlite3_errmsg" c_errmsg :: Ptr () -> IO CString

data SQLValue
  = SQLInt !Int64
  | SQLFloat !Double
  | SQLText String
  | SQLNull
  deriving (Show, Eq)

rowLimit :: Int
rowLimit = 10000

{-# NOINLINE dbTable #-}
dbTable :: IORef (Map.Map Int DB)
dbTable = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE dbCounter #-}
dbCounter :: IORef Int
dbCounter = unsafePerformIO (newIORef 1)

openDB :: String -> IO (Either String Int)
openDB path =
  withCString path $ \cpath ->
    alloca $ \outPtr -> do
      rc <- c_open cpath outPtr
      if rc /= 0
        then return (Left ("sqlite3_open failed: " ++ show rc))
        else do
          raw <- peek outPtr
          n <- atomicModifyIORef' dbCounter (\k -> (k + 1, k))
          modifyIORef' dbTable (Map.insert n (DB raw))
          return (Right n)

closeDB :: Int -> IO ()
closeDB n = do
  table <- readIORef dbTable
  case Map.lookup n table of
    Just (DB raw) -> do
      _ <- c_close raw
      modifyIORef' dbTable (Map.delete n)
    Nothing -> return ()

lookupDB :: Int -> IO (Maybe (Ptr ()))
lookupDB n = do
  table <- readIORef dbTable
  return $ case Map.lookup n table of
    Just (DB raw) -> Just raw
    Nothing -> Nothing

execSQL :: Int -> String -> IO (Either String Int)
execSQL h sql = do
  mdb <- lookupDB h
  case mdb of
    Nothing -> return (Left "invalid database handle")
    Just db -> withCString sql $ \csql ->
      alloca $ \stmtPtr -> do
        rc <- c_prepare db csql (-1) stmtPtr nullPtr
        if rc /= 0
          then Left <$> (peekCString =<< c_errmsg db)
          else do
            stmt <- peek stmtPtr
            rc1 <- c_step stmt
            _ <- c_finalize stmt
            if rc1 == 101 || rc1 == 0
              then return (Right 0)
              else if rc1 == 100
                then return (Right 1)
                else Left <$> (peekCString =<< c_errmsg db)

querySQL :: Int -> String -> IO (Either String [[(String, SQLValue)]])
querySQL h sql = do
  mdb <- lookupDB h
  case mdb of
    Nothing -> return (Left "invalid database handle")
    Just db -> withCString sql $ \csql ->
      alloca $ \stmtPtr -> do
        rc <- c_prepare db csql (-1) stmtPtr nullPtr
        if rc /= 0
          then Left <$> (peekCString =<< c_errmsg db)
          else do
            stmt <- peek stmtPtr
            ncols <- c_col_count stmt
            rows <- fetchRows stmt ncols []
            _ <- c_finalize stmt
            return (Right rows)

fetchRows :: Ptr () -> CInt -> [[(String, SQLValue)]] -> IO [[(String, SQLValue)]]
fetchRows stmt ncols acc
  | length acc >= rowLimit = return (reverse acc)
  | otherwise = do
      rc <- c_step stmt
      if rc == 100
        then do
          row <- fetchRow stmt ncols 0 []
          fetchRows stmt ncols (row : acc)
        else return (reverse acc)

fetchRow :: Ptr () -> CInt -> CInt -> [(String, SQLValue)] -> IO [(String, SQLValue)]
fetchRow stmt ncols i acc
  | i >= ncols = return (reverse acc)
  | otherwise = do
      namePtr <- c_col_name stmt i
      name <- peekCString namePtr
      val <- columnValue stmt i
      fetchRow stmt ncols (i + 1) ((name, val) : acc)

columnValue :: Ptr () -> CInt -> IO SQLValue
columnValue stmt i = do
  t <- c_col_type stmt i
  case t of
    1 -> SQLInt <$> c_col_i64 stmt i
    2 -> SQLFloat <$> c_col_dbl stmt i
    3 -> do
      ptr <- c_col_text stmt i
      if ptr == nullPtr then return SQLNull else SQLText <$> peekCString ptr
    5 -> return SQLNull
    _ -> do
      ptr <- c_col_text stmt i
      if ptr == nullPtr then return SQLNull else SQLText <$> peekCString ptr