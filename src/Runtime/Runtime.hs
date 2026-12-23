module Runtime.Runtime where

import Control.Exception (bracket, finally)
import Control.Monad (when, void)
import Data.IORef (IORef, newIORef, readIORef, writeIORef, atomicModifyIORef', modifyIORef')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Int (Int64)
import Data.Word (Word64, Word8)
import Data.Maybe (fromMaybe)
import Foreign.Ptr (Ptr, nullPtr, plusPtr)
import Foreign.Storable (Storable, sizeOf, alignment, peek, poke)
import Foreign.Marshal.Alloc (mallocBytes, free)
import Foreign.Marshal.Array (mallocArray, copyArray, pokeArray, peekArray)
import System.IO.Unsafe (unsafePerformIO)
import GHC.Exts (Any)

data Region = Region
  { rName :: String
  , rBase :: Ptr ()
  , rSize :: Int64
  , rUsed :: IORef Int64
  , rParent :: Maybe Region
  , rChildren :: IORef [Region]
  , rFinalizers :: IORef [IO ()]
  } deriving (Eq)

instance Show Region where
  show r = "Region<" ++ rName r ++ ">"

globalRegion :: Region
globalRegion = unsafePerformIO $ do
  base <- mallocBytes (1024 * 1024 * 1024)
  used <- newIORef 0
  children <- newIORef []
  finalizers <- newIORef []
  return Region
    { rName = "global"
    , rBase = base
    , rSize = 1024 * 1024 * 1024
    , rUsed = used
    , rParent = Nothing
    , rChildren = children
    , rFinalizers = finalizers
    }

newRegion :: String -> Int64 -> IO Region
newRegion name size = do
  base <- mallocBytes (fromIntegral size)
  used <- newIORef 0
  children <- newIORef []
  finalizers <- newIORef []
  parent <- readIORef currentRegion
  let region = Region
        { rName = name
        , rBase = base
        , rSize = size
        , rUsed = used
        , rParent = Just parent
        , rChildren = children
        , rFinalizers = finalizers
        }
  modifyIORef' (rChildren parent) (region :)
  writeIORef currentRegion region
  return region

currentRegion :: IORef Region
currentRegion = unsafePerformIO (newIORef globalRegion)

withRegion :: String -> Int64 -> IO a -> IO a
withRegion name size action = bracket
  (newRegion name size)
  (\r -> do
     finalizers <- readIORef (rFinalizers r)
     mapM_ id finalizers
     dealloc (rBase r)
     parent <- readIORef currentRegion
     when (rParent r == Just parent) $
       writeIORef currentRegion (fromMaybe globalRegion (rParent r))
  )
  (const action)

allocInRegion :: Region -> Int64 -> IO (Ptr ())
allocInRegion region n = do
  used <- atomicModifyIORef' (rUsed region) $ \u ->
    let u' = (u + 7) `div` 8 * 8 + n
    in (u', u')
  when (used + n > rSize region) $
    error ("region " ++ rName region ++ " out of memory")
  return (rBase region `plusPtr` fromIntegral used)

alloc :: Int64 -> IO (Ptr ())
alloc n = do
  r <- readIORef currentRegion
  allocInRegion r n

dealloc :: Ptr () -> IO ()
dealloc = free

regionEnter :: String -> IO ()
regionEnter name = void $ newRegion name (1024 * 1024)

regionExit :: String -> IO ()
regionExit _ = do
  r <- readIORef currentRegion
  case rParent r of
    Just p -> writeIORef currentRegion p
    Nothing -> return ()

addFinalizer :: IO () -> IO ()
addFinalizer fin = do
  r <- readIORef currentRegion
  modifyIORef' (rFinalizers r) (fin :)

data Ref a = Ref (IORef a)

ref :: a -> IO (Ref a)
ref x = Ref <$> newIORef x

deref :: Ref a -> IO a
deref (Ref r) = readIORef r

setRef :: Ref a -> a -> IO ()
setRef (Ref r) x = writeIORef r x

data Closure a b = Closure
  { clCode :: a -> IO b
  , clEnv :: Any
  }

closureNew :: (a -> IO b) -> Any -> IO (Closure a b)
closureNew code env = return (Closure code env)

closureApply :: Closure a b -> a -> IO b
closureApply (Closure code _) x = code x

data StringObj = StringObj
  { strPtr :: Ptr Word8
  , strLen :: Int64
  }

strNew :: String -> IO StringObj
strNew s = do
  let bytes = map (fromIntegral . fromEnum) s
  ptr <- mallocArray (length bytes)
  pokeArray ptr bytes
  return (StringObj ptr (fromIntegral (length bytes)))

strConcat :: StringObj -> StringObj -> IO StringObj
strConcat a b = do
  ptr <- mallocArray (fromIntegral (strLen a + strLen b))
  copyArray ptr (strPtr a) (fromIntegral (strLen a))
  copyArray (ptr `plusPtr` fromIntegral (strLen a)) (strPtr b) (fromIntegral (strLen b))
  return (StringObj ptr (strLen a + strLen b))

strToText :: StringObj -> IO String
strToText s = do
  bytes <- peekArray (fromIntegral (strLen s)) (strPtr s)
  return (map (toEnum . fromIntegral) bytes)

data SymbolObj = SymbolObj String

symNew :: String -> IO SymbolObj
symNew = return . SymbolObj

data ListObj a = ListObj
  { listPtr :: Ptr (Ptr a)
  , listLen :: Int64
  }

listNew :: Int64 -> IO (ListObj a)
listNew n = do
  ptr <- mallocArray (fromIntegral n)
  return (ListObj ptr n)

listGet :: ListObj a -> Int64 -> IO (Ptr a)
listGet l i
  | i < 0 || i >= listLen l = error "index out of bounds"
  | otherwise = peek (listPtr l `plusPtr` (fromIntegral i * sizeOf (undefined :: Ptr a)))

listSet :: ListObj a -> Int64 -> Ptr a -> IO ()
listSet l i v
  | i < 0 || i >= listLen l = error "index out of bounds"
  | otherwise = poke (listPtr l `plusPtr` (fromIntegral i * sizeOf (undefined :: Ptr a))) v

data DictObj k v = DictObj (Map k (Ptr v))

dictNew :: IO (DictObj k v)
dictNew = return (DictObj Map.empty)

dictGet :: Ord k => DictObj k v -> k -> IO (Maybe (Ptr v))
dictGet (DictObj m) k = return (Map.lookup k m)

dictSet :: Ord k => DictObj k v -> k -> Ptr v -> IO (DictObj k v)
dictSet (DictObj m) k v = return (DictObj (Map.insert k v m))

structNew :: Int -> IO (Ptr ())
structNew n = mallocBytes (fromIntegral n * 8)

structGet :: Ptr () -> Int -> IO (Ptr ())
structGet base i = return (base `plusPtr` (i * 8))

structSet :: Ptr () -> Int -> Ptr () -> IO ()
structSet base i val = poke (base `plusPtr` (i * 8)) val

throw :: Show a => a -> IO b
throw e = error ("exception: " ++ show e)