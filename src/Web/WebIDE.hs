module Web.WebIDE where

import Foreign
import Foreign.C.Types (CSize (..), CInt (..))
import Foreign.Ptr
import Control.Exception (SomeException, catch, finally)
import Control.Monad (forever, unless, when)
import Data.Char (isSpace, ord)
import Data.Word (Word8, Word16, Word32)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import System.Environment (getExecutablePath)
import System.Process (readProcessWithExitCode)
import System.Exit (ExitCode (..))
import Session.Session (checkSourceWithPrelude)

foreign import ccall unsafe "socket" c_socket :: CInt -> CInt -> CInt -> IO CInt
foreign import ccall unsafe "bind" c_bind :: CInt -> Ptr () -> CInt -> IO CInt
foreign import ccall unsafe "listen" c_listen :: CInt -> CInt -> IO CInt
foreign import ccall unsafe "accept" c_accept :: CInt -> Ptr () -> Ptr () -> IO CInt
foreign import ccall unsafe "read" c_read :: CInt -> Ptr Word8 -> CSize -> IO CInt
foreign import ccall unsafe "write" c_write :: CInt -> Ptr Word8 -> CSize -> IO CInt
foreign import ccall unsafe "close" c_close :: CInt -> IO CInt

startWebIDE :: Int -> IO ()
startWebIDE port = do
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
  putStrLn ("Raskell web IDE on http://127.0.0.1:" ++ show port)
  forever $ do
    client <- c_accept sock nullPtr nullPtr
    serveClient client `catch` (\ (_ :: SomeException) -> return ())
    _ <- c_close client
    return ()

htons :: Int -> Word16
htons p = fromIntegral ((p `mod` 256) * 256 + p `div` 256)

readRequest :: CInt -> IO (String, String)
readRequest fd = go "" 
  where
    go acc = do
      chunk <- readFd fd 4096
      if BS.null chunk
        then return (acc, "")
        else do
          let all' = acc ++ BC.unpack chunk
          case breakOn "\r\n\r\n" all' of
            Just (headers, rest) ->
              let len = contentLength headers
              in if length rest >= len
                   then return (headers, take len rest)
                   else more headers len rest
            Nothing -> go all'
    more headers len rest = do
      chunk <- readFd fd 4096
      if BS.null chunk
        then return (headers, rest)
        else more headers len (rest ++ BC.unpack chunk)

breakOn :: String -> String -> Maybe (String, String)
breakOn pat hay = search "" hay
  where
    search pre s
      | pat `prefix` s = Just (pre, drop (length pat) s)
      | otherwise = case s of
          [] -> Nothing
          (c : cs) -> search (pre ++ [c]) cs
    prefix p s = take (length p) s == p

contentLength :: String -> Int
contentLength headers =
  case [ v | line <- lines headers, let l = map lowerAscii line, "content-length:" `prefix` l, let v = drop 15 l ] of
    (v : _) -> min 1000000 (case reads (filter (not . isSpace) v) of
      ((n, _) : _) -> max 0 n
      [] -> 0)
    [] -> 0
  where
    lowerAscii c = if c >= 'A' && c <= 'Z' then toEnum (ord c + 32) else c
    prefix p s = take (length p) s == p

headerValue :: String -> String -> Maybe String
headerValue headers name =
  case [ drop (length name + 1) (dropWhile isSpace (drop (length name) l))
       | line <- lines headers
       , let l = map lowerAscii line
       , prefix (name ++ ":") l
       ] of
    (v : _) -> Just v
    [] -> Nothing
  where
    lowerAscii c = if c >= 'A' && c <= 'Z' then toEnum (ord c + 32) else c
    prefix p s = take (length p) s == p

readFd :: CInt -> Int -> IO BS.ByteString
readFd fd n = allocaBytes n $ \buf -> do
  got <- c_read fd buf (fromIntegral n)
  if got <= 0 then return BS.empty else BS.pack <$> peekArray (fromIntegral got) buf

writeFd :: CInt -> String -> IO ()
writeFd fd str = BS.useAsCString (BC.pack str) $ \ptr ->
  unless (null str) $ do
    _ <- c_write fd (castPtr ptr) (fromIntegral (length str))
    return ()

body403 :: String
body403 = "cross-origin denied"

serveClient :: CInt -> IO ()
serveClient fd = do
  (headers, body) <- readRequest fd
  let requestLine = takeWhile (/= '\r') headers
      isCheck = contains "/check" requestLine
      isRun = contains "/run" requestLine
      origin = headerValue headers "origin"
      sameOrigin = case origin of
        Nothing -> True
        Just o -> any (\allowed -> take (length allowed) o == allowed)
                    ["http://127.0.0.1", "http://localhost"]
  if (isCheck || isRun) && not sameOrigin
    then writeFd fd ("HTTP/1.1 403 Forbidden\r\nContent-Type: text/plain\r\nContent-Length: " ++ show (length body403) ++ "\r\nConnection: close\r\n\r\n" ++ body403)
    else if isCheck
      then respond fd "application/json" (errorsJSON body)
      else if isRun
        then do
          out <- runSnippet body
          respond fd "application/json" (outputJSON out)
        else respond fd "text/html; charset=utf-8" idePage
  where
    contains pat s = any (\i -> take (length pat) (drop i s) == pat) [0 .. length s - length pat]
    _unusedPrefix p s = take (length p) s == p

respond :: CInt -> String -> String -> IO ()
respond fd contentType body =
  writeFd fd ("HTTP/1.1 200 OK\r\nContent-Type: " ++ contentType
              ++ "\r\nContent-Length: " ++ show (length body)
              ++ "\r\nConnection: close\r\n\r\n" ++ body)

jsonEscape :: String -> String
jsonEscape s = concatMap esc s
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc c
      | ord c < 32 = " "
      | otherwise = [c]

errorsJSON :: String -> String
errorsJSON code =
  let errs = checkSourceWithPrelude code
  in "{\"errors\":[" ++ intercalateComma (map jsonEscape errs) ++ "]}"

outputJSON :: String -> String
outputJSON out = "{\"output\":\"" ++ jsonEscape out ++ "\"}"

intercalateComma :: [String] -> String
intercalateComma [] = ""
intercalateComma [x] = "\"" ++ x ++ "\""
intercalateComma (x : xs) = "\"" ++ x ++ "\"," ++ intercalateComma xs

runSnippet :: String -> IO String
runSnippet code = do
  exe <- getExecutablePath
  (_, out, err) <- readProcessWithExitCode exe ["-"] code
  return (out ++ err)

idePage :: String
idePage = unlines
  [ "<!doctype html><html><head><meta charset='utf-8'>"
  , "<title>Raskell IDE</title>"
  , "<style>"
  , "body{margin:0;background:#10131a;color:#d7dde8;font:14px ui-monospace,Menlo,monospace;height:100vh;display:flex;flex-direction:column}"
  , "header{padding:10px 16px;background:#161b24;border-bottom:1px solid #222a36;display:flex;gap:10px;align-items:center}"
  , "header h1{font-size:15px;margin:0;color:#9ecbff;font-weight:600}"
  , "button{background:#243044;color:#d7dde8;border:1px solid #33415a;border-radius:6px;padding:6px 14px;font:inherit;cursor:pointer}"
  , "button:hover{background:#2c3a52}"
  , "button.run{background:#1d3a2a;border-color:#2f5c43}"
  , "main{flex:1;display:flex;min-height:0}"
  , ".editor{position:relative;flex:1.4;min-width:0;border-right:1px solid #222a36}"
  , "textarea,pre.highlight{margin:0;padding:16px;border:0;font:inherit;white-space:pre;tab-size:2;position:absolute;inset:0;overflow:auto}"
  , "textarea{resize:none;background:transparent;color:transparent;caret-color:#9ecbff;outline:none;z-index:2}"
  , "pre.highlight{pointer-events:none;color:#d7dde8;z-index:1}"
  , ".out{flex:1;padding:16px;overflow:auto;white-space:pre-wrap;color:#9aa7b8}"
  , ".out .err{color:#ff7b72}"
  , ".out .ok{color:#7ee787}"
  , ".kw{color:#ff7b72}.str{color:#a5d6ff}.num{color:#79c0ff}.ty{color:#ffa657}.com{color:#8b949e}.sym{color:#d2a8ff}.var{color:#7ee787}"
  , "</style></head><body>"
  , "<header><h1>Raskell IDE</h1><button onclick='check()'>Check</button><button class='run' onclick='run()'>Run</button></header>"
  , "<main><div class='editor'><pre class='highlight' id='hl'></pre><textarea id='code' spellcheck='false'></textarea></div><div class='out' id='out'>ready.</div></main>"
  , "<script>"
  , "const code = document.getElementById('code');"
  , "const hl = document.getElementById('hl');"
  , "const out = document.getElementById('out');"
  , "const KW = /\\b(if|then|else|case|of|let|in|where|def|end|do|while|for|unless|class|module|import|mut|var|try|catch|throw|lazy|force|return|when|rescue|begin|attr|self)\\b/g;"
  , "const esc = s => s.replace(/&/g,'&amp;').replace(/</g,'&lt;').replace(/>/g,'&gt;');"
  , "function highlight(src){"
  , "  let s = esc(src);"
  , "  s = s.replace(/(#[^\\n]*|--[^\\n]*)/g, m => '\\u0000C' + m + '\\u0000');"
  , "  s = s.replace(/\"(?:[^\"\\\\]|\\\\.)*\"/g, m => '\\u0000S' + m + '\\u0000');"
  , "  s = s.replace(KW, '<span class=kw>$1</span>');"
  , "  s = s.replace(/\\b\\d+(?:\\.\\d+)?\\b/g, '<span class=num>$&</span>');"
  , "  s = s.replace(/\\b[A-Z][A-Za-z0-9_]*\\b/g, '<span class=ty>$&</span>');"
  , "  s = s.replace(/:[a-zA-Z_][a-zA-Z0-9_?!]*/g, '<span class=sym>$&</span>');"
  , "  s = s.replace(/\\$[a-zA-Z_][a-zA-Z0-9_]*/g, '<span class=var>$&</span>');"
  , "  s = s.replace(/\\u0000C([\\s\\S]*?)\\u0000/g, '<span class=com>$1</span>');"
  , "  s = s.replace(/\\u0000S([\\s\\S]*?)\\u0000/g, '<span class=str>$1</span>');"
  , "  return s + '\\n';"
  , "}"
  , "function sync(){ hl.innerHTML = highlight(code.value); }"
  , "code.addEventListener('input', sync);"
  , "code.addEventListener('scroll', () => { hl.scrollTop = code.scrollTop; hl.scrollLeft = code.scrollLeft; });"
  , "code.value = 'fib n = if n < 2 then n else fib (n-1) + fib (n-2)\\nputs (fib 15)\\n';"
  , "sync();"
  , "async function post(path){"
  , "  const r = await fetch(path, {method:'POST', body: code.value});"
  , "  return await r.json();"
  , "}"
  , "async function check(){"
  , "  out.textContent = 'checking...';"
  , "  try { const j = await post('/check');"
  , "    if (j.errors.length === 0) out.innerHTML = '<span class=ok>no errors</span>';"
  , "    else out.innerHTML = j.errors.map(e => '<div class=err>' + e.replace(/&/g,'&amp;').replace(/</g,'&lt;') + '</div>').join('');"
  , "  } catch (e) { out.textContent = 'server error: ' + e; }"
  , "}"
  , "async function run(){"
  , "  out.textContent = 'running...';"
  , "  try { const j = await post('/run'); out.textContent = j.output || '(no output)'; }"
  , "  catch (e) { out.textContent = 'server error: ' + e; }"
  , "}"
  , "</script></body></html>"
  ]