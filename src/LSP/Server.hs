module LSP.Server where

import LSP.JSON
import Parser.Parser (parseProgram)
import Session.Session (checkSourceWithPrelude)
import Lexer.Lexer (Tok (..), TokKind (..), lexAll)
import Data.List (isPrefixOf, findIndex)
import Data.Char (isDigit, isSpace)
import System.IO (hFlush, hSetBinaryMode, stdin, stdout, hSetBuffering, BufferMode (..))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Control.Exception (catch, SomeException)

data ServerState = ServerState
  { ssDocuments :: [(String, String)]
  , ssShutdown :: Bool
  }

initialState :: ServerState
initialState = ServerState [] False

runLSP :: IO ()
runLSP = do
  hSetBinaryMode stdin True
  hSetBinaryMode stdout True
  hSetBuffering stdout LineBuffering
  loop initialState

loop :: ServerState -> IO ()
loop st = do
  msg <- readMessage
  case msg of
    Nothing -> return ()
    Just body ->
      case parseJSON body of
        Left _ -> loop st
        Right json -> do
          st' <- handleMessage json st
          case st' of
            Nothing -> return ()
            Just st'' -> loop st''

readMessage :: IO (Maybe String)
readMessage = do
  headerLines <- readHeaders []
  case headerLines of
    Nothing -> return Nothing
    Just headers -> do
      let contentLength = findContentLength headers
      case contentLength of
        Nothing -> return Nothing
        Just n -> do
          body <- BS.hGet stdin n
          return (Just (map (toEnum . fromIntegral) (BS.unpack body)))
  where
    readHeaders acc = do
      lineBytes <- readLineBytes
      let line = map (toEnum . fromIntegral) (BS.unpack lineBytes)
      if null line
        then return (if null acc then Nothing else Just (reverse acc))
        else if line == "\r"
          then return (Just (reverse acc))
          else readHeaders (line : acc)
    readLineBytes = go BS.empty
      where
        go acc = do
          ch <- BS.hGetSome stdin 1
          if BS.null ch || ch == BSC.pack "\n"
            then return acc
            else go (acc `BS.append` ch)
    findContentLength headers =
      case [ drop 14 h | h <- headers, map lowerAscii (take 14 h) == "content-length" ] of
        (val : _) -> case reads (filter isDigit val) of
          ((n, _) : _) -> Just n
          [] -> Nothing
        [] -> Nothing
    lowerAscii c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c

writeMessage :: JSON -> IO ()
writeMessage json = do
  let body = renderJSON json
      header = "Content-Length: " ++ show (length body) ++ "\r\n\r\n"
  BS.hPut stdout (BSC.pack (header ++ body))
  hFlush stdout

handleMessage :: JSON -> ServerState -> IO (Maybe ServerState)
handleMessage msg st =
  case jLookup "method" msg >>= jStr of
    Just method -> handleMethod method msg st
    Nothing -> return (Just st)

handleMethod :: String -> JSON -> ServerState -> IO (Maybe ServerState)
handleMethod method msg st =
  case method of
    "initialize" -> do
      let reqId = jLookup "id" msg
      respond reqId (JObj
        [ ("capabilities", JObj
            [ ("textDocumentSync", JNum 1)
            , ("documentFormattingProvider", JBool False)
            , ("hoverProvider", JBool False)
            ])
        , ("serverInfo", JObj [("name", JStr "raskell-lsp"), ("version", JStr "1.0.0")])
        ])
      return (Just st)
    "initialized" -> return (Just st)
    "shutdown" -> do
      respond (jLookup "id" msg) JNull
      return (Just st { ssShutdown = True })
    "exit" -> return Nothing
    "textDocument/didOpen" -> do
      let uri = fromMaybeStr "" (jLookupPath ["params", "textDocument", "uri"] msg)
          text = fromMaybeStr "" (jLookupPath ["params", "textDocument", "text"] msg)
      let st' = storeDocument uri text st
      publishDiagnostics uri text
      return (Just st')
    "textDocument/didChange" -> do
      let uri = fromMaybeStr "" (jLookupPath ["params", "textDocument", "uri"] msg)
          changes = maybe [] jArr (jLookupPath ["params", "contentChanges"] msg)
          text = case reverse changes of
                   (change : _) -> fromMaybeStr "" (jLookup "text" change)
                   [] -> ""
      let st' = storeDocument uri text st
      publishDiagnostics uri text
      return (Just st')
    "textDocument/didSave" -> do
      let uri = fromMaybeStr "" (jLookupPath ["params", "textDocument", "uri"] msg)
      case lookup uri (ssDocuments st) of
        Just text -> publishDiagnostics uri text
        Nothing -> return ()
      return (Just st)
    "textDocument/didClose" -> do
      let uri = fromMaybeStr "" (jLookupPath ["params", "textDocument", "uri"] msg)
      return (Just st { ssDocuments = filter (\ (u, _) -> u /= uri) (ssDocuments st) })
    _ -> do
      case jLookup "id" msg of
        Just _ -> respond (jLookup "id" msg) JNull
        Nothing -> return ()
      return (Just st)

respond :: Maybe JSON -> JSON -> IO ()
respond reqId result =
  writeMessage (JObj
    [ ("jsonrpc", JStr "2.0")
    , ("id", maybe JNull id reqId)
    , ("result", result)
    ])

notify :: String -> JSON -> IO ()
notify method params =
  writeMessage (JObj
    [ ("jsonrpc", JStr "2.0")
    , ("method", JStr method)
    , ("params", params)
    ])

storeDocument :: String -> String -> ServerState -> ServerState
storeDocument uri text st =
  st { ssDocuments = (uri, text) : filter (\ (u, _) -> u /= uri) (ssDocuments st) }

publishDiagnostics :: String -> String -> IO ()
publishDiagnostics uri text = do
  let diags = diagnose text
  notify "textDocument/publishDiagnostics" (JObj
    [ ("uri", JStr uri)
    , ("diagnostics", JArr (map renderDiagnostic diags))
    ])

data Diagnostic = Diagnostic
  { dLine :: Int
  , dCol :: Int
  , dEndLine :: Int
  , dEndCol :: Int
  , dSeverity :: Int
  , dMessage :: String
  } deriving (Show)

renderDiagnostic :: Diagnostic -> JSON
renderDiagnostic d = JObj
  [ ("range", JObj
      [ ("start", JObj [("line", JNum (fromIntegral (dLine d))), ("character", JNum (fromIntegral (dCol d)))])
      , ("end", JObj [("line", JNum (fromIntegral (dEndLine d))), ("character", JNum (fromIntegral (dEndCol d)))])
      ])
  , ("severity", JNum (fromIntegral (dSeverity d)))
  , ("source", JStr "raskell")
  , ("message", JStr (dMessage d))
  ]

diagnose :: String -> [Diagnostic]
diagnose text =
  case checkSourceWithPrelude text of
    [] -> []
    (err : _) ->
      let line = extractLine err
          span' = locateSpan text (extractName err) line
      in [ Diagnostic (fst span') (snd span') (fst span') (snd span' + 1) 1 err ]

extractLine :: String -> Int
extractLine err =
  case preceding err "line " of
    [] -> 0
    rest ->
      let digits = takeWhile isDigit (drop 5 rest)
      in case reads digits of
           ((n, _) : _) -> max 0 (n - 1)
           [] -> 0
  where
    preceding s pat =
      case findIndex (\ i -> pat `isPrefixOf` drop i s) [0 .. length s] of
        Just i -> drop i s
        Nothing -> []

extractName :: String -> Maybe String
extractName err =
  case words err of
    (_ : _ : name : _) | "undefined" `isPrefixOf` err -> Just (filter (\ c -> c /= '\'' && c /= ':') name)
    _ -> Nothing

locateSpan :: String -> Maybe String -> Int -> (Int, Int)
locateSpan text mname fallbackLine =
  case mname of
    Just name ->
      case findLineWith text name of
        Just (ln, col) -> (ln, col)
        Nothing -> (fallbackLine, 0)
    Nothing -> (fallbackLine, 0)

findLineWith :: String -> String -> Maybe (Int, Int)
findLineWith text needle = go 0 (lines text)
  where
    go _ [] = Nothing
    go n (line : rest) =
      case findSub needle line 0 of
        Just col -> Just (n, col)
        Nothing -> go (n + 1) rest
    findSub pat hay i =
      case hay of
        [] -> Nothing
        _ | pat `isPrefixOf` hay -> Just i
          | otherwise -> findSub pat (tail hay) (i + 1)

fromMaybeStr :: String -> Maybe JSON -> String
fromMaybeStr def v = case v >>= jStr of
  Just s -> s
  Nothing -> def