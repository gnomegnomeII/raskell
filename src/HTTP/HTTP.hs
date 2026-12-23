module HTTP.HTTP where

import Net.Net
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isDigit, isSpace, toLower)

data HTTPResponse = HTTPResponse
  { hrStatus :: Int
  , hrHeaders :: [(String, String)]
  , hrBody :: String
  , hrRaw :: String
  } deriving (Show)

parseUrl :: String -> Maybe (Bool, String, Int, String)
parseUrl url =
  case scheme of
    "https" -> Just (True, hostPart, portOr 443, pathPart)
    "http" -> Just (False, hostPart, portOr 80, pathPart)
    _ -> Nothing
  where
    (scheme, rest0) =
      case break (== ':') url of
        (s, ':' : '/' : '/' : r) -> (map toLower s, r)
        _ -> ("", url)
    rest = rest0
    (authority, path0) = break (== '/') rest
    pathPart = if null path0 then "/" else path0
    (hostPart, mport) = case break (== ':') authority of
      (h, ':' : p) | all isDigit p && not (null p) -> (h, Just (read p))
      (h, _) -> (h, Nothing)
    portOr def = maybe def id mport

httpGet :: String -> IO HTTPResponse
httpGet url = httpRequest "GET" url "" []

httpPost :: String -> String -> IO HTTPResponse
httpPost url body = httpRequest "POST" url body [("Content-Type", "text/plain")]

httpRequest :: String -> String -> String -> [(String, String)] -> IO HTTPResponse
httpRequest method url body headers =
  case parseUrl url of
    Nothing -> return (HTTPResponse 0 [] ("invalid url: " ++ url) "")
    Just (useTLS, host, port, path) -> do
      opened <- openConn host port useTLS
      case opened of
        Left err -> return (HTTPResponse 0 [] err "")
        Right conn -> do
          let hdrLines = concatMap (\ (k, v) -> k ++ ": " ++ v ++ "\r\n") headers
              req = method ++ " " ++ path ++ " HTTP/1.1\r\n"
                    ++ "Host: " ++ host ++ "\r\n"
                    ++ "User-Agent: raskell/1.0\r\n"
                    ++ "Accept: */*\r\n"
                    ++ hdrLines
                    ++ (if null body then "" else "Content-Length: " ++ show (length body) ++ "\r\n")
                    ++ "Connection: close\r\n\r\n"
                    ++ body
          _ <- sendConn conn (BC.pack req)
          raw <- recvAll conn
          closeConn conn
          return (parseResponse (BC.unpack raw))

parseResponse :: String -> HTTPResponse
parseResponse raw =
  let ls = lines raw
      starts = [ i | (i, l) <- zip [0 ..] ls, take 5 l == "HTTP/" ]
      startIdx = case starts of
        [] -> 0
        _ -> last starts
      (statusLine, rest) = case drop startIdx ls of
        (l : r) -> (l, r)
        [] -> ("", [])
      status = parseStatus statusLine
      (hdrLines, bodyLines) = break (null . stripCR) rest
      headers = [ (strip k, strip (drop 1 v))
                | line <- hdrLines
                , let (k, v) = break (== ':') (stripCR line)
                , not (null v)
                ]
      rawBody = unlines (map stripCR bodyLines)
  in HTTPResponse status headers (dechunk rawBody) raw

dechunk :: String -> String
dechunk body
  | looksChunked body = concat (chunks body)
  | otherwise = body
  where
    looksChunked s = case words (takeWhile (/= '\n') s) of
      (w : _) -> not (null w) && all isHexDigitStr w
      _ -> False
    isHexDigitStr c = isDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
    chunks s = case break (== '\n') s of
      (sizeLine, rest) ->
        case reads ("0x" ++ takeWhile isHexDigitStr (stripCR sizeLine)) of
          ((n, _) : _) | n == (0 :: Int) -> []
            | otherwise ->
                let content = take n (drop 1 rest)
                    remaining = drop (n + 2) rest
                in content : chunks remaining
          _ -> [rest]

isHexDigit :: Char -> Bool
isHexDigit c = isDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

parseStatus :: String -> Int
parseStatus line =
  case drop 1 (words line) of
    (codeWord : _) -> case reads (takeWhile isDigit codeWord) of
      ((n, _) : _) -> n
      [] -> 0
    [] -> 0

stripCR :: String -> String
stripCR = reverse . dropWhile (== '\r') . reverse

strip :: String -> String
strip = reverse . dropWhile isSpace . reverse . dropWhile isSpace

headerOf :: HTTPResponse -> String -> Maybe String
headerOf r name = lookup (map toLower name) (map (\ (k, v) -> (map toLower k, v)) (hrHeaders r))