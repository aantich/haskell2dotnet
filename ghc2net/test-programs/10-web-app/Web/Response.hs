module Web.Response
  ( ok
  , html
  , json
  , notFound
  , badRequest
  , redirect
  , renderResponse
  , parseRequest
  ) where

import Web.Types
import qualified Data.Map.Strict as Map
import Data.Char (toUpper, isSpace)

-- | 200 OK with plain text body.
ok :: String -> Response
ok body = Response
  { resStatus  = 200
  , resHeaders = Map.singleton "Content-Type" "text/plain"
  , resBody    = body
  }

-- | 200 OK with HTML body.
html :: String -> Response
html body = Response
  { resStatus  = 200
  , resHeaders = Map.singleton "Content-Type" "text/html"
  , resBody    = body
  }

-- | 200 OK with JSON body.
json :: String -> Response
json body = Response
  { resStatus  = 200
  , resHeaders = Map.singleton "Content-Type" "application/json"
  , resBody    = body
  }

-- | 404 Not Found.
notFound :: Response
notFound = Response
  { resStatus  = 404
  , resHeaders = Map.singleton "Content-Type" "text/plain"
  , resBody    = "404 Not Found"
  }

-- | 400 Bad Request.
badRequest :: String -> Response
badRequest msg = Response
  { resStatus  = 400
  , resHeaders = Map.singleton "Content-Type" "text/plain"
  , resBody    = msg
  }

-- | 302 Redirect.
redirect :: String -> Response
redirect url = Response
  { resStatus  = 302
  , resHeaders = Map.fromList [("Location", url), ("Content-Type", "text/plain")]
  , resBody    = "Redirecting to " ++ url
  }

-- | Render a Response into a full HTTP response string.
renderResponse :: Response -> String
renderResponse resp =
  statusLine ++ headerLines ++ "\r\n" ++ resBody resp
  where
    statusLine = "HTTP/1.1 " ++ show (resStatus resp) ++ " " ++ statusText (resStatus resp) ++ "\r\n"
    headerLines = concatMap renderHeader (Map.toList (resHeaders resp))
    renderHeader (k, v) = k ++ ": " ++ v ++ "\r\n"

statusText :: Int -> String
statusText 200 = "OK"
statusText 201 = "Created"
statusText 302 = "Found"
statusText 400 = "Bad Request"
statusText 404 = "Not Found"
statusText 500 = "Internal Server Error"
statusText n   = "Status " ++ show n

-- | Parse a raw HTTP request string into a Request.
-- Expects format: "METHOD /path HTTP/1.1\r\nHeader: Value\r\n\r\nbody"
parseRequest :: String -> Maybe Request
parseRequest raw =
  case splitLines raw of
    [] -> Nothing
    (requestLine : rest) ->
      case words' requestLine of
        (methodStr : pathStr : _) ->
          case parseMethod methodStr of
            Nothing -> Nothing
            Just m  ->
              let (path, query) = splitQuery pathStr
                  (hdrs, body) = splitHeadersBody rest
              in Just Request
                   { reqMethod  = m
                   , reqPath    = path
                   , reqHeaders = Map.fromList hdrs
                   , reqQuery   = parseQueryString query
                   , reqBody    = body
                   }
        _ -> Nothing

parseMethod :: String -> Maybe Method
parseMethod s = case map toUpper s of
  "GET"    -> Just GET
  "POST"   -> Just POST
  "PUT"    -> Just PUT
  "DELETE" -> Just DELETE
  _        -> Nothing

splitLines :: String -> [String]
splitLines [] = []
splitLines s =
  let (line, rest) = breakLine s
  in line : case rest of
              [] -> []
              _  -> splitLines rest

breakLine :: String -> (String, String)
breakLine [] = ([], [])
breakLine ('\r':'\n':rest) = ([], rest)
breakLine ('\n':rest) = ([], rest)
breakLine (c:cs) = let (line, rest) = breakLine cs in (c:line, rest)

words' :: String -> [String]
words' s = case dropWhile isSpace s of
  [] -> []
  s' -> let (w, rest) = break isSpace s' in w : words' rest

splitQuery :: String -> (String, String)
splitQuery s = case break (== '?') s of
  (path, [])    -> (path, [])
  (path, _:q) -> (path, q)

parseQueryString :: String -> QueryParams
parseQueryString [] = Map.empty
parseQueryString qs = Map.fromList (map parseParam (splitOnChar '&' qs))
  where
    parseParam s = case break (== '=') s of
      (k, [])   -> (k, "")
      (k, _:v) -> (k, v)

splitOnChar :: Char -> String -> [String]
splitOnChar _ [] = [""]
splitOnChar sep s =
  let (part, rest) = break (== sep) s
  in part : case rest of
              []     -> []
              (_:rs) -> splitOnChar sep rs

splitHeadersBody :: [String] -> ([(String, String)], String)
splitHeadersBody [] = ([], "")
splitHeadersBody ("" : rest) = ([], unlines' rest)
splitHeadersBody (line : rest) =
  let (hdrs, body) = splitHeadersBody rest
  in case break (== ':') line of
       (key, ':':' ':val) -> ((key, val) : hdrs, body)
       (key, ':':val)     -> ((key, val) : hdrs, body)
       _                  -> (hdrs, body)

unlines' :: [String] -> String
unlines' [] = ""
unlines' [x] = x
unlines' (x:xs) = x ++ "\n" ++ unlines' xs
