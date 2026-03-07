module Web.Middleware
  ( logging
  , cors
  , contentType
  , applyMiddleware
  ) where

import Web.Types
import qualified Data.Map.Strict as Map

-- | Logging middleware: prints the request method and path to stdout.
logging :: Middleware
logging handler req = do
  putStrLn $ "[LOG] " ++ show (reqMethod req) ++ " " ++ reqPath req
  handler req

-- | CORS middleware: adds Access-Control-Allow-Origin and related headers.
cors :: Middleware
cors handler req = do
  resp <- handler req
  let hdrs = Map.union corsHeaders (resHeaders resp)
  return resp { resHeaders = hdrs }
  where
    corsHeaders = Map.fromList
      [ ("Access-Control-Allow-Origin", "*")
      , ("Access-Control-Allow-Methods", "GET, POST, PUT, DELETE, OPTIONS")
      , ("Access-Control-Allow-Headers", "Content-Type, Authorization")
      ]

-- | Content-Type middleware: sets the Content-Type header on the response.
contentType :: String -> Middleware
contentType ct handler req = do
  resp <- handler req
  let hdrs = Map.insert "Content-Type" ct (resHeaders resp)
  return resp { resHeaders = hdrs }

-- | Apply a list of middlewares to a handler (outermost first).
-- applyMiddleware [a, b, c] h  ==  a (b (c h))
applyMiddleware :: [Middleware] -> Handler -> Handler
applyMiddleware mws handler = foldr ($) handler mws
