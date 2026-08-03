module Web.Router
  ( Route(..)
  , Router(..)
  , route
  , get
  , post
  , put
  , delete
  , dispatch
  , matchPath
  ) where

import Web.Types
import Web.Response (notFound)
import qualified Data.Map.Strict as Map

data Route = Route Method String Handler

data Router = Router [Route]

route :: Method -> String -> Handler -> Route
route = Route

get :: String -> Handler -> Route
get = Route GET

post :: String -> Handler -> Route
post = Route POST

put :: String -> Handler -> Route
put = Route PUT

delete :: String -> Handler -> Route
delete = Route DELETE

dispatch :: Router -> Request -> IO Response
dispatch (Router routes) req = go routes
  where
    go [] = return notFound
    go (Route m pat handler : rest)
      | m == reqMethod req =
          case matchPath pat (reqPath req) of
            Just params ->
              let req' = req { reqQuery = Map.union params (reqQuery req) }
              in handler req'
            Nothing -> go rest
      | otherwise = go rest

-- | Match a URL pattern against a path, extracting named parameters.
-- Pattern segments starting with ':' are named params.
-- e.g. matchPath "/users/:id" "/users/42" == Just (fromList [("id","42")])
matchPath :: String -> String -> Maybe (Map.Map String String)
matchPath pattern path =
  let patParts  = splitPath pattern
      pathParts = splitPath path
  in matchParts patParts pathParts Map.empty

splitPath :: String -> [String]
splitPath s = filter (not . null) (splitOn '/' s)

splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn sep s =
  let (part, rest) = break (== sep) s
  in part : case rest of
              []     -> []
              (_:rs) -> splitOn sep rs

matchParts :: [String] -> [String] -> Map.Map String String -> Maybe (Map.Map String String)
matchParts [] [] params = Just params
matchParts ((':':name):pats) (val:paths) params =
  matchParts pats paths (Map.insert name val params)
matchParts (pat:pats) (p:paths) params
  | pat == p  = matchParts pats paths params
  | otherwise = Nothing
matchParts _ _ _ = Nothing
