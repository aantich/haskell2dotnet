module Main where

import Web.Types
import Web.Router
import Web.Middleware
import Web.Template
import Web.Response
import Web.App
import Web.Json
import qualified Data.Map.Strict as Map

------------------------------------------------------------------------
-- Template definitions
------------------------------------------------------------------------

pageTemplate :: Template
pageTemplate = parseTemplate $ concat
  [ "<html><head><title>{{title}}</title></head><body>"
  , "<h1>{{title}}</h1>"
  , "{{#if subtitle}}<h2>{{subtitle}}</h2>{{/if}}"
  , "<div>{{content}}</div>"
  , "</body></html>"
  ]

userListTemplate :: Template
userListTemplate = parseTemplate $ concat
  [ "<html><head><title>Users</title></head><body>"
  , "<h1>User List</h1>"
  , "<ul>"
  , "{{#each users as user}}<li>{{user.name}} ({{user.email}})</li>{{/each}}"
  , "</ul>"
  , "</body></html>"
  ]

------------------------------------------------------------------------
-- Sample data
------------------------------------------------------------------------

sampleUsers :: [Map.Map String String]
sampleUsers =
  [ Map.fromList [("id", "1"), ("name", "Alice"),   ("email", "alice@example.com")]
  , Map.fromList [("id", "2"), ("name", "Bob"),     ("email", "bob@example.com")]
  , Map.fromList [("id", "3"), ("name", "Charlie"), ("email", "charlie@example.com")]
  ]

findUser :: String -> Maybe (Map.Map String String)
findUser uid = case filter (\u -> Map.lookup "id" u == Just uid) sampleUsers of
  (u:_) -> Just u
  []    -> Nothing

------------------------------------------------------------------------
-- Handlers
------------------------------------------------------------------------

homeHandler :: Handler
homeHandler _req = do
  let ctx = addVar "title" "Welcome"
          $ addVar "subtitle" "A Haskell Web Framework"
          $ addVar "content" "This is the home page, built with our mini web framework."
          $ mkContext
  return $ html (renderTemplate ctx pageTemplate)

aboutHandler :: Handler
aboutHandler _req = do
  let ctx = addVar "title" "About"
          $ addVar "content" "This framework supports routing, middleware, templates, and JSON."
          $ mkContext
  return $ html (renderTemplate ctx pageTemplate)

getUsersHtmlHandler :: Handler
getUsersHtmlHandler _req = do
  let ctx = addList "users" sampleUsers mkContext
  return $ html (renderTemplate ctx userListTemplate)

getUsersApiHandler :: Handler
getUsersApiHandler _req = do
  let usersJson = JArr
        [ object [ "id" .= JNum 1, "name" .= JStr "Alice",   "email" .= JStr "alice@example.com" ]
        , object [ "id" .= JNum 2, "name" .= JStr "Bob",     "email" .= JStr "bob@example.com" ]
        , object [ "id" .= JNum 3, "name" .= JStr "Charlie", "email" .= JStr "charlie@example.com" ]
        ]
  return $ json (encode usersJson)

getUserByIdHandler :: Handler
getUserByIdHandler req = do
  let uid = maybe "" id (Map.lookup "id" (reqQuery req))
  case findUser uid of
    Just u ->
      let userJson = object
            [ "id"    .= JNum (read (maybe "0" id (Map.lookup "id" u)) :: Double)
            , "name"  .= JStr (maybe "" id (Map.lookup "name" u))
            , "email" .= JStr (maybe "" id (Map.lookup "email" u))
            ]
      in return $ json (encode userJson)
    Nothing ->
      return $ Response 404 (Map.singleton "Content-Type" "application/json")
                         (encode (object ["error" .= JStr "User not found"]))

createUserHandler :: Handler
createUserHandler req = do
  let body = reqBody req
      responseJson = object
        [ "status"  .= JStr "created"
        , "message" .= JStr ("Received: " ++ body)
        ]
  return $ Response 201 (Map.singleton "Content-Type" "application/json")
                    (encode responseJson)

------------------------------------------------------------------------
-- Application setup
------------------------------------------------------------------------

app :: App
app = use logging
    $ use cors
    $ addRoute (get  "/"              homeHandler)
    $ addRoute (get  "/about"         aboutHandler)
    $ addRoute (get  "/users"         getUsersHtmlHandler)
    $ addRoute (get  "/api/users"     getUsersApiHandler)
    $ addRoute (get  "/api/users/:id" getUserByIdHandler)
    $ addRoute (post "/api/users"     createUserHandler)
    $ newApp

------------------------------------------------------------------------
-- Test harness
------------------------------------------------------------------------

mkReq :: Method -> String -> String -> Request
mkReq m p body = Request
  { reqMethod  = m
  , reqPath    = p
  , reqHeaders = Map.empty
  , reqQuery   = Map.empty
  , reqBody    = body
  }

separator :: IO ()
separator = putStrLn (replicate 60 '=')

main :: IO ()
main = do
  putStrLn "=== Web Application Framework Test ==="
  putStrLn ""

  -- Test 1: Home page with template rendering
  putStrLn "--- Test 1: GET / (home page with template) ---"
  r1 <- handleRequest app (mkReq GET "/" "")
  putStrLn $ "Status: " ++ show (resStatus r1)
  putStrLn $ "Content-Type: " ++ maybe "N/A" id (Map.lookup "Content-Type" (resHeaders r1))
  putStrLn $ "CORS: " ++ maybe "N/A" id (Map.lookup "Access-Control-Allow-Origin" (resHeaders r1))
  putStrLn $ "Body length: " ++ show (length (resBody r1)) ++ " chars"
  putStrLn $ "Body preview: " ++ take 80 (resBody r1) ++ "..."
  separator

  -- Test 2: About page
  putStrLn "--- Test 2: GET /about ---"
  r2 <- handleRequest app (mkReq GET "/about" "")
  putStrLn $ "Status: " ++ show (resStatus r2)
  putStrLn $ "Body preview: " ++ take 80 (resBody r2) ++ "..."
  separator

  -- Test 3: User list HTML with template loop
  putStrLn "--- Test 3: GET /users (HTML with template loop) ---"
  r3 <- handleRequest app (mkReq GET "/users" "")
  putStrLn $ "Status: " ++ show (resStatus r3)
  putStrLn $ "Body: " ++ resBody r3
  separator

  -- Test 4: API users JSON
  putStrLn "--- Test 4: GET /api/users (JSON API) ---"
  r4 <- handleRequest app (mkReq GET "/api/users" "")
  putStrLn $ "Status: " ++ show (resStatus r4)
  putStrLn $ "Content-Type: " ++ maybe "N/A" id (Map.lookup "Content-Type" (resHeaders r4))
  putStrLn $ "Body: " ++ resBody r4
  separator

  -- Test 5: API user by ID (path param extraction)
  putStrLn "--- Test 5: GET /api/users/2 (path param :id) ---"
  r5 <- handleRequest app (mkReq GET "/api/users/2" "")
  putStrLn $ "Status: " ++ show (resStatus r5)
  putStrLn $ "Body: " ++ resBody r5
  separator

  -- Test 6: API user not found
  putStrLn "--- Test 6: GET /api/users/99 (not found) ---"
  r6 <- handleRequest app (mkReq GET "/api/users/99" "")
  putStrLn $ "Status: " ++ show (resStatus r6)
  putStrLn $ "Body: " ++ resBody r6
  separator

  -- Test 7: POST create user
  putStrLn "--- Test 7: POST /api/users ---"
  r7 <- handleRequest app (mkReq POST "/api/users" "{\"name\":\"Dave\"}")
  putStrLn $ "Status: " ++ show (resStatus r7)
  putStrLn $ "Body: " ++ resBody r7
  separator

  -- Test 8: 404 for unknown route
  putStrLn "--- Test 8: GET /nonexistent (404) ---"
  r8 <- handleRequest app (mkReq GET "/nonexistent" "")
  putStrLn $ "Status: " ++ show (resStatus r8)
  putStrLn $ "Body: " ++ resBody r8
  separator

  -- Test 9: HTTP response rendering
  putStrLn "--- Test 9: Full HTTP response rendering ---"
  putStrLn $ renderResponse r4
  separator

  -- Test 10: HTTP request parsing
  putStrLn "--- Test 10: Parse raw HTTP request ---"
  let rawReq = "GET /api/users?page=2&limit=10 HTTP/1.1\r\nHost: localhost\r\nAccept: application/json\r\n\r\n"
  case parseRequest rawReq of
    Just req -> do
      putStrLn $ "Method: " ++ show (reqMethod req)
      putStrLn $ "Path: " ++ reqPath req
      putStrLn $ "Query: " ++ show (reqQuery req)
      putStrLn $ "Headers: " ++ show (reqHeaders req)
      -- Dispatch the parsed request through the app
      r10 <- handleRequest app req
      putStrLn $ "Response status: " ++ show (resStatus r10)
      putStrLn $ "Response body: " ++ resBody r10
    Nothing -> putStrLn "Failed to parse request"
  separator

  -- Test 11: Template conditionals
  putStrLn "--- Test 11: Template conditionals ---"
  let tmpl = parseTemplate "Hello {{name}}! {{#if premium}}You are a premium user.{{/if}}{{#if basic}}Basic user.{{/if}}"
  let ctx1 = addVar "name" "Alice" $ addVar "premium" "true" $ mkContext
  putStrLn $ "With premium: " ++ renderTemplate ctx1 tmpl
  let ctx2 = addVar "name" "Bob" $ addVar "basic" "yes" $ mkContext
  putStrLn $ "With basic: " ++ renderTemplate ctx2 tmpl
  separator

  -- Test 12: JSON encoding edge cases
  putStrLn "--- Test 12: JSON encoding ---"
  putStrLn $ "Null: " ++ encode JNull
  putStrLn $ "Bool: " ++ encode (JBool True) ++ ", " ++ encode (JBool False)
  putStrLn $ "Num (int): " ++ encode (JNum 42)
  putStrLn $ "Num (float): " ++ encode (JNum 3.14)
  putStrLn $ "String with escapes: " ++ encode (JStr "hello \"world\"\nnewline")
  putStrLn $ "Empty array: " ++ encode (JArr [])
  putStrLn $ "Nested: " ++ encode (object ["a" .= JArr [JNum 1, JNum 2], "b" .= object ["c" .= JBool True]])
  separator

  putStrLn "=== All tests complete ==="
