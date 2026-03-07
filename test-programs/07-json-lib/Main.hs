module Main where

import JSON.Types
import JSON.Parser (parseJSON)
import JSON.Pretty (prettyPrint, compact, prettyPrintIO)
import JSON.Builder (object, array, string, number, bool, null', (.=))
import JSON.Transform (merge, mapValues, filterKeys, flatten, query)

-- | Test helper: print a section header
section :: String -> IO ()
section title = do
  putStrLn ""
  putStrLn ("=== " ++ title ++ " ===")

-- | Test helper: assert equality
assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual
  | expected == actual = putStrLn ("  PASS: " ++ label)
  | otherwise = putStrLn ("  FAIL: " ++ label
                          ++ "\n    expected: " ++ show expected
                          ++ "\n    actual:   " ++ show actual)

-- | Sample JSON string for parsing tests
sampleJSON :: String
sampleJSON = unlines
  [ "{"
  , "  \"name\": \"Alice\","
  , "  \"age\": 30,"
  , "  \"active\": true,"
  , "  \"scores\": [95, 87, 92],"
  , "  \"address\": {"
  , "    \"city\": \"Springfield\","
  , "    \"zip\": \"62701\""
  , "  },"
  , "  \"notes\": null"
  , "}"
  ]

main :: IO ()
main = do
  putStrLn "JSON Library Test Suite"
  putStrLn "======================"

  -- 1. Parser tests
  section "Parser"

  -- Parse primitives
  assertEqual "parse null" (Just JNull) (parseJSON "null")
  assertEqual "parse true" (Just (JBool True)) (parseJSON "true")
  assertEqual "parse false" (Just (JBool False)) (parseJSON "false")
  assertEqual "parse integer" (Just (JNumber 42.0)) (parseJSON "42")
  assertEqual "parse negative" (Just (JNumber (-3.14))) (parseJSON "-3.14")
  assertEqual "parse exponent" (Just (JNumber 1500.0)) (parseJSON "1.5e3")
  assertEqual "parse string" (Just (JString "hello")) (parseJSON "\"hello\"")
  assertEqual "parse escapes" (Just (JString "a\nb\tc")) (parseJSON "\"a\\nb\\tc\"")
  assertEqual "parse empty array" (Just (JArray [])) (parseJSON "[]")
  assertEqual "parse empty object" (Just (JObject [])) (parseJSON "{}")

  -- Parse complex JSON
  let parsed = parseJSON sampleJSON
  case parsed of
    Nothing -> putStrLn "  FAIL: could not parse sample JSON"
    Just json -> do
      putStrLn "  PASS: parsed sample JSON"

      -- 2. Type predicates & accessors
      section "Types & Accessors"

      assertEqual "at name" (Just (JString "Alice")) (json `at` "name")
      assertEqual "at age" (Just (JNumber 30.0)) (json `at` "age")
      assertEqual "at active" (Just (JBool True)) (json `at` "active")
      assertEqual "at notes" (Just JNull) (json `at` "notes")
      assertEqual "at missing" Nothing (json `at` "missing")

      case json `at` "scores" of
        Just scores -> do
          assertEqual "atIndex 0" (Just (JNumber 95.0)) (scores `atIndex` 0)
          assertEqual "atIndex 2" (Just (JNumber 92.0)) (scores `atIndex` 2)
          assertEqual "atIndex OOB" Nothing (scores `atIndex` 5)
        Nothing -> putStrLn "  FAIL: scores not found"

      assertEqual "isNull" True (isNull JNull)
      assertEqual "isString" True (isString (JString "hi"))
      assertEqual "toBool" (Just True) (toBool (JBool True))
      assertEqual "toNumber" (Just 42.0) (toNumber (JNumber 42.0))
      assertEqual "toString" (Just "hi") (JSON.Types.toString (JString "hi"))

      -- 3. Pretty printer
      section "Pretty Printer"

      putStrLn "  Pretty-printed (2-space indent):"
      let pretty = prettyPrint 2 json
      putStrLn (addIndent "    " pretty)

      putStrLn ""
      putStrLn "  Compact:"
      putStrLn ("    " ++ compact json)

      -- 4. Builder DSL
      section "Builder DSL"

      let built = object
            [ "name"    .= string "Bob"
            , "age"     .= number 25
            , "admin"   .= bool False
            , "tags"    .= array [string "dev", string "haskell"]
            , "meta"    .= null'
            ]

      putStrLn "  Built JSON:"
      putStrLn (addIndent "    " (prettyPrint 2 built))

      assertEqual "builder name" (Just (JString "Bob")) (built `at` "name")
      assertEqual "builder age" (Just (JNumber 25.0)) (built `at` "age")

      -- 5. Transform tests
      section "Transform"

      -- Merge
      let base = object ["x" .= number 1, "y" .= number 2]
      let overlay = object ["y" .= number 99, "z" .= number 3]
      let merged = merge base overlay
      assertEqual "merge keeps x" (Just (JNumber 1.0)) (merged `at` "x")
      assertEqual "merge overwrites y" (Just (JNumber 99.0)) (merged `at` "y")
      assertEqual "merge adds z" (Just (JNumber 3.0)) (merged `at` "z")

      -- Deep merge
      let obj1 = object ["a" .= object ["x" .= number 1, "y" .= number 2]]
      let obj2 = object ["a" .= object ["y" .= number 99, "z" .= number 3]]
      let deepMerged = merge obj1 obj2
      case query "a.y" deepMerged of
        Just (JNumber n) -> assertEqual "deep merge a.y" 99.0 n
        _                -> putStrLn "  FAIL: deep merge a.y not found"

      -- mapValues
      let doubled = mapValues doubleNumber (object ["a" .= number 1, "b" .= number 2])
      assertEqual "mapValues a" (Just (JNumber 2.0)) (doubled `at` "a")
      assertEqual "mapValues b" (Just (JNumber 4.0)) (doubled `at` "b")

      -- filterKeys
      let filtered = filterKeys (/= "notes") json
      assertEqual "filterKeys removes notes" Nothing (filtered `at` "notes")
      assertEqual "filterKeys keeps name" (Just (JString "Alice")) (filtered `at` "name")

      -- flatten
      let flat = flatten (object
            [ "a" .= object ["b" .= number 1, "c" .= number 2]
            , "d" .= number 3
            ])
      putStrLn "  Flattened paths:"
      mapM_ (\(path, val) -> putStrLn ("    " ++ path ++ " = " ++ show val)) flat

      -- query
      assertEqual "query address.city"
        (Just (JString "Springfield"))
        (query "address.city" json)
      assertEqual "query address.zip"
        (Just (JString "62701"))
        (query "address.zip" json)
      assertEqual "query missing.path" Nothing (query "foo.bar" json)

      -- 6. Round-trip test
      section "Round-trip (parse -> compact -> parse)"

      let compacted = compact json
      let reparsed = parseJSON compacted
      assertEqual "round-trip equality" (Just json) reparsed

  -- Additional edge cases
  section "Edge Cases"

  -- Nested arrays
  let nestedArr = "[[1,2],[3,[4,5]]]"
  case parseJSON nestedArr of
    Just val -> do
      putStrLn "  PASS: nested arrays parsed"
      assertEqual "nested compact round-trip" nestedArr (compact val)
    Nothing -> putStrLn "  FAIL: nested arrays"

  -- Unicode escape
  assertEqual "unicode escape"
    (Just (JString "\x00e9"))
    (parseJSON "\"\\u00e9\"")

  -- Empty string
  assertEqual "empty string" (Just (JString "")) (parseJSON "\"\"")

  -- Whitespace tolerance
  assertEqual "whitespace" (Just (JNumber 42.0)) (parseJSON "  42  ")

  putStrLn ""
  putStrLn "All tests complete."

-- | Helper: double a JSON number, pass through others
doubleNumber :: JSON -> JSON
doubleNumber (JNumber n) = JNumber (n * 2)
doubleNumber x           = x

-- | Helper: add indentation prefix to each line
addIndent :: String -> String -> String
addIndent prefix = unlines . map (prefix ++) . lines
