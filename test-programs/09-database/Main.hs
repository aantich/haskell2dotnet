module Main where

import qualified Data.Map.Strict as Map

import DB.Types
import DB.Engine
import DB.Query.Expr
import DB.Query.Execute
import DB.Query.Parser
import DB.Format

-- ========================================================================
-- Helper: run a query and print the result
-- ========================================================================

runQuery :: String -> String -> Database -> IO ()
runQuery title sql db = do
  putStrLn $ "\n=== " ++ title ++ " ==="
  putStrLn $ "SQL: " ++ sql
  case parseQuery sql of
    Left err -> putStrLn $ "Parse error: " ++ err
    Right query ->
      case executeQuery query db of
        Left err  -> putStrLn $ "Execution error: " ++ err
        Right tbl -> putStr (formatTable tbl)

runQueryAST :: String -> Query -> Database -> IO ()
runQueryAST title query db = do
  putStrLn $ "\n=== " ++ title ++ " ==="
  case executeQuery query db of
    Left err  -> putStr $ "Execution error: " ++ err
    Right tbl -> putStr (formatTable tbl)

-- ========================================================================
-- Build test database
-- ========================================================================

buildTestDB :: Either String Database
buildTestDB = do
  -- Create users table
  db0 <- createTable "users"
    [ Column "id"    TInt
    , Column "name"  TStr
    , Column "email" TStr
    , Column "age"   TInt
    ] emptyDatabase

  -- Create products table
  db1 <- createTable "products"
    [ Column "id"    TInt
    , Column "name"  TStr
    , Column "price" TDouble
    , Column "stock" TInt
    ] db0

  -- Create orders table
  db2 <- createTable "orders"
    [ Column "id"         TInt
    , Column "user_id"    TInt
    , Column "product_id" TInt
    , Column "quantity"   TInt
    ] db1

  -- Insert users
  db3 <- insertRowFromList "users"
    [("id", VInt 1), ("name", VStr "Alice"),   ("email", VStr "alice@example.com"),   ("age", VInt 30)] db2
  db4 <- insertRowFromList "users"
    [("id", VInt 2), ("name", VStr "Bob"),     ("email", VStr "bob@example.com"),     ("age", VInt 25)] db3
  db5 <- insertRowFromList "users"
    [("id", VInt 3), ("name", VStr "Charlie"), ("email", VStr "charlie@example.com"), ("age", VInt 35)] db4
  db6 <- insertRowFromList "users"
    [("id", VInt 4), ("name", VStr "Diana"),   ("email", VStr "diana@example.com"),   ("age", VInt 28)] db5
  db7 <- insertRowFromList "users"
    [("id", VInt 5), ("name", VStr "Eve"),     ("email", VStr "eve@example.com"),     ("age", VInt 22)] db6

  -- Insert products
  db8 <- insertRowFromList "products"
    [("id", VInt 1), ("name", VStr "Laptop"),     ("price", VDouble 999.99), ("stock", VInt 50)] db7
  db9 <- insertRowFromList "products"
    [("id", VInt 2), ("name", VStr "Mouse"),      ("price", VDouble 29.99),  ("stock", VInt 200)] db8
  db10 <- insertRowFromList "products"
    [("id", VInt 3), ("name", VStr "Keyboard"),   ("price", VDouble 79.99),  ("stock", VInt 150)] db9
  db11 <- insertRowFromList "products"
    [("id", VInt 4), ("name", VStr "Monitor"),    ("price", VDouble 449.99), ("stock", VInt 75)] db10
  db12 <- insertRowFromList "products"
    [("id", VInt 5), ("name", VStr "Headphones"), ("price", VDouble 59.99),  ("stock", VInt 300)] db11

  -- Insert orders
  db13 <- insertRowFromList "orders"
    [("id", VInt 1), ("user_id", VInt 1), ("product_id", VInt 1), ("quantity", VInt 1)] db12
  db14 <- insertRowFromList "orders"
    [("id", VInt 2), ("user_id", VInt 1), ("product_id", VInt 3), ("quantity", VInt 2)] db13
  db15 <- insertRowFromList "orders"
    [("id", VInt 3), ("user_id", VInt 2), ("product_id", VInt 2), ("quantity", VInt 3)] db14
  db16 <- insertRowFromList "orders"
    [("id", VInt 4), ("user_id", VInt 3), ("product_id", VInt 1), ("quantity", VInt 1)] db15
  db17 <- insertRowFromList "orders"
    [("id", VInt 5), ("user_id", VInt 3), ("product_id", VInt 4), ("quantity", VInt 1)] db16
  db18 <- insertRowFromList "orders"
    [("id", VInt 6), ("user_id", VInt 4), ("product_id", VInt 5), ("quantity", VInt 2)] db17
  db19 <- insertRowFromList "orders"
    [("id", VInt 7), ("user_id", VInt 5), ("product_id", VInt 2), ("quantity", VInt 5)] db18
  db20 <- insertRowFromList "orders"
    [("id", VInt 8), ("user_id", VInt 2), ("product_id", VInt 4), ("quantity", VInt 1)] db19

  return db20

-- ========================================================================
-- Main
-- ========================================================================

main :: IO ()
main = do
  putStrLn "========================================"
  putStrLn "  In-Memory Relational Database Test"
  putStrLn "========================================"

  case buildTestDB of
    Left err -> putStrLn $ "Failed to build test DB: " ++ err
    Right db -> do

      -- Query 1: SELECT * FROM users
      runQuery "All Users" "SELECT * FROM users" db

      -- Query 2: SELECT with specific columns
      runQuery "User Names and Ages" "SELECT name, age FROM users" db

      -- Query 3: WHERE with comparison
      runQuery "Users Over 25" "SELECT name, age FROM users WHERE age > 25" db

      -- Query 4: WHERE with AND
      runQuery "Users 25-30" "SELECT name, age FROM users WHERE age >= 25 AND age <= 30" db

      -- Query 5: ORDER BY descending
      runQuery "Users by Age (Desc)" "SELECT name, age FROM users ORDER BY age DESC" db

      -- Query 6: LIMIT
      runQuery "Top 3 Users by Age" "SELECT name, age FROM users ORDER BY age DESC LIMIT 3" db

      -- Query 7: All products
      runQuery "All Products" "SELECT * FROM products" db

      -- Query 8: Products under $100
      runQuery "Products Under $100" "SELECT name, price FROM products WHERE price < 100.0" db

      -- Query 9: COUNT aggregation
      runQuery "Total Users" "SELECT COUNT(id) FROM users" db

      -- Query 10: SUM aggregation
      runQuery "Total Order Quantity" "SELECT SUM(quantity) FROM orders" db

      -- Query 11: JOIN - users with their orders (via AST, since our parser
      -- handles simple SQL; complex JOINs use the AST directly)
      putStrLn "\n=== Users with Orders (JOIN) ==="
      let joinQuery = Query
            { qSelect  = [Col "name", Col "product_id", Col "quantity"]
            , qFrom    = FromJoin "users" "orders" "id" "user_id"
            , qWhere   = NoWhere
            , qOrderBy = OrderBy "name" True
            , qLimit   = NoLimit
            }
      runQueryAST "Users with Orders (JOIN)" joinQuery db

      -- Query 12: WHERE with string comparison
      runQuery "Find Alice" "SELECT * FROM users WHERE name = 'Alice'" db

      -- Query 13: ORDER BY name ascending
      runQuery "Users Alphabetical" "SELECT name, email FROM users ORDER BY name ASC" db

      -- Query 14: Delete + re-query via Engine API
      putStrLn "\n=== Delete Users Under 25, Then List ==="
      case deleteRows "users" (\r -> Map.findWithDefault VNull "age" r < VInt 25) db of
        Left err   -> putStrLn $ "Delete error: " ++ err
        Right db'  ->
          case parseQuery "SELECT name, age FROM users ORDER BY age ASC" of
            Left err -> putStrLn $ "Parse error: " ++ err
            Right q  ->
              case executeQuery q db' of
                Left err  -> putStrLn $ "Exec error: " ++ err
                Right tbl -> putStr (formatTable tbl)

      -- Query 15: Update + re-query via Engine API
      putStrLn "\n=== Give Everyone a 1-Year Age Bump ==="
      case updateRows "users"
             (const True)
             (\r -> case Map.lookup "age" r of
                      Just (VInt a) -> Map.insert "age" (VInt (a + 1)) r
                      _             -> r)
             db of
        Left err   -> putStrLn $ "Update error: " ++ err
        Right db'  ->
          case parseQuery "SELECT name, age FROM users ORDER BY name ASC" of
            Left err -> putStrLn $ "Parse error: " ++ err
            Right q  ->
              case executeQuery q db' of
                Left err  -> putStrLn $ "Exec error: " ++ err
                Right tbl -> putStr (formatTable tbl)

      putStrLn "\n========================================"
      putStrLn "  All tests completed successfully!"
      putStrLn "========================================"
