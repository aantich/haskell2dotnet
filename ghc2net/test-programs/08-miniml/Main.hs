module Main where

import Lang.Parser (parse)
import Lang.Env
import Lang.Eval (eval)
import Lang.Pretty (prettyValue)

-- Run a test: parse, evaluate, display result
runTest :: String -> String -> IO ()
runTest label src =
  case parse src of
    Left err -> putStrLn $ label ++ " ==> PARSE ERROR: " ++ err
    Right expr ->
      case eval builtinEnv expr of
        Left err  -> putStrLn $ label ++ " ==> EVAL ERROR: " ++ err
        Right val -> putStrLn $ label ++ " ==> " ++ prettyValue val

main :: IO ()
main = do
  putStrLn "=== MiniML Interpreter Test Suite ===\n"

  -- 1. Basic arithmetic
  runTest "3 + 4 * 2" "3 + 4 * 2"

  -- 2. Arithmetic with parentheses
  runTest "(3 + 4) * 2" "(3 + 4) * 2"

  -- 3. Negation
  runTest "-(5 + 3)" "-(5 + 3)"

  -- 4. Boolean logic
  runTest "true && (false || true)" "true && (false || true)"

  -- 5. Comparison
  runTest "3 < 5" "3 < 5"

  -- 6. Let binding
  runTest "let x = 10 in x + 5" "let x = 10 in x + 5"

  -- 7. Nested let
  runTest "let x = 3 in let y = 4 in x * y" "let x = 3 in let y = 4 in x * y"

  -- 8. Lambda and application
  runTest "(fun x -> x + 1) 10" "(fun x -> x + 1) 10"

  -- 9. Factorial (recursive let)
  runTest "factorial 5"
    "let rec fact = fun n -> if n == 0 then 1 else n * fact (n - 1) in fact 5"

  -- 10. Fibonacci (recursive let)
  runTest "fibonacci 10"
    "let rec fib = fun n -> if n <= 1 then n else fib (n - 1) + fib (n - 2) in fib 10"

  -- 11. List construction
  runTest "[1,2,3]" "[1, 2, 3]"

  -- 12. Cons and head/tail
  runTest "head (0 :: [1,2,3])" "head (0 :: [1, 2, 3])"

  -- 13. Tail of a list
  runTest "tail [10, 20, 30]" "tail [10, 20, 30]"

  -- 14. List append
  runTest "[1,2] @ [3,4]" "[1, 2] @ [3, 4]"

  -- 15. Tuple and fst/snd
  runTest "fst (10, 20)" "fst (10, 20)"

  -- 16. Snd of tuple
  runTest "snd (10, 20)" "snd (10, 20)"

  -- 17. If-then-else
  runTest "if 3 > 2 then 42 else 0" "if 3 > 2 then 42 else 0"

  -- 18. Higher-order function (apply)
  runTest "apply double 5"
    "let double = fun x -> x * 2 in let apply = fun f -> fun x -> f x in apply double 5"

  -- 19. Closure captures environment
  runTest "closure test"
    "let a = 10 in let f = fun x -> x + a in f 5"

  -- 20. Recursive sum of list
  runTest "sum [1,2,3,4,5]"
    "let rec sumList = fun xs -> if xs == [] then 0 else head xs + sumList (tail xs) in sumList [1, 2, 3, 4, 5]"

  -- 21. Map over list (using recursion)
  runTest "map double [1,2,3]"
    "let double = fun x -> x * 2 in let rec mapL = fun f -> fun xs -> if xs == [] then [] else f (head xs) :: mapL f (tail xs) in mapL double [1, 2, 3]"

  -- 22. Filter (keep positives)
  runTest "filter (>0) [3,-1,4,-2,5]"
    "let rec filterL = fun p -> fun xs -> if xs == [] then [] else if p (head xs) then head xs :: filterL p (tail xs) else filterL p (tail xs) in filterL (fun x -> x > 0) [3, -1, 4, -2, 5]"

  -- 23. String concatenation
  runTest "\"hello\" + \" world\"" "\"hello\" + \" world\""

  -- 24. Modulo operation
  runTest "17 mod 5" "17 mod 5"

  -- 25. Nested if
  runTest "nested if"
    "let x = 15 in if x > 10 then if x > 20 then 3 else 2 else 1"

  -- 26. Pattern matching on integers
  runTest "match 2 with patterns"
    "match 2 with | 0 -> 10 | 1 -> 20 | 2 -> 30 | _ -> 40"

  -- 27. Pattern matching on booleans
  runTest "match true"
    "match true with | true -> 1 | false -> 0"

  -- 28. Tuple pattern matching
  runTest "match (1, 2)"
    "match (1, 2) with | (a, b) -> a + b"

  -- 29. Equality
  runTest "5 == 5" "5 == 5"

  -- 30. Inequality
  runTest "5 != 3" "5 != 3"

  putStrLn "\n=== All tests completed ==="
