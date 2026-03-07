module Main where

import CSV.Types
import CSV.Parser
import CSV.Query.Operations

employeesCsv :: String
employeesCsv = unlines
    [ "name,department,salary,city"
    , "Alice,Engineering,95000,NYC"
    , "Bob,Marketing,72000,LA"
    , "Charlie,Engineering,110000,NYC"
    , "Diana,Marketing,68000,Chicago"
    , "Eve,Engineering,105000,LA"
    , "Frank,HR,65000,NYC"
    , "Grace,HR,70000,Chicago"
    , "Hank,Engineering,98000,Chicago"
    ]

departmentsCsv :: String
departmentsCsv = unlines
    [ "dept_name,floor,budget"
    , "Engineering,3,500000"
    , "Marketing,2,200000"
    , "HR,1,150000"
    ]

main :: IO ()
main = do
    putStrLn "=== CSV Parser ==="
    case parseCsv employeesCsv of
        Left err -> putStrLn ("Parse error: " ++ show err)
        Right table -> do
            putStrLn "Employees:"
            print table

            putStrLn "\n=== SELECT name, salary ==="
            case select ["name", "salary"] table of
                Left err -> putStrLn (show err)
                Right t  -> print t

            putStrLn "\n=== WHERE department = Engineering ==="
            case filterRows (Equals "department" "Engineering") table of
                Left err -> putStrLn (show err)
                Right t  -> print t

            putStrLn "\n=== WHERE salary > 90000 (lexicographic) ==="
            case filterRows (GreaterThan "salary" "90000") table of
                Left err -> putStrLn (show err)
                Right t  -> print t

            putStrLn "\n=== ORDER BY salary DESC ==="
            case sortBy' "salary" False table of
                Left err -> putStrLn (show err)
                Right t  -> print t

            putStrLn "\n=== GROUP BY department (count, avg salary) ==="
            case groupBy' "department" table of
                Left err -> putStrLn (show err)
                Right groups -> mapM_ (\(key, rows) -> do
                    cnt <- either (const $ return "?") return (aggregate Count "name" (tableHeader table) rows)
                    avg <- either (const $ return "?") return (aggregate Avg "salary" (tableHeader table) rows)
                    putStrLn (key ++ ": count=" ++ cnt ++ ", avg_salary=" ++ avg)
                    ) groups

            putStrLn "\n=== DISTINCT cities ==="
            case select ["city"] table of
                Left err -> putStrLn (show err)
                Right t  -> print (distinct t)

            putStrLn "\n=== LIMIT 3 ==="
            print (CSV.Query.Operations.limit 3 table)

    putStrLn "\n=== JOIN ==="
    case (parseCsv employeesCsv, parseCsv departmentsCsv) of
        (Right emp, Right dept) ->
            case CSV.Query.Operations.join "department" "dept_name" emp dept of
                Left err -> putStrLn (show err)
                Right t  -> print (CSV.Query.Operations.limit 4 t)
        _ -> putStrLn "Parse error"

    putStrLn "\n=== Roundtrip (parse -> render -> parse) ==="
    case parseCsv employeesCsv of
        Right table -> do
            let rendered = renderCsv table
            case parseCsv rendered of
                Right table2 ->
                    if tableRows table == tableRows table2
                    then putStrLn "Roundtrip OK: tables match"
                    else putStrLn "Roundtrip FAILED: tables differ"
                Left err -> putStrLn ("Re-parse failed: " ++ show err)
        Left err -> putStrLn (show err)
