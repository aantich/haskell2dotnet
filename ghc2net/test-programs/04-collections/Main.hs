module Main where

import Collections.Class
import Collections.Stack (Stack, push, pop, peek)
import Collections.Queue (Queue, enqueue, dequeue, front)
import Collections.SortedSet (SortedSet, ssFromList, ssMinimum, ssMaximum, member, delete, union, intersection, difference)
import Collections.Internal.BST

main :: IO ()
main = do
    putStrLn "=== BST ==="
    let tree = bstFromList [5::Int, 3, 7, 1, 4, 6, 8, 2, 9]
    putStrLn ("Tree: " ++ show tree)
    putStrLn ("In-order: " ++ show (bstToList tree))
    putStrLn ("Depth: " ++ show (bstDepth tree))
    putStrLn ("Min: " ++ show (bstMin tree))
    putStrLn ("Max: " ++ show (bstMax tree))
    putStrLn ("Member 4? " ++ show (bstMember 4 tree))
    putStrLn ("Member 10? " ++ show (bstMember 10 tree))
    putStrLn ("Delete 5: " ++ show (bstToList (bstDelete 5 tree)))

    putStrLn "\n=== Stack ==="
    let s0 = empty :: Stack Int
    let s1 = push 1 (push 2 (push 3 s0))
    putStrLn ("Stack: " ++ show s1)
    putStrLn ("Size: " ++ show (size s1))
    putStrLn ("Peek: " ++ show (peek s1))
    let (top, s2) = pop s1
    putStrLn ("Pop: " ++ show top ++ ", rest: " ++ show s2)
    putStrLn ("Map (*10): " ++ show (cmap (*10) s1))
    putStrLn ("Filter (>1): " ++ show (cfilter (>1) s1))
    putStrLn ("FoldL (+): " ++ show (cfoldl (+) 0 s1))

    putStrLn "\n=== Queue ==="
    let q0 = empty :: Queue String
    let q1 = enqueue "third" (enqueue "second" (enqueue "first" q0))
    putStrLn ("Queue: " ++ show q1)
    putStrLn ("Size: " ++ show (size q1))
    putStrLn ("Front: " ++ show (front q1))
    let (f, q2) = dequeue q1
    putStrLn ("Dequeue: " ++ show f ++ ", rest: " ++ show q2)
    let (f2, q3) = dequeue q2
    putStrLn ("Dequeue: " ++ show f2 ++ ", rest: " ++ show q3)

    putStrLn "\n=== SortedSet ==="
    let setA = ssFromList [3::Int, 1, 4, 1, 5, 9, 2, 6]
    let setB = ssFromList [5, 6, 7, 8, 9, 10]
    putStrLn ("A = " ++ show setA)
    putStrLn ("B = " ++ show setB)
    putStrLn ("A ∪ B = " ++ show (union setA setB))
    putStrLn ("A ∩ B = " ++ show (intersection setA setB))
    putStrLn ("A \\ B = " ++ show (difference setA setB))
    putStrLn ("Min A: " ++ show (ssMinimum setA))
    putStrLn ("Max A: " ++ show (ssMaximum setA))
    putStrLn ("5 ∈ A? " ++ show (member 5 setA))
    putStrLn ("Delete 4: " ++ show (delete 4 setA))

    putStrLn "\n=== Generic Collection Functions ==="
    let nums = fromList [10::Int, 20, 30, 40, 50] :: Stack Int
    putStrLn ("Stack from list: " ++ show nums)
    putStrLn ("Index 2: " ++ show (index nums 2))
    putStrLn ("Head: " ++ show (headC nums))
