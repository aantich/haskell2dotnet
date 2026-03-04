{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
module DotNet where

import GHC.Prim
import GHC.Types (IO(..), Char, Int(..))

-- Typed reference to a .NET object (phantom type parameter)
-- At runtime: DOTNET_REF CLOSURE wrapping a .NET object
data Ref t = Ref

-- Object construction: dotnetNew "System.Text.StringBuilder" → IO (Ref t)
{-# NOINLINE dotnetNew #-}
dotnetNew :: [Char] -> IO (Ref t)
dotnetNew _ = IO (\s -> (# s, Ref #))

-- Get property: dotnetGet obj "Text" → IO (Ref a)
{-# NOINLINE dotnetGet #-}
dotnetGet :: Ref t -> [Char] -> IO (Ref a)
dotnetGet _ _ = IO (\s -> (# s, Ref #))

-- Set property from .NET ref: dotnetSet obj "Prop" value → IO ()
{-# NOINLINE dotnetSet #-}
dotnetSet :: Ref t -> [Char] -> Ref a -> IO ()
dotnetSet _ _ _ = IO (\s -> (# s, () #))

-- Set property from Haskell string: dotnetSetStr obj "Text" "hello" → IO ()
{-# NOINLINE dotnetSetStr #-}
dotnetSetStr :: Ref t -> [Char] -> [Char] -> IO ()
dotnetSetStr _ _ _ = IO (\s -> (# s, () #))

-- Call 0-arg instance method: dotnetCall obj "MethodName" → IO (Ref a)
{-# NOINLINE dotnetCall #-}
dotnetCall :: Ref t -> [Char] -> IO (Ref a)
dotnetCall _ _ = IO (\s -> (# s, Ref #))

-- Call instance method with one string arg: dotnetCallStr obj "Append" "hello" → IO (Ref a)
{-# NOINLINE dotnetCallStr #-}
dotnetCallStr :: Ref t -> [Char] -> [Char] -> IO (Ref a)
dotnetCallStr _ _ _ = IO (\s -> (# s, Ref #))

-- Get string representation (.ToString()): dotnetToString obj → IO [Char]
{-# NOINLINE dotnetToString #-}
dotnetToString :: Ref t -> IO [Char]
dotnetToString _ = IO (\s -> (# s, [] #))

-- Subscribe to event: dotnetOn obj "Click" handler → IO ()
{-# NOINLINE dotnetOn #-}
dotnetOn :: Ref t -> [Char] -> (Ref evt -> IO ()) -> IO ()
dotnetOn _ _ _ = IO (\s -> (# s, () #))

-- Set property from integer value: dotnetSetInt obj "Width" 800 → IO ()
{-# NOINLINE dotnetSetInt #-}
dotnetSetInt :: Ref t -> [Char] -> Int -> IO ()
dotnetSetInt _ _ _ = IO (\s -> (# s, () #))

-- Add a child control to a container: dotnetAddChild panel button → IO ()
{-# NOINLINE dotnetAddChild #-}
dotnetAddChild :: Ref t -> Ref a -> IO ()
dotnetAddChild _ _ = IO (\s -> (# s, () #))

-- Run Avalonia app with a callback that receives the Application instance
{-# NOINLINE dotnetRunAvalonia #-}
dotnetRunAvalonia :: (Ref t -> IO ()) -> IO ()
dotnetRunAvalonia _ = IO (\s -> (# s, () #))

-- Run the Avalonia application main loop: dotnetRunApp app window → IO ()
{-# NOINLINE dotnetRunApp #-}
dotnetRunApp :: Ref t -> Ref a -> IO ()
dotnetRunApp _ _ = IO (\s -> (# s, () #))
