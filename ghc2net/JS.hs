{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, MultiParamTypeClasses, ExistentialQuantification, UndecidableInstances, ScopedTypeVariables #-}
module JS (
    -- JS monad
    JS, runJS, bindJS, thenJS, returnJS, liftIO,
    -- JS types and access
    Ref(..), JSClass(..), new,
    Member(..), (.), (.=), (+=), getP, invoke, invokeStr,
    -- Settable
    Settable(..),
    -- JS-specific
    jsGlobal, jsCallback,
    -- IO utilities
    IO, bindIO, thenIO, returnIO, putStrLn, putStr, appendString,
    -- Re-exports from GHC.Types
    Int(..), Char(..), Bool(..)
) where

import GHC.Prim
import GHC.Types (IO(..), Char(..), Int(..), Bool(..))

-- ============================================================
-- JS Monad (newtype over IO — erased at STG level)
-- ============================================================

newtype JS a = JS { unJS :: IO a }

runJS :: JS a -> IO a
runJS (JS io) = io

infixl 1 `bindJS`
bindJS :: JS a -> (a -> JS b) -> JS b
bindJS (JS (IO m)) k = JS (IO (\s ->
    case m s of
        (# s', a #) -> case unJS (k a) of
            IO kb -> kb s'))

infixl 1 `thenJS`
thenJS :: JS a -> JS b -> JS b
thenJS (JS (IO m)) k = JS (IO (\s ->
    case m s of
        (# s', _ #) -> case unJS k of
            IO kb -> kb s'))

returnJS :: a -> JS a
returnJS a = JS (IO (\s -> (# s, a #)))

liftIO :: IO a -> JS a
liftIO io = JS io

-- ============================================================
-- Typed JS reference (phantom type parameter)
-- ============================================================

data Ref t = Ref

-- ============================================================
-- JSClass typeclass — maps phantom type to JS class/constructor name
-- ============================================================

class JSClass t where
    jsClassName' :: Ref t -> [Char]

-- | Create a new JS object of the given type
new :: forall t. JSClass t => JS (Ref t)
new = JS (jsNew (jsClassName' (Ref :: Ref t)))

-- ============================================================
-- Member type — existential wrapping ref + member name
-- ============================================================

data Member = forall t. MkMember (Ref t) [Char]

-- | Member access operator
infixl 9 .
(.) :: Ref t -> [Char] -> Member
(.) ref name = MkMember ref name

-- ============================================================
-- Settable typeclass — polymorphic property setter
-- ============================================================

class Settable a where
    setPropM :: Member -> a -> JS ()

instance Settable [Char] where
    setPropM (MkMember ref name) val = JS (jsSetStr ref name val)

instance Settable Int where
    setPropM (MkMember ref name) val = JS (jsSetInt ref name val)

instance Settable (Ref a) where
    setPropM (MkMember ref name) val = JS (jsSet ref name val)

-- | Property setter operator
infixl 8 .=
{-# INLINE (.=) #-}
(.=) :: Settable a => Member -> a -> JS ()
(.=) member val = setPropM member val

-- ============================================================
-- Event subscription operator
-- ============================================================

infixl 8 +=
(+=) :: Member -> (Ref evt -> JS ()) -> JS ()
(+=) (MkMember ref name) handler = JS (jsOn ref name (\e -> unJS (handler e)))

-- ============================================================
-- Property/method access helpers
-- ============================================================

getP :: Member -> JS (Ref a)
getP (MkMember ref name) = JS (jsGet ref name)

invoke :: Member -> JS (Ref a)
invoke (MkMember ref name) = JS (jsCall ref name)

invokeStr :: Member -> [Char] -> JS (Ref a)
invokeStr (MkMember ref name) arg = JS (jsCallStr ref name arg)

-- ============================================================
-- JS-specific operations
-- ============================================================

-- | Access a global JS object (e.g., "document", "console", "window")
jsGlobal :: [Char] -> JS (Ref a)
jsGlobal name = JS (jsGlobal' name)

-- | Wrap a Haskell function as a JS callback
jsCallback :: (Ref a -> JS ()) -> JS (Ref b)
jsCallback f = JS (jsCallback' (\x -> unJS (f x)))

-- ============================================================
-- IO utilities
-- ============================================================

{-# NOINLINE putStrLn #-}
putStrLn :: [Char] -> IO ()
putStrLn s = IO (\st -> (# st, () #))

{-# NOINLINE putStr #-}
putStr :: [Char] -> IO ()
putStr s = IO (\st -> (# st, () #))

{-# NOINLINE appendString #-}
appendString :: [Char] -> [Char] -> [Char]
appendString xs ys = ys

infixl 1 `bindIO`
bindIO :: IO a -> (a -> IO b) -> IO b
bindIO (IO m) k = IO (\s ->
    case m s of
        (# s', a #) -> case k a of
            IO kb -> kb s')

returnIO :: a -> IO a
returnIO a = IO (\s -> (# s, a #))

infixl 1 `thenIO`
thenIO :: IO a -> IO b -> IO b
thenIO (IO m) k = IO (\s ->
    case m s of
        (# s', _ #) -> case k of
            IO kb -> kb s')

-- ============================================================
-- NOINLINE stubs — engine for knownFunction dispatch
-- ============================================================

{-# NOINLINE jsNew #-}
jsNew :: [Char] -> IO (Ref t)
jsNew _ = IO (\s -> (# s, Ref #))

{-# NOINLINE jsGet #-}
jsGet :: Ref t -> [Char] -> IO (Ref a)
jsGet _ _ = IO (\s -> (# s, Ref #))

{-# NOINLINE jsSet #-}
jsSet :: Ref t -> [Char] -> Ref a -> IO ()
jsSet _ _ _ = IO (\s -> (# s, () #))

{-# NOINLINE jsSetStr #-}
jsSetStr :: Ref t -> [Char] -> [Char] -> IO ()
jsSetStr _ _ _ = IO (\s -> (# s, () #))

{-# NOINLINE jsSetInt #-}
jsSetInt :: Ref t -> [Char] -> Int -> IO ()
jsSetInt _ _ _ = IO (\s -> (# s, () #))

{-# NOINLINE jsCall #-}
jsCall :: Ref t -> [Char] -> IO (Ref a)
jsCall _ _ = IO (\s -> (# s, Ref #))

{-# NOINLINE jsCallStr #-}
jsCallStr :: Ref t -> [Char] -> [Char] -> IO (Ref a)
jsCallStr _ _ _ = IO (\s -> (# s, Ref #))

{-# NOINLINE jsCallInt #-}
jsCallInt :: Ref t -> [Char] -> Int -> IO (Ref a)
jsCallInt _ _ _ = IO (\s -> (# s, Ref #))

{-# NOINLINE jsToString #-}
jsToString :: Ref t -> IO [Char]
jsToString _ = IO (\s -> (# s, [] #))

{-# NOINLINE jsOn #-}
jsOn :: Ref t -> [Char] -> (Ref evt -> IO ()) -> IO ()
jsOn _ _ _ = IO (\s -> (# s, () #))

{-# NOINLINE jsGlobal' #-}
jsGlobal' :: [Char] -> IO (Ref a)
jsGlobal' _ = IO (\s -> (# s, Ref #))

{-# NOINLINE jsCallback' #-}
jsCallback' :: (Ref a -> IO ()) -> IO (Ref b)
jsCallback' _ = IO (\s -> (# s, Ref #))

-- Extended stubs for binding generator
{-# NOINLINE jsGetStr #-}
jsGetStr :: Ref t -> [Char] -> IO [Char]
jsGetStr _ _ = IO (\s -> (# s, [] #))

{-# NOINLINE jsGetInt #-}
jsGetInt :: Ref t -> [Char] -> IO Int
jsGetInt _ _ = IO (\s -> (# s, 0 #))

{-# NOINLINE jsGetBool #-}
jsGetBool :: Ref t -> [Char] -> IO Bool
jsGetBool _ _ = IO (\s -> (# s, False #))
