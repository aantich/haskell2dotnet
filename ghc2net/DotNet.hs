{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, MultiParamTypeClasses, ExistentialQuantification, UndecidableInstances, ScopedTypeVariables #-}
module DotNet (
    -- DotNet monad
    DotNet, runDotNet, bindDN, thenDN, returnDN, liftIO,
    -- .NET types and access
    Ref(..), DotNetClass(..), new,
    Member(..), (.), (.=), (+=), getP, invoke, invokeStr,
    -- Settable
    Settable(..),
    -- Inheritance
    Inherits(..), upcast,
    -- IO utilities
    IO, bindIO, thenIO, returnIO, putStrLn, putStr, appendString,
    -- Helper combinators
    addChild, runAvalonia, runApp, setOverride, callBase,
    -- Re-exports from GHC.Types
    Int(..), Char(..), Bool(..)
) where

import GHC.Prim
import GHC.Types (IO(..), Char(..), Int(..), Bool(..))

-- ============================================================
-- DotNet Monad (newtype over IO — erased at STG level)
-- ============================================================

newtype DotNet a = DotNet { unDotNet :: IO a }

runDotNet :: DotNet a -> IO a
runDotNet (DotNet io) = io

infixl 1 `bindDN`
bindDN :: DotNet a -> (a -> DotNet b) -> DotNet b
bindDN (DotNet (IO m)) k = DotNet (IO (\s ->
    case m s of
        (# s', a #) -> case unDotNet (k a) of
            IO kb -> kb s'))

infixl 1 `thenDN`
thenDN :: DotNet a -> DotNet b -> DotNet b
thenDN (DotNet (IO m)) k = DotNet (IO (\s ->
    case m s of
        (# s', _ #) -> case unDotNet k of
            IO kb -> kb s'))

returnDN :: a -> DotNet a
returnDN a = DotNet (IO (\s -> (# s, a #)))

liftIO :: IO a -> DotNet a
liftIO io = DotNet io

-- ============================================================
-- Typed .NET reference (phantom type parameter)
-- ============================================================

data Ref t = Ref

-- ============================================================
-- DotNetClass typeclass — maps phantom type to .NET class name
-- ============================================================

class DotNetClass t where
    dotnetClassName' :: Ref t -> [Char]

-- | Create a new .NET object of the given type
new :: forall t. DotNetClass t => DotNet (Ref t)
new = DotNet (dotnetNew (dotnetClassName' (Ref :: Ref t)))

-- ============================================================
-- Member type — existential wrapping ref + member name
-- ============================================================

data Member = forall t. MkMember (Ref t) [Char]

-- | Member access operator (replaces Prelude's (.) since NoImplicitPrelude)
infixl 9 .
(.) :: Ref t -> [Char] -> Member
(.) ref name = MkMember ref name

-- ============================================================
-- Settable typeclass — polymorphic property setter
-- ============================================================

class Settable a where
    setPropM :: Member -> a -> DotNet ()

instance Settable [Char] where
    setPropM (MkMember ref name) val = DotNet (dotnetSetStr ref name val)

instance Settable Int where
    setPropM (MkMember ref name) val = DotNet (dotnetSetInt ref name val)

instance Settable (Ref a) where
    setPropM (MkMember ref name) val = DotNet (dotnetSet ref name val)

-- | Property setter operator
infixl 8 .=
{-# INLINE (.=) #-}
(.=) :: Settable a => Member -> a -> DotNet ()
(.=) member val = setPropM member val

-- ============================================================
-- Event subscription operator
-- ============================================================

-- | Event subscription: btn . "Click" += handler
infixl 8 +=
(+=) :: Member -> (Ref evt -> DotNet ()) -> DotNet ()
(+=) (MkMember ref name) handler = DotNet (dotnetOn ref name (\e -> unDotNet (handler e)))

-- ============================================================
-- Property/method access helpers
-- ============================================================

-- | Get a property value
getP :: Member -> DotNet (Ref a)
getP (MkMember ref name) = DotNet (dotnetGet ref name)

-- | Call a 0-arg method
invoke :: Member -> DotNet (Ref a)
invoke (MkMember ref name) = DotNet (dotnetCall ref name)

-- | Call a method with one string argument
invokeStr :: Member -> [Char] -> DotNet (Ref a)
invokeStr (MkMember ref name) arg = DotNet (dotnetCallStr ref name arg)

-- ============================================================
-- Inheritance
-- ============================================================

class Inherits sub super where
    upcast :: Ref sub -> Ref super
    upcast Ref = Ref

-- ============================================================
-- Convenience wrappers (lift existing stubs into DotNet monad)
-- ============================================================

-- | Add a child control to a container
addChild :: Ref t -> Ref a -> DotNet ()
addChild parent child = DotNet (dotnetAddChild parent child)

-- | Run Avalonia app with callback
runAvalonia :: (Ref t -> DotNet ()) -> DotNet ()
runAvalonia callback = DotNet (dotnetRunAvalonia (\app -> unDotNet (callback app)))

-- | Run the Avalonia main loop with a window
runApp :: Ref t -> Ref a -> DotNet ()
runApp app win = DotNet (dotnetRunApp app win)

-- | Set a virtual method override on a proxy object
setOverride :: Ref t -> [Char] -> (Ref t -> Ref a -> DotNet ()) -> DotNet ()
setOverride obj fieldName handler = DotNet (dotnetSetOverride obj fieldName handler)

-- | Call the base implementation of a virtual method on a proxy
callBase :: Ref t -> [Char] -> DotNet ()
callBase obj methodName = DotNet (dotnetCallBase obj methodName)

-- ============================================================
-- IO utilities (moved from Example.hs)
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
-- All bodies are dead code; the compiler replaces calls.
-- ============================================================

{-# NOINLINE dotnetNew #-}
dotnetNew :: [Char] -> IO (Ref t)
dotnetNew _ = IO (\s -> (# s, Ref #))

{-# NOINLINE dotnetGet #-}
dotnetGet :: Ref t -> [Char] -> IO (Ref a)
dotnetGet _ _ = IO (\s -> (# s, Ref #))

{-# NOINLINE dotnetSet #-}
dotnetSet :: Ref t -> [Char] -> Ref a -> IO ()
dotnetSet _ _ _ = IO (\s -> (# s, () #))

{-# NOINLINE dotnetSetStr #-}
dotnetSetStr :: Ref t -> [Char] -> [Char] -> IO ()
dotnetSetStr _ _ _ = IO (\s -> (# s, () #))

{-# NOINLINE dotnetCall #-}
dotnetCall :: Ref t -> [Char] -> IO (Ref a)
dotnetCall _ _ = IO (\s -> (# s, Ref #))

{-# NOINLINE dotnetCallStr #-}
dotnetCallStr :: Ref t -> [Char] -> [Char] -> IO (Ref a)
dotnetCallStr _ _ _ = IO (\s -> (# s, Ref #))

{-# NOINLINE dotnetToString #-}
dotnetToString :: Ref t -> IO [Char]
dotnetToString _ = IO (\s -> (# s, [] #))

{-# NOINLINE dotnetOn #-}
dotnetOn :: Ref t -> [Char] -> (Ref evt -> IO ()) -> IO ()
dotnetOn _ _ _ = IO (\s -> (# s, () #))

{-# NOINLINE dotnetSetInt #-}
dotnetSetInt :: Ref t -> [Char] -> Int -> IO ()
dotnetSetInt _ _ _ = IO (\s -> (# s, () #))

{-# NOINLINE dotnetAddChild #-}
dotnetAddChild :: Ref t -> Ref a -> IO ()
dotnetAddChild _ _ = IO (\s -> (# s, () #))

{-# NOINLINE dotnetRunAvalonia #-}
dotnetRunAvalonia :: (Ref t -> IO ()) -> IO ()
dotnetRunAvalonia _ = IO (\s -> (# s, () #))

{-# NOINLINE dotnetRunApp #-}
dotnetRunApp :: Ref t -> Ref a -> IO ()
dotnetRunApp _ _ = IO (\s -> (# s, () #))

-- New V2 stubs for class extension

{-# NOINLINE dotnetSetOverride #-}
dotnetSetOverride :: Ref t -> [Char] -> (Ref t -> Ref a -> DotNet ()) -> IO ()
dotnetSetOverride _ _ _ = IO (\s -> (# s, () #))

{-# NOINLINE dotnetCallBase #-}
dotnetCallBase :: Ref t -> [Char] -> IO ()
dotnetCallBase _ _ = IO (\s -> (# s, () #))

-- Binding generator stubs — multi-arg calls, typed getters, static calls

{-# NOINLINE dotnetCallRef #-}
dotnetCallRef :: Ref t -> [Char] -> Ref a -> IO (Ref b)
dotnetCallRef _ _ _ = IO (\s -> (# s, Ref #))

{-# NOINLINE dotnetCallInt #-}
dotnetCallInt :: Ref t -> [Char] -> Int -> IO (Ref a)
dotnetCallInt _ _ _ = IO (\s -> (# s, Ref #))

{-# NOINLINE dotnetCallArgs #-}
dotnetCallArgs :: Ref t -> [Char] -> Ref a -> Ref b -> IO (Ref c)
dotnetCallArgs _ _ _ _ = IO (\s -> (# s, Ref #))

{-# NOINLINE dotnetGetStr #-}
dotnetGetStr :: Ref t -> [Char] -> IO [Char]
dotnetGetStr _ _ = IO (\s -> (# s, [] #))

{-# NOINLINE dotnetGetInt #-}
dotnetGetInt :: Ref t -> [Char] -> IO Int
dotnetGetInt _ _ = IO (\s -> (# s, 0 #))

{-# NOINLINE dotnetGetBool #-}
dotnetGetBool :: Ref t -> [Char] -> IO Bool
dotnetGetBool _ _ = IO (\s -> (# s, False #))

{-# NOINLINE dotnetNewStr #-}
dotnetNewStr :: [Char] -> [Char] -> IO (Ref t)
dotnetNewStr _ _ = IO (\s -> (# s, Ref #))

{-# NOINLINE dotnetCallStatic #-}
dotnetCallStatic :: [Char] -> [Char] -> IO (Ref a)
dotnetCallStatic _ _ = IO (\s -> (# s, Ref #))

{-# NOINLINE dotnetCallStaticStr #-}
dotnetCallStaticStr :: [Char] -> [Char] -> [Char] -> IO (Ref a)
dotnetCallStaticStr _ _ _ = IO (\s -> (# s, Ref #))
