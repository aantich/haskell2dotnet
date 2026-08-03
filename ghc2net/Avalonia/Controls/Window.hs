{-# LANGUAGE NoImplicitPrelude #-}
module Avalonia.Controls.Window (
    Window, ExtWindow, create, createExt,
    title, width, height, content,
    onOpened, onClosing,
    Inherits(..)
) where

import DotNet

-- Phantom type for Avalonia.Controls.Window
data Window

instance DotNetClass Window where
    dotnetClassName' _ = "Avalonia.Controls.Window"

-- | Create a new Window
create :: DotNet (Ref Window)
create = new

-- Extensible variant (with overridable virtual methods)
data ExtWindow

instance DotNetClass ExtWindow where
    dotnetClassName' _ = "SuperstringSolutions.HSNet.STG.HaskellWindow"

instance Inherits ExtWindow Window

-- | Create an extensible Window
createExt :: DotNet (Ref ExtWindow)
createExt = new

-- Property name constants
title   :: [Char]
title   = "Title"
width   :: [Char]
width   = "Width"
height  :: [Char]
height  = "Height"
content :: [Char]
content = "Content"

-- Override setters for extensible window
onOpened :: Ref ExtWindow -> (Ref ExtWindow -> Ref a -> DotNet ()) -> DotNet ()
onOpened win handler = setOverride win "Override_OnOpened" handler

onClosing :: Ref ExtWindow -> (Ref ExtWindow -> Ref a -> DotNet ()) -> DotNet ()
onClosing win handler = setOverride win "Override_OnClosing" handler
