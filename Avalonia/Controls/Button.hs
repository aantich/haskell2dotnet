{-# LANGUAGE NoImplicitPrelude #-}
module Avalonia.Controls.Button (
    Button, create,
    content, click,
    Inherits(..)
) where

import DotNet

-- Phantom type for Avalonia.Controls.Button
data Button

instance DotNetClass Button where
    dotnetClassName' _ = "Avalonia.Controls.Button"

-- | Create a new Button
create :: DotNet (Ref Button)
create = new

-- Property name constants
content :: [Char]
content = "Content"

-- Event name constants
click :: [Char]
click = "Click"
