{-# LANGUAGE NoImplicitPrelude #-}
module Avalonia.Controls.TextBlock (
    TextBlock, create,
    text,
    Inherits(..)
) where

import DotNet

-- Phantom type for Avalonia.Controls.TextBlock
data TextBlock

instance DotNetClass TextBlock where
    dotnetClassName' _ = "Avalonia.Controls.TextBlock"

-- | Create a new TextBlock
create :: DotNet (Ref TextBlock)
create = new

-- Property name constants
text :: [Char]
text = "Text"
