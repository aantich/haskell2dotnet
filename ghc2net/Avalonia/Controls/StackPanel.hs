{-# LANGUAGE NoImplicitPrelude #-}
module Avalonia.Controls.StackPanel (
    StackPanel, create,
    Inherits(..)
) where

import DotNet

-- Phantom type for Avalonia.Controls.StackPanel
data StackPanel

instance DotNetClass StackPanel where
    dotnetClassName' _ = "Avalonia.Controls.StackPanel"

-- | Create a new StackPanel
create :: DotNet (Ref StackPanel)
create = new
