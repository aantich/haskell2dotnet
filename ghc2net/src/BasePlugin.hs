{-# LANGUAGE ScopedTypeVariables #-}
-- | BasePlugin: Source plugin that converts SOURCE imports to regular imports.
-- Foreign imports are handled separately via tcForeignImportsHook.
module BasePlugin (baseSourcePlugin) where

import GHC.Plugins (Plugin(..), defaultPlugin, CommandLineOption)
import GHC.Driver.Plugins (ParsedResult(..))
import GHC (ModSummary(..), ms_mod_name)
import GHC.Hs
import GHC.Driver.Env.Types (Hsc)
import GHC.Unit.Types (IsBootInterface(..))
import GHC.Unit.Module (moduleNameString)
import GHC.Types.SrcLoc (GenLocated(..), unLoc)
import Language.Haskell.Syntax.ImpExp (ImportDecl(..))

-- | Source plugin: converts all SOURCE imports to regular imports.
baseSourcePlugin :: Plugin
baseSourcePlugin = defaultPlugin
    { parsedResultAction = sanitizeImports
    }

-- | Convert all SOURCE imports to regular imports.
sanitizeImports :: [CommandLineOption] -> ModSummary -> ParsedResult -> Hsc ParsedResult
sanitizeImports _ _modSum result = do
    let HsParsedModule (L loc hsmod) srcFiles = parsedResultModule result
    let hsmod' = hsmod { hsmodImports = map deSourceImport (hsmodImports hsmod) }
    return result { parsedResultModule = HsParsedModule (L loc hsmod') srcFiles }

-- | Convert {-# SOURCE #-} import to regular import
deSourceImport :: LImportDecl GhcPs -> LImportDecl GhcPs
deSourceImport (L loc idecl) = L loc (idecl { ideclSource = NotBoot })
