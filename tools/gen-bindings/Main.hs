{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Haskell binding generator for .NET DLLs.
-- Reads JSON metadata from dotnet-scanner and generates .hs binding modules.
--
-- Usage:
--   stack exec gen-bindings -- --input metadata.json --output-dir bindings/
--   dotnet run --project tools/dotnet-scanner -- Foo.dll | stack exec gen-bindings -- --output-dir bindings/
module Main where

import Data.Aeson hiding (Options)
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Char (toLower, toUpper, isUpper)
import Data.List (intercalate, isPrefixOf, nub)
import Data.Maybe (mapMaybe, isJust, fromMaybe)
import qualified Data.Text as T
import Options.Applicative
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), takeDirectory)
import System.IO (hGetContents, stdin)

-- ============================================================
-- JSON types matching dotnet-scanner output
-- ============================================================

data AssemblyMeta = AssemblyMeta
    { amAssembly :: String
    , amTypes    :: [TypeMeta]
    } deriving (Show)

instance FromJSON AssemblyMeta where
    parseJSON = withObject "AssemblyMeta" $ \v -> AssemblyMeta
        <$> v .: "assembly"
        <*> v .: "types"

data TypeMeta = TypeMeta
    { tmFullName     :: String
    , tmNamespace    :: String
    , tmName         :: String
    , tmBaseType     :: Maybe String
    , tmIsAbstract   :: Bool
    , tmIsSealed     :: Bool
    , tmIsPublic     :: Bool
    , tmConstructors :: [CtorMeta]
    , tmProperties   :: [PropMeta]
    , tmMethods      :: [MethodMeta]
    , tmEvents       :: [EventMeta]
    , tmInterfaces   :: [String]
    , tmHierarchy    :: [String]
    } deriving (Show)

instance FromJSON TypeMeta where
    parseJSON = withObject "TypeMeta" $ \v -> TypeMeta
        <$> v .: "fullName"
        <*> v .: "namespace"
        <*> v .: "name"
        <*> v .:? "baseType"
        <*> v .:? "isAbstract" .!= False
        <*> v .:? "isSealed"  .!= False
        <*> v .:? "isPublic"  .!= True
        <*> v .:? "constructors" .!= []
        <*> v .:? "properties"   .!= []
        <*> v .:? "methods"      .!= []
        <*> v .:? "events"       .!= []
        <*> v .:? "interfaces"   .!= []
        <*> v .:? "hierarchy"    .!= []

data CtorMeta = CtorMeta
    { ctorParams :: [ParamMeta]
    } deriving (Show)

instance FromJSON CtorMeta where
    parseJSON = withObject "CtorMeta" $ \v -> CtorMeta
        <$> v .:? "params" .!= []

data PropMeta = PropMeta
    { propName     :: String
    , propType     :: String
    , propCanRead  :: Bool
    , propCanWrite :: Bool
    } deriving (Show)

instance FromJSON PropMeta where
    parseJSON = withObject "PropMeta" $ \v -> PropMeta
        <$> v .: "name"
        <*> v .: "type"
        <*> v .: "canRead"
        <*> v .: "canWrite"

data MethodMeta = MethodMeta
    { methName       :: String
    , methReturnType :: String
    , methParams     :: [ParamMeta]
    , methIsVirtual  :: Bool
    , methIsStatic   :: Bool
    } deriving (Show)

instance FromJSON MethodMeta where
    parseJSON = withObject "MethodMeta" $ \v -> MethodMeta
        <$> v .: "name"
        <*> v .: "returnType"
        <*> v .:? "params" .!= []
        <*> v .:? "isVirtual" .!= False
        <*> v .:? "isStatic"  .!= False

data EventMeta = EventMeta
    { evtName        :: String
    , evtHandlerType :: String
    } deriving (Show)

instance FromJSON EventMeta where
    parseJSON = withObject "EventMeta" $ \v -> EventMeta
        <$> v .: "name"
        <*> v .:? "handlerType" .!= "System.EventHandler"

data ParamMeta = ParamMeta
    { paramName :: String
    , paramType :: String
    } deriving (Show)

instance FromJSON ParamMeta where
    parseJSON = withObject "ParamMeta" $ \v -> ParamMeta
        <$> v .: "name"
        <*> v .: "type"

-- ============================================================
-- CLI options
-- ============================================================

data Target = TargetDotNet | TargetJS deriving (Show, Eq)

data Options = Options
    { optInput     :: Maybe FilePath  -- Nothing = read from stdin
    , optOutputDir :: FilePath
    , optTarget    :: Target
    } deriving (Show)

optParser :: Parser Options
optParser = Options
    <$> optional (strOption
        ( long "input"
       <> short 'i'
       <> metavar "FILE"
       <> help "Input JSON file (default: stdin)" ))
    <*> strOption
        ( long "output-dir"
       <> short 'o'
       <> metavar "DIR"
       <> value "bindings"
       <> help "Output directory for generated .hs files (default: bindings/)" )
    <*> option (eitherReader parseTarget)
        ( long "target"
       <> short 't'
       <> metavar "TARGET"
       <> value TargetDotNet
       <> help "Target platform: dotnet (default) or js" )

parseTarget :: String -> Either String Target
parseTarget "dotnet" = Right TargetDotNet
parseTarget "js"     = Right TargetJS
parseTarget s        = Left $ "Unknown target: " ++ s ++ " (expected: dotnet or js)"

optInfo :: ParserInfo Options
optInfo = info (optParser <**> helper)
    ( fullDesc
   <> progDesc "Generate Haskell bindings from .NET DLL metadata JSON"
   <> header "gen-bindings — .NET DLL → Haskell binding generator" )

-- ============================================================
-- Main
-- ============================================================

main :: IO ()
main = do
    opts <- execParser optInfo
    jsonBytes <- case optInput opts of
        Just path -> BL.readFile path
        Nothing   -> BL.hGetContents stdin

    let tc = targetToConfig (optTarget opts)

    case eitherDecode jsonBytes of
        Left err -> do
            putStrLn $ "Error parsing JSON: " ++ err
        Right meta -> do
            let types = amTypes meta
            putStrLn $ "Generating bindings for " ++ show (length types) ++ " types from " ++ amAssembly meta
                ++ " (target: " ++ show (optTarget opts) ++ ")"

            -- Generate individual type modules
            mapM_ (generateTypeModule (optOutputDir opts) tc) types

            -- Generate umbrella modules per namespace
            let namespaces = nub $ map tmNamespace types
            mapM_ (generateUmbrellaModule (optOutputDir opts) types) namespaces

            putStrLn "Done."

-- ============================================================
-- Target-specific configuration
-- ============================================================

data TargetConfig = TargetConfig
    { tcImportModule    :: String   -- "DotNet" or "JS"
    , tcClassTypeclass  :: String   -- "DotNetClass" or "JSClass"
    , tcClassNameFn     :: String   -- "dotnetClassName'" or "jsClassName'"
    , tcMonad           :: String   -- "DotNet" or "JS"
    , tcNewFn           :: String   -- "dotnetNew" or "jsNew"
    , tcNewStrFn        :: String   -- "dotnetNewStr" or "jsNewStr"  -- not yet in JS, placeholder
    , tcGetFn           :: String
    , tcSetFn           :: String
    , tcSetStrFn        :: String
    , tcSetIntFn        :: String
    , tcCallFn          :: String
    , tcCallStrFn       :: String
    , tcCallIntFn       :: String
    , tcCallRefFn       :: String
    , tcCallArgsFn      :: String
    , tcGetStrFn        :: String
    , tcGetIntFn        :: String
    , tcGetBoolFn       :: String
    , tcCallStaticFn    :: String
    , tcCallStaticStrFn :: String
    , tcOnFn            :: String
    , tcBindFn          :: String   -- "bindDN" or "bindJS"
    , tcThenFn          :: String   -- "thenDN" or "thenJS"
    , tcReturnFn        :: String   -- "returnDN" or "returnJS"
    } deriving (Show)

dotnetConfig :: TargetConfig
dotnetConfig = TargetConfig
    { tcImportModule    = "DotNet"
    , tcClassTypeclass  = "DotNetClass"
    , tcClassNameFn     = "dotnetClassName'"
    , tcMonad           = "DotNet"
    , tcNewFn           = "dotnetNew"
    , tcNewStrFn        = "dotnetNewStr"
    , tcGetFn           = "dotnetGet"
    , tcSetFn           = "dotnetSet"
    , tcSetStrFn        = "dotnetSetStr"
    , tcSetIntFn        = "dotnetSetInt"
    , tcCallFn          = "dotnetCall"
    , tcCallStrFn       = "dotnetCallStr"
    , tcCallIntFn       = "dotnetCallInt"
    , tcCallRefFn       = "dotnetCallRef"
    , tcCallArgsFn      = "dotnetCallArgs"
    , tcGetStrFn        = "dotnetGetStr"
    , tcGetIntFn        = "dotnetGetInt"
    , tcGetBoolFn       = "dotnetGetBool"
    , tcCallStaticFn    = "dotnetCallStatic"
    , tcCallStaticStrFn = "dotnetCallStaticStr"
    , tcOnFn            = "dotnetOn"
    , tcBindFn          = "bindDN"
    , tcThenFn          = "thenDN"
    , tcReturnFn        = "returnDN"
    }

jsConfig :: TargetConfig
jsConfig = TargetConfig
    { tcImportModule    = "JS"
    , tcClassTypeclass  = "JSClass"
    , tcClassNameFn     = "jsClassName'"
    , tcMonad           = "JS"
    , tcNewFn           = "jsNew"
    , tcNewStrFn        = "jsNew"  -- JS doesn't have separate NewStr yet
    , tcGetFn           = "jsGet"
    , tcSetFn           = "jsSet"
    , tcSetStrFn        = "jsSetStr"
    , tcSetIntFn        = "jsSetInt"
    , tcCallFn          = "jsCall"
    , tcCallStrFn       = "jsCallStr"
    , tcCallIntFn       = "jsCallInt"
    , tcCallRefFn       = "jsCall"  -- JS doesn't have separate CallRef yet
    , tcCallArgsFn      = "jsCall"  -- JS doesn't have separate CallArgs yet
    , tcGetStrFn        = "jsGetStr"
    , tcGetIntFn        = "jsGetInt"
    , tcGetBoolFn       = "jsGetBool"
    , tcCallStaticFn    = "jsCall"  -- JS static calls go through Global
    , tcCallStaticStrFn = "jsCallStr"
    , tcOnFn            = "jsOn"
    , tcBindFn          = "bindJS"
    , tcThenFn          = "thenJS"
    , tcReturnFn        = "returnJS"
    }

targetToConfig :: Target -> TargetConfig
targetToConfig TargetDotNet = dotnetConfig
targetToConfig TargetJS     = jsConfig

-- ============================================================
-- Code generation
-- ============================================================

generateTypeModule :: FilePath -> TargetConfig -> TypeMeta -> IO ()
generateTypeModule outDir tc tm = do
    let moduleName = dotToSlash (tmFullName tm)
        filePath = outDir </> moduleName ++ ".hs"
        code = renderTypeModule tc tm
    createDirectoryIfMissing True (takeDirectory filePath)
    writeFile filePath code
    putStrLn $ "  Generated: " ++ filePath

generateUmbrellaModule :: FilePath -> [TypeMeta] -> String -> IO ()
generateUmbrellaModule outDir allTypes ns = do
    let nsTypes = filter (\t -> tmNamespace t == ns) allTypes
        modulePath = dotToSlash ns
        filePath = outDir </> modulePath ++ ".hs"
        code = renderUmbrellaModule ns nsTypes
    createDirectoryIfMissing True (takeDirectory filePath)
    writeFile filePath code
    putStrLn $ "  Generated umbrella: " ++ filePath

-- | Convert "Avalonia.Controls.Button" → "Avalonia/Controls/Button"
dotToSlash :: String -> String
dotToSlash = map (\c -> if c == '.' then '/' else c)

-- | Convert "Avalonia.Controls.Button" → "Avalonia.Controls.Button" (Haskell module name uses dots)
-- Already correct — Haskell modules use dots.

renderTypeModule :: TargetConfig -> TypeMeta -> String
renderTypeModule tc tm = unlines $
    [ "{-# LANGUAGE NoImplicitPrelude, ScopedTypeVariables #-}"
    , "module " ++ tmFullName tm ++ " ("
    , "    " ++ tmName tm ++ ","
    ]
    ++ (if hasCreate then ["    create,"] else [])
    ++ (if not (null (tmProperties tm)) then ["    -- Properties"] else [])
    ++ map (\p -> "    " ++ lowerFirst (propName p) ++ ",") (tmProperties tm)
    ++ concatMap propAccessorExports (tmProperties tm)
    ++ (if not (null instanceMethods) then ["    -- Methods"] else [])
    ++ map (\m -> "    " ++ lowerFirst (methName m) ++ ",") instanceMethods
    ++ (if not (null (tmEvents tm)) then ["    -- Events"] else [])
    ++ map (\e -> "    " ++ lowerFirst (evtName e) ++ ",") (tmEvents tm)
    -- Close exports
    ++ ["    ) where", ""]
    ++ ["import " ++ tcImportModule tc, ""]
    -- Phantom type
    ++ ["-- | Phantom type for " ++ tmFullName tm]
    ++ ["data " ++ tmName tm, ""]
    -- Class instance (DotNetClass or JSClass)
    ++ ["instance " ++ tcClassTypeclass tc ++ " " ++ tmName tm ++ " where"]
    ++ ["    " ++ tcClassNameFn tc ++ " _ = \"" ++ tmFullName tm ++ "\"", ""]
    -- create function
    ++ (if hasCreate then createFunctionTC tc tm else [])
    -- Constructors with args
    ++ concatMap (ctorFunctionTC tc tm) argCtors
    -- Property name constants
    ++ (if not (null (tmProperties tm)) then ["-- Property name constants"] else [])
    ++ concatMap propConstant (tmProperties tm)
    -- Typed property accessors
    ++ concatMap (propAccessorsTC tc) (tmProperties tm)
    -- Methods
    ++ concatMap (methodWrapperTC tc tm) instanceMethods
    -- Static methods
    ++ concatMap (staticMethodWrapperTC tc tm) staticMethods
    -- Events
    ++ (if not (null (tmEvents tm)) then ["-- Event name constants"] else [])
    ++ concatMap eventConstant (tmEvents tm)
    -- Inheritance
    ++ inheritanceInstances tm
  where
    hasCreate = any (null . ctorParams) (tmConstructors tm) && not (tmIsAbstract tm)
    argCtors = filter (not . null . ctorParams) (tmConstructors tm)
    instanceMethods = filter (not . methIsStatic) (tmMethods tm)
    staticMethods = filter methIsStatic (tmMethods tm)

propAccessorExports :: PropMeta -> [String]
propAccessorExports p =
    (if propCanRead p then ["    get" ++ propName p ++ ","] else [])
    ++ (if propCanWrite p then ["    set" ++ propName p ++ ","] else [])

createFunction :: TypeMeta -> [String]
createFunction = createFunctionTC dotnetConfig

createFunctionTC :: TargetConfig -> TypeMeta -> [String]
createFunctionTC tc _tm =
    [ "create :: " ++ tcMonad tc ++ " (Ref " ++ tmName _tm ++ ")"
    , "create = new"
    , ""
    ]

ctorFunction :: TypeMeta -> CtorMeta -> [String]
ctorFunction = ctorFunctionTC dotnetConfig

ctorFunctionTC :: TargetConfig -> TypeMeta -> CtorMeta -> [String]
ctorFunctionTC tc tm ctor =
    case ctorParams ctor of
        [p] | isStringType (paramType p) ->
            [ "createWith" ++ upperFirst (paramName p) ++ " :: [Char] -> " ++ tcMonad tc ++ " (Ref " ++ tmName tm ++ ")"
            , "createWith" ++ upperFirst (paramName p) ++ " arg = " ++ tcMonad tc ++ " (" ++ tcNewStrFn tc ++ " \"" ++ tmFullName tm ++ "\" arg)"
            , ""
            ]
        _ -> []

propConstant :: PropMeta -> [String]
propConstant p =
    [ lowerFirst (propName p) ++ " :: [Char]"
    , lowerFirst (propName p) ++ " = \"" ++ propName p ++ "\""
    , ""
    ]

propAccessors :: PropMeta -> [String]
propAccessors = propAccessorsTC dotnetConfig

propAccessorsTC :: TargetConfig -> PropMeta -> [String]
propAccessorsTC tc p = getter ++ setter
  where
    mn = tcMonad tc
    getter
        | not (propCanRead p) = []
        | otherwise = case dotnetTypeToHaskell (propType p) of
            ("String", _) ->
                [ "get" ++ propName p ++ " :: Ref t -> " ++ mn ++ " [Char]"
                , "get" ++ propName p ++ " obj = " ++ mn ++ " (" ++ tcGetStrFn tc ++ " obj \"" ++ propName p ++ "\")"
                , ""
                ]
            ("Int", _) ->
                [ "get" ++ propName p ++ " :: Ref t -> " ++ mn ++ " Int"
                , "get" ++ propName p ++ " obj = " ++ mn ++ " (" ++ tcGetIntFn tc ++ " obj \"" ++ propName p ++ "\")"
                , ""
                ]
            ("Bool", _) ->
                [ "get" ++ propName p ++ " :: Ref t -> " ++ mn ++ " Bool"
                , "get" ++ propName p ++ " obj = " ++ mn ++ " (" ++ tcGetBoolFn tc ++ " obj \"" ++ propName p ++ "\")"
                , ""
                ]
            _ ->
                [ "get" ++ propName p ++ " :: Ref t -> " ++ mn ++ " (Ref a)"
                , "get" ++ propName p ++ " obj = " ++ mn ++ " (" ++ tcGetFn tc ++ " obj \"" ++ propName p ++ "\")"
                , ""
                ]
    setter
        | not (propCanWrite p) = []
        | otherwise = case dotnetTypeToHaskell (propType p) of
            ("String", _) ->
                [ "set" ++ propName p ++ " :: Ref t -> [Char] -> " ++ mn ++ " ()"
                , "set" ++ propName p ++ " obj val = " ++ mn ++ " (" ++ tcSetStrFn tc ++ " obj \"" ++ propName p ++ "\" val)"
                , ""
                ]
            ("Int", _) ->
                [ "set" ++ propName p ++ " :: Ref t -> Int -> " ++ mn ++ " ()"
                , "set" ++ propName p ++ " obj val = " ++ mn ++ " (" ++ tcSetIntFn tc ++ " obj \"" ++ propName p ++ "\" val)"
                , ""
                ]
            _ ->
                [ "set" ++ propName p ++ " :: Settable a => Ref t -> a -> " ++ mn ++ " ()"
                , "set" ++ propName p ++ " obj val = (obj . \"" ++ propName p ++ "\") .= val"
                , ""
                ]

methodWrapper :: TypeMeta -> MethodMeta -> [String]
methodWrapper = methodWrapperTC dotnetConfig

methodWrapperTC :: TargetConfig -> TypeMeta -> MethodMeta -> [String]
methodWrapperTC tc tm m =
    let name = lowerFirst (methName m)
        typeName = tmName tm
        params = methParams m
        retType = methReturnType m
        mn = tcMonad tc
        thn = tcThenFn tc
        ret = tcReturnFn tc
    in case (params, retType) of
        ([], "System.Void") ->
            [ name ++ " :: Ref " ++ typeName ++ " -> " ++ mn ++ " ()"
            , name ++ " obj = " ++ mn ++ " (" ++ tcCallFn tc ++ " obj \"" ++ methName m ++ "\") `" ++ thn ++ "` " ++ ret ++ " ()"
            , ""
            ]
        ([], _) | isStringType retType ->
            [ name ++ " :: Ref " ++ typeName ++ " -> " ++ mn ++ " [Char]"
            , name ++ " obj = " ++ mn ++ " (" ++ tcGetStrFn tc ++ " obj \"" ++ methName m ++ "\")"
            , ""
            ]
        ([], _) | isBoolType retType ->
            [ name ++ " :: Ref " ++ typeName ++ " -> " ++ mn ++ " Bool"
            , name ++ " obj = " ++ mn ++ " (" ++ tcGetBoolFn tc ++ " obj \"" ++ methName m ++ "\")"
            , ""
            ]
        ([], _) | isIntType retType ->
            [ name ++ " :: Ref " ++ typeName ++ " -> " ++ mn ++ " Int"
            , name ++ " obj = " ++ mn ++ " (" ++ tcGetIntFn tc ++ " obj \"" ++ methName m ++ "\")"
            , ""
            ]
        ([], _) ->
            [ name ++ " :: Ref " ++ typeName ++ " -> " ++ mn ++ " (Ref a)"
            , name ++ " obj = " ++ mn ++ " (" ++ tcCallFn tc ++ " obj \"" ++ methName m ++ "\")"
            , ""
            ]
        ([p], _) | isStringType (paramType p) && retType == "System.Void" ->
            [ name ++ " :: Ref " ++ typeName ++ " -> [Char] -> " ++ mn ++ " ()"
            , name ++ " obj arg = " ++ mn ++ " (" ++ tcCallStrFn tc ++ " obj \"" ++ methName m ++ "\" arg) `" ++ thn ++ "` " ++ ret ++ " ()"
            , ""
            ]
        ([p], _) | isStringType (paramType p) ->
            [ name ++ " :: Ref " ++ typeName ++ " -> [Char] -> " ++ mn ++ " (Ref a)"
            , name ++ " obj arg = " ++ mn ++ " (" ++ tcCallStrFn tc ++ " obj \"" ++ methName m ++ "\" arg)"
            , ""
            ]
        ([p], _) | isIntType (paramType p) && retType == "System.Void" ->
            [ name ++ " :: Ref " ++ typeName ++ " -> Int -> " ++ mn ++ " ()"
            , name ++ " obj arg = " ++ mn ++ " (" ++ tcCallIntFn tc ++ " obj \"" ++ methName m ++ "\" arg) `" ++ thn ++ "` " ++ ret ++ " ()"
            , ""
            ]
        ([p], _) | isIntType (paramType p) ->
            [ name ++ " :: Ref " ++ typeName ++ " -> Int -> " ++ mn ++ " (Ref a)"
            , name ++ " obj arg = " ++ mn ++ " (" ++ tcCallIntFn tc ++ " obj \"" ++ methName m ++ "\" arg)"
            , ""
            ]
        ([_], "System.Void") ->
            [ name ++ " :: Ref " ++ typeName ++ " -> Ref a -> " ++ mn ++ " ()"
            , name ++ " obj arg = " ++ mn ++ " (" ++ tcCallRefFn tc ++ " obj \"" ++ methName m ++ "\" arg) `" ++ thn ++ "` " ++ ret ++ " ()"
            , ""
            ]
        ([_], _) ->
            [ name ++ " :: Ref " ++ typeName ++ " -> Ref a -> " ++ mn ++ " (Ref b)"
            , name ++ " obj arg = " ++ mn ++ " (" ++ tcCallRefFn tc ++ " obj \"" ++ methName m ++ "\" arg)"
            , ""
            ]
        ([_, _], "System.Void") ->
            [ name ++ " :: Ref " ++ typeName ++ " -> Ref a -> Ref b -> " ++ mn ++ " ()"
            , name ++ " obj a1 a2 = " ++ mn ++ " (" ++ tcCallArgsFn tc ++ " obj \"" ++ methName m ++ "\" a1 a2) `" ++ thn ++ "` " ++ ret ++ " ()"
            , ""
            ]
        ([_, _], _) ->
            [ name ++ " :: Ref " ++ typeName ++ " -> Ref a -> Ref b -> " ++ mn ++ " (Ref c)"
            , name ++ " obj a1 a2 = " ++ mn ++ " (" ++ tcCallArgsFn tc ++ " obj \"" ++ methName m ++ "\" a1 a2)"
            , ""
            ]
        _ -> []

staticMethodWrapper :: TypeMeta -> MethodMeta -> [String]
staticMethodWrapper = staticMethodWrapperTC dotnetConfig

staticMethodWrapperTC :: TargetConfig -> TypeMeta -> MethodMeta -> [String]
staticMethodWrapperTC tc tm m =
    let name = lowerFirst (methName m)
        className = tmFullName tm
        params = methParams m
        retType = methReturnType m
        mn = tcMonad tc
    in case (params, retType) of
        ([], _) ->
            [ name ++ " :: " ++ mn ++ " (Ref a)"
            , name ++ " = " ++ mn ++ " (" ++ tcCallStaticFn tc ++ " \"" ++ className ++ "\" \"" ++ methName m ++ "\")"
            , ""
            ]
        ([p], _) | isStringType (paramType p) ->
            [ name ++ " :: [Char] -> " ++ mn ++ " (Ref a)"
            , name ++ " arg = " ++ mn ++ " (" ++ tcCallStaticStrFn tc ++ " \"" ++ className ++ "\" \"" ++ methName m ++ "\" arg)"
            , ""
            ]
        _ -> []

eventConstant :: EventMeta -> [String]
eventConstant e =
    [ lowerFirst (evtName e) ++ " :: [Char]"
    , lowerFirst (evtName e) ++ " = \"" ++ evtName e ++ "\""
    , ""
    ]

inheritanceInstances :: TypeMeta -> [String]
inheritanceInstances tm =
    case tmHierarchy tm of
        (parent:_) | parent /= "System.Object" ->
            let parentName = lastPart parent
            in [ ""
               , "-- Inheritance"
               , "instance Inherits " ++ tmName tm ++ " " ++ parentName
               ]
        _ -> []
  where
    lastPart s = case reverse (breakOnDot s) of
        (x:_) -> x
        []    -> s
    breakOnDot s = case break (== '.') s of
        (w, [])   -> [w]
        (w, _:rest) -> w : breakOnDot rest

-- ============================================================
-- Umbrella module
-- ============================================================

renderUmbrellaModule :: String -> [TypeMeta] -> String
renderUmbrellaModule ns types = unlines $
    [ "{-# LANGUAGE NoImplicitPrelude #-}"
    , "module " ++ ns ++ " ("
    , "    " ++ intercalate ",\n    " (map (\t -> "module " ++ tmFullName t) types)
    , "    ) where"
    , ""
    ]
    ++ map (\t -> "import " ++ tmFullName t) types

-- ============================================================
-- Type mapping helpers
-- ============================================================

-- | Map .NET type name → (Haskell type category, Haskell type string)
dotnetTypeToHaskell :: String -> (String, String)
dotnetTypeToHaskell t
    | isStringType t  = ("String", "[Char]")
    | isIntType t     = ("Int", "Int")
    | isBoolType t    = ("Bool", "Bool")
    | t == "System.Object" = ("Ref", "Ref a")
    | t == "System.Void"   = ("Void", "()")
    | otherwise       = ("Ref", "Ref a")

isStringType :: String -> Bool
isStringType t = t == "System.String" || t == "string"

isIntType :: String -> Bool
isIntType t = t `elem` ["System.Int32", "System.Int64", "int", "long"]

isBoolType :: String -> Bool
isBoolType t = t == "System.Boolean" || t == "bool"

-- | "Foo" → "foo"
lowerFirst :: String -> String
lowerFirst [] = []
lowerFirst (c:cs) = toLower c : cs

-- | "foo" → "Foo"
upperFirst :: String -> String
upperFirst [] = []
upperFirst (c:cs) = toUpper c : cs
