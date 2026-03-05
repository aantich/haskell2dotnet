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
        <*> v .: "isAbstract"
        <*> v .: "isSealed"
        <*> v .: "isPublic"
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

data Options = Options
    { optInput     :: Maybe FilePath  -- Nothing = read from stdin
    , optOutputDir :: FilePath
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

    case eitherDecode jsonBytes of
        Left err -> do
            putStrLn $ "Error parsing JSON: " ++ err
        Right meta -> do
            let types = amTypes meta
            putStrLn $ "Generating bindings for " ++ show (length types) ++ " types from " ++ amAssembly meta

            -- Generate individual type modules
            mapM_ (generateTypeModule (optOutputDir opts)) types

            -- Generate umbrella modules per namespace
            let namespaces = nub $ map tmNamespace types
            mapM_ (generateUmbrellaModule (optOutputDir opts) types) namespaces

            putStrLn "Done."

-- ============================================================
-- Code generation
-- ============================================================

generateTypeModule :: FilePath -> TypeMeta -> IO ()
generateTypeModule outDir tm = do
    let moduleName = dotToSlash (tmFullName tm)
        filePath = outDir </> moduleName ++ ".hs"
        code = renderTypeModule tm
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

renderTypeModule :: TypeMeta -> String
renderTypeModule tm = unlines $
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
    -- Close exports (remove trailing comma by using proper list)
    ++ ["    ) where", ""]
    ++ ["import DotNet", ""]
    -- Phantom type
    ++ ["-- | Phantom type for " ++ tmFullName tm]
    ++ ["data " ++ tmName tm, ""]
    -- DotNetClass instance
    ++ ["instance DotNetClass " ++ tmName tm ++ " where"]
    ++ ["    dotnetClassName' _ = \"" ++ tmFullName tm ++ "\"", ""]
    -- create function
    ++ (if hasCreate then createFunction tm else [])
    -- Constructors with args
    ++ concatMap (ctorFunction tm) argCtors
    -- Property name constants
    ++ (if not (null (tmProperties tm)) then ["-- Property name constants"] else [])
    ++ concatMap propConstant (tmProperties tm)
    -- Typed property accessors
    ++ concatMap propAccessors (tmProperties tm)
    -- Methods
    ++ concatMap (methodWrapper tm) instanceMethods
    -- Static methods
    ++ concatMap (staticMethodWrapper tm) staticMethods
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
createFunction _tm =
    [ "create :: DotNet (Ref " ++ tmName _tm ++ ")"
    , "create = new"
    , ""
    ]

ctorFunction :: TypeMeta -> CtorMeta -> [String]
ctorFunction tm ctor =
    case ctorParams ctor of
        [p] | isStringType (paramType p) ->
            [ "createWith" ++ upperFirst (paramName p) ++ " :: [Char] -> DotNet (Ref " ++ tmName tm ++ ")"
            , "createWith" ++ upperFirst (paramName p) ++ " arg = DotNet (dotnetNewStr \"" ++ tmFullName tm ++ "\" arg)"
            , ""
            ]
        _ -> [] -- More complex constructors deferred

propConstant :: PropMeta -> [String]
propConstant p =
    [ lowerFirst (propName p) ++ " :: [Char]"
    , lowerFirst (propName p) ++ " = \"" ++ propName p ++ "\""
    , ""
    ]

propAccessors :: PropMeta -> [String]
propAccessors p = getter ++ setter
  where
    getter
        | not (propCanRead p) = []
        | otherwise = case dotnetTypeToHaskell (propType p) of
            ("String", _) ->
                [ "get" ++ propName p ++ " :: Ref t -> DotNet [Char]"
                , "get" ++ propName p ++ " obj = DotNet (dotnetGetStr obj \"" ++ propName p ++ "\")"
                , ""
                ]
            ("Int", _) ->
                [ "get" ++ propName p ++ " :: Ref t -> DotNet Int"
                , "get" ++ propName p ++ " obj = DotNet (dotnetGetInt obj \"" ++ propName p ++ "\")"
                , ""
                ]
            ("Bool", _) ->
                [ "get" ++ propName p ++ " :: Ref t -> DotNet Bool"
                , "get" ++ propName p ++ " obj = DotNet (dotnetGetBool obj \"" ++ propName p ++ "\")"
                , ""
                ]
            _ ->
                [ "get" ++ propName p ++ " :: Ref t -> DotNet (Ref a)"
                , "get" ++ propName p ++ " obj = DotNet (dotnetGet obj \"" ++ propName p ++ "\")"
                , ""
                ]
    setter
        | not (propCanWrite p) = []
        | otherwise = case dotnetTypeToHaskell (propType p) of
            ("String", _) ->
                [ "set" ++ propName p ++ " :: Ref t -> [Char] -> DotNet ()"
                , "set" ++ propName p ++ " obj val = DotNet (dotnetSetStr obj \"" ++ propName p ++ "\" val)"
                , ""
                ]
            ("Int", _) ->
                [ "set" ++ propName p ++ " :: Ref t -> Int -> DotNet ()"
                , "set" ++ propName p ++ " obj val = DotNet (dotnetSetInt obj \"" ++ propName p ++ "\" val)"
                , ""
                ]
            _ ->
                [ "set" ++ propName p ++ " :: Settable a => Ref t -> a -> DotNet ()"
                , "set" ++ propName p ++ " obj val = (obj . \"" ++ propName p ++ "\") .= val"
                , ""
                ]

methodWrapper :: TypeMeta -> MethodMeta -> [String]
methodWrapper tm m =
    let name = lowerFirst (methName m)
        typeName = tmName tm
        params = methParams m
        retType = methReturnType m
    in case (params, retType) of
        -- 0-arg void method
        ([], "System.Void") ->
            [ name ++ " :: Ref " ++ typeName ++ " -> DotNet ()"
            , name ++ " obj = DotNet (dotnetCall obj \"" ++ methName m ++ "\") `thenDN` returnDN ()"
            , ""
            ]
        -- 0-arg returning value
        ([], _) | isStringType retType ->
            [ name ++ " :: Ref " ++ typeName ++ " -> DotNet [Char]"
            , name ++ " obj = DotNet (dotnetGetStr obj \"" ++ methName m ++ "\")"
            , ""
            ]
        ([], _) | isBoolType retType ->
            [ name ++ " :: Ref " ++ typeName ++ " -> DotNet Bool"
            , name ++ " obj = DotNet (dotnetGetBool obj \"" ++ methName m ++ "\")"
            , ""
            ]
        ([], _) | isIntType retType ->
            [ name ++ " :: Ref " ++ typeName ++ " -> DotNet Int"
            , name ++ " obj = DotNet (dotnetGetInt obj \"" ++ methName m ++ "\")"
            , ""
            ]
        ([], _) ->
            [ name ++ " :: Ref " ++ typeName ++ " -> DotNet (Ref a)"
            , name ++ " obj = DotNet (dotnetCall obj \"" ++ methName m ++ "\")"
            , ""
            ]
        -- 1-arg string method
        ([p], _) | isStringType (paramType p) && retType == "System.Void" ->
            [ name ++ " :: Ref " ++ typeName ++ " -> [Char] -> DotNet ()"
            , name ++ " obj arg = DotNet (dotnetCallStr obj \"" ++ methName m ++ "\" arg) `thenDN` returnDN ()"
            , ""
            ]
        ([p], _) | isStringType (paramType p) ->
            [ name ++ " :: Ref " ++ typeName ++ " -> [Char] -> DotNet (Ref a)"
            , name ++ " obj arg = DotNet (dotnetCallStr obj \"" ++ methName m ++ "\" arg)"
            , ""
            ]
        -- 1-arg int method
        ([p], _) | isIntType (paramType p) && retType == "System.Void" ->
            [ name ++ " :: Ref " ++ typeName ++ " -> Int -> DotNet ()"
            , name ++ " obj arg = DotNet (dotnetCallInt obj \"" ++ methName m ++ "\" arg) `thenDN` returnDN ()"
            , ""
            ]
        ([p], _) | isIntType (paramType p) ->
            [ name ++ " :: Ref " ++ typeName ++ " -> Int -> DotNet (Ref a)"
            , name ++ " obj arg = DotNet (dotnetCallInt obj \"" ++ methName m ++ "\" arg)"
            , ""
            ]
        -- 1-arg Ref method
        ([_], "System.Void") ->
            [ name ++ " :: Ref " ++ typeName ++ " -> Ref a -> DotNet ()"
            , name ++ " obj arg = DotNet (dotnetCallRef obj \"" ++ methName m ++ "\" arg) `thenDN` returnDN ()"
            , ""
            ]
        ([_], _) ->
            [ name ++ " :: Ref " ++ typeName ++ " -> Ref a -> DotNet (Ref b)"
            , name ++ " obj arg = DotNet (dotnetCallRef obj \"" ++ methName m ++ "\" arg)"
            , ""
            ]
        -- 2-arg Ref method
        ([_, _], "System.Void") ->
            [ name ++ " :: Ref " ++ typeName ++ " -> Ref a -> Ref b -> DotNet ()"
            , name ++ " obj a1 a2 = DotNet (dotnetCallArgs obj \"" ++ methName m ++ "\" a1 a2) `thenDN` returnDN ()"
            , ""
            ]
        ([_, _], _) ->
            [ name ++ " :: Ref " ++ typeName ++ " -> Ref a -> Ref b -> DotNet (Ref c)"
            , name ++ " obj a1 a2 = DotNet (dotnetCallArgs obj \"" ++ methName m ++ "\" a1 a2)"
            , ""
            ]
        -- 3+ args: skip for now
        _ -> []

staticMethodWrapper :: TypeMeta -> MethodMeta -> [String]
staticMethodWrapper tm m =
    let name = lowerFirst (methName m)
        className = tmFullName tm
        params = methParams m
        retType = methReturnType m
    in case (params, retType) of
        -- 0-arg static
        ([], _) ->
            [ name ++ " :: DotNet (Ref a)"
            , name ++ " = DotNet (dotnetCallStatic \"" ++ className ++ "\" \"" ++ methName m ++ "\")"
            , ""
            ]
        -- 1-arg string static
        ([p], _) | isStringType (paramType p) ->
            [ name ++ " :: [Char] -> DotNet (Ref a)"
            , name ++ " arg = DotNet (dotnetCallStaticStr \"" ++ className ++ "\" \"" ++ methName m ++ "\" arg)"
            , ""
            ]
        _ -> [] -- More complex statics deferred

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
