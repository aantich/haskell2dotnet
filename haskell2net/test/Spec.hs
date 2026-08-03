module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (unless)
import Data.List (find, nub)
import HsNet.Frontend.GHC (compileWithGhc)
import HsNet.Frontend.Types
import System.Directory
  ( doesFileExist
  , getTemporaryDirectory
  , makeAbsolute
  , removePathForcibly
  )
import System.FilePath ((</>), takeDirectory)

main :: IO ()
main = do
  run "single module capture" testSingleModule
  run "two module dependency graph" testTwoModules
  run "unit-qualified module identity" testModuleIdentityCollision
  run "hs-boot cycle" testHsBoot
  run "GHC diagnostics" testDiagnostics
  putStrLn "All Phase 1 frontend tests passed"

run :: String -> IO () -> IO ()
run label test = do
  putStr (label ++ ": ")
  test
  putStrLn "ok"

testSingleModule :: IO ()
testSingleModule = do
  fixture <- makeAbsolute "test/fixtures/single/Single.hs"
  output <- freshOutput "single"
  result <- compileFixture "phase1-single" output [fixture]
  assertTrue "single module compilation failed" (compileSucceeded result)
  assertEqual "single capture count" 1 (length (compiledModules result))
  let capture = requireModule "Single" result
  assertTrue "unit id was not preserved" (moduleUnitId (captureIdentity capture) == "phase1-single")
  assertTrue "TyCon metadata was not captured" (any ((== "Box") . tyConName) (captureTyCons capture))
  assertTrue
    "DataCon metadata was not captured"
    (any (any ((== "Box") . dataConName) . tyConDataCons) (captureTyCons capture))
  assertTrue "PrimOp metadata was not captured" (not (null (capturePrimOps capture)))
  assertFile "single .hi" (output </> "Single.hi")
  assertFile "single capture" (output </> "phase1-single" </> "Single.hsnet")

testTwoModules :: IO ()
testTwoModules = do
  target <- makeAbsolute "test/fixtures/two/Two/Main.hs"
  output <- freshOutput "two"
  result <- compileFixture "phase1-two" output [target]
  assertTrue "two module compilation failed" (compileSucceeded result)
  assertEqual "two module capture count" 2 (length (compiledModules result))
  let mainCapture = requireModule "Two.Main" result
  assertTrue
    "home dependency was not preserved"
    (any ((== "Two.Value") . dependencyModule) (captureDependencies mainCapture))
  assertFile "dependency .hi" (output </> "Two" </> "Value.hi")
  assertFile "root .hi" (output </> "Two" </> "Main.hi")

testModuleIdentityCollision :: IO ()
testModuleIdentityCollision = do
  firstTarget <- makeAbsolute "test/fixtures/collision/first/Shared.hs"
  secondTarget <- makeAbsolute "test/fixtures/collision/second/Shared.hs"
  firstOutput <- freshOutput "collision-first"
  secondOutput <- freshOutput "collision-second"
  first <- compileFixture "collision-first" firstOutput [firstTarget]
  second <- compileFixture "collision-second" secondOutput [secondTarget]
  let firstIdentity = captureIdentity (requireModule "Shared" first)
      secondIdentity = captureIdentity (requireModule "Shared" second)
  assertTrue "same module name should be preserved" (moduleName firstIdentity == moduleName secondIdentity)
  assertTrue "unit ids must disambiguate module identity" (firstIdentity /= secondIdentity)

testHsBoot :: IO ()
testHsBoot = do
  target <- makeAbsolute "test/fixtures/hsboot/Cycle/Main.hs"
  output <- freshOutput "hsboot"
  result <- compileFixture "phase1-hsboot" output [target]
  assertTrue "hs-boot graph compilation failed" (compileSucceeded result)
  assertEqual "hs-boot source capture count" 3 (length (compiledModules result))
  assertTrue
    "SOURCE dependency was not preserved"
    (any dependencyIsSource (captureDependencies (requireModule "Cycle.A" result)))
  assertFile "boot interface" (output </> "Cycle" </> "B.hi-boot")
  assertFile "implementation interface" (output </> "Cycle" </> "B.hi")

testDiagnostics :: IO ()
testDiagnostics = do
  target <- makeAbsolute "test/fixtures/diagnostics/Broken.hs"
  output <- freshOutput "diagnostics"
  attempted <- try (compileFixture "phase1-diagnostics" output [target]) :: IO (Either SomeException CompileResult)
  case attempted of
    Left _ -> pure ()
    Right result -> assertTrue "invalid Haskell was accepted" (not (compileSucceeded result))

compileFixture :: String -> FilePath -> [FilePath] -> IO CompileResult
compileFixture unitId output targets =
  compileWithGhc
    ( (defaultCompileRequest targets)
        { compileOutputDir = output
        , compileIncludePaths = nub (concatMap includeDirectories targets)
        , compileUnitId = Just unitId
        , compileDumpHsNet = True
        , compileForceRecomp = True
        }
    )
  where
    includeDirectories target =
      let directory = takeDirectory target
       in [directory, takeDirectory directory]

freshOutput :: String -> IO FilePath
freshOutput label = do
  temporary <- getTemporaryDirectory
  let output = temporary </> "haskell2net-phase1-tests" </> label
  removePathForcibly output
  pure output

requireModule :: String -> CompileResult -> ModuleCapture
requireModule expected result =
  case find ((== expected) . moduleName . captureIdentity) (compiledModules result) of
    Just capture -> capture
    Nothing -> error ("missing module capture: " ++ expected)

assertFile :: String -> FilePath -> IO ()
assertFile label path = do
  exists <- doesFileExist path
  assertTrue (label ++ " missing at " ++ path) exists

assertTrue :: String -> Bool -> IO ()
assertTrue message condition = unless condition (error message)

assertEqual :: (Eq value, Show value) => String -> value -> value -> IO ()
assertEqual label expected actual =
  assertTrue (label ++ ": expected " ++ show expected ++ ", got " ++ show actual) (expected == actual)
