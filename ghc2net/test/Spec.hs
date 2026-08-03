module Main where

import CSharpGen (lit2CSharp, lit2CSharpRaw)
import GHC.Types.Literal (Literal(..), LitNumType(..))
import LiteralEscapes
    ( csharpCharLiteral
    , escapeCSharpString
    , escapeJSChar
    )
import qualified Data.ByteString.Char8 as BS
import System.Exit (exitFailure)

main :: IO ()
main = do
    let checks =
            [ ("C# newline char", "'\\n'", csharpCharLiteral '\n')
            , ("C# quote char", "'\\''", csharpCharLiteral '\'')
            , ("C# slash char", "'\\\\'", csharpCharLiteral '\\')
            , ("C# raw CR literal", "'\\r'", lit2CSharpRaw (LitChar '\r'))
            , ("C# boxed NUL literal", "new CONPRIM<char>('\\0')", lit2CSharp (LitChar '\0'))
            , ("C# large Int literal", "new CONPRIM<long>(long.MinValue)", lit2CSharp (LitNumber LitNumInt (-9223372036854775808)))
            , ("C# large Word literal", "new CONPRIM<ulong>(18446744073709551615UL)", lit2CSharp (LitNumber LitNumWord 18446744073709551615))
            , ("C# string escaping", "a\\0\\n\\\"\\\\\\u007F", escapeCSharpString ("a\0\n\"\\\DEL"))
            , ("C# boxed LitString escaping", "PRIMOPS.unpackCStringHash(\"a\\0\\n\\\"\\\\\\u007F\")", lit2CSharp (LitString (BS.pack "a\0\n\"\\\DEL")))
            , ("C# raw LitString escaping", "\"a\\0\\n\\\"\\\\\\u007F\"", lit2CSharpRaw (LitString (BS.pack "a\0\n\"\\\DEL")))
            , ("JS newline char", "\\n", escapeJSChar '\n')
            , ("JS non-ASCII char", "\\u00E9", escapeJSChar '\233')
            ]
        failures = [label ++ ": expected " ++ show expected ++ ", got " ++ show actual
                   | (label, expected, actual) <- checks
                   , expected /= actual]

    if null failures
        then putStrLn "Literal escaping tests passed"
        else do
            mapM_ putStrLn failures
            exitFailure
