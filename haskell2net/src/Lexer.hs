-- | Experimental handwritten lexer retained from the initial scaffold.
--
-- This is not the production compiler frontend. Production parsing,
-- typechecking, desugaring, and language-extension semantics are owned by GHC;
-- see ../DESIGN.md and ../IMPLEMENTATION-PLAN.md.
module Lexer
  ( Parser
  , sc
  , lexeme
  , symbol
  , located
  , parens, braces, brackets
  , comma, semi, dot
  , rword, rwords
  , operator
  , varid, conid, varsym, consym
  , intLiteral, floatLiteral, charLiteral, stringLiteral
  , isReservedWord, isReservedOp
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Void (Void)
import Data.Char (digitToInt, chr, isUpper, isLower, isAlphaNum)
import Data.Set (Set)
import qualified Data.Set as Set
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L

import Syntax (SrcSpan(..), Located(..))

type Parser = Parsec Void Text

---------------------------------------------------------------------------
-- Whitespace & comments
---------------------------------------------------------------------------

-- | Space consumer: skips whitespace, line comments (--), block comments ({- -})
sc :: Parser ()
sc = L.space space1 lineComment blockComment
  where
    lineComment  = L.skipLineComment "--"
    blockComment = L.skipBlockCommentNested "{-" "-}"

-- | Wrap a parser to consume trailing whitespace
lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

-- | Parse an exact string token and consume trailing whitespace
symbol :: Text -> Parser Text
symbol = L.symbol sc

---------------------------------------------------------------------------
-- Source location tracking
---------------------------------------------------------------------------

-- | Wrap a parser result with its source span
located :: Parser a -> Parser (Located a)
located p = do
  start <- getSourcePos
  a <- p
  end <- getSourcePos
  let sp = SrcSpan
        { spanFile    = sourceName start
        , spanLine    = unPos (sourceLine start)
        , spanCol     = unPos (sourceColumn start)
        , spanEndLine = unPos (sourceLine end)
        , spanEndCol  = unPos (sourceColumn end)
        }
  pure (L sp a)

---------------------------------------------------------------------------
-- Delimiters
---------------------------------------------------------------------------

parens :: Parser a -> Parser a
parens = between (symbol "(") (symbol ")")

braces :: Parser a -> Parser a
braces = between (symbol "{") (symbol "}")

brackets :: Parser a -> Parser a
brackets = between (symbol "[") (symbol "]")

comma :: Parser Text
comma = symbol ","

semi :: Parser Text
semi = symbol ";"

dot :: Parser Text
dot = symbol "."

---------------------------------------------------------------------------
-- Reserved words & operators
---------------------------------------------------------------------------

reservedWords :: Set Text
reservedWords = Set.fromList
  [ "case", "class", "data", "default", "deriving", "do", "else"
  , "foreign", "if", "import", "in", "infix", "infixl", "infixr"
  , "instance", "let", "module", "newtype", "of", "then", "type"
  , "where", "_"
  ]

reservedOps :: Set Text
reservedOps = Set.fromList
  [ "..", ":", "::", "=", "\\", "|", "<-", "->", "@", "~", "=>" ]

isReservedWord :: Text -> Bool
isReservedWord = (`Set.member` reservedWords)

isReservedOp :: Text -> Bool
isReservedOp = (`Set.member` reservedOps)

-- | Parse a specific reserved word (must not be followed by ident chars)
rword :: Text -> Parser ()
rword w = lexeme (string w *> notFollowedBy (alphaNumChar <|> char '_' <|> char '\''))

-- | The set of reserved words (for reference)
rwords :: Set Text
rwords = reservedWords

---------------------------------------------------------------------------
-- Identifiers
---------------------------------------------------------------------------

-- | Variable identifier: starts with lowercase or _, not a reserved word
varid :: Parser Text
varid = lexeme $ try $ do
  c <- lowerChar <|> char '_'
  cs <- takeWhileP (Just "identifier character") isIdentChar
  let name = T.cons c cs
  if Set.member name reservedWords
    then fail $ "keyword " ++ show name ++ " cannot be used as identifier"
    else pure name

-- | Constructor identifier: starts with uppercase
conid :: Parser Text
conid = lexeme $ do
  c <- upperChar
  cs <- takeWhileP (Just "identifier character") isIdentChar
  pure (T.cons c cs)

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_' || c == '\''

-- | Variable operator (symbol not starting with :, not reserved)
varsym :: Parser Text
varsym = lexeme $ try $ do
  s <- takeWhile1P (Just "operator character") isSymbolChar
  if T.head s == ':'
    then fail "constructor operator"
    else if Set.member s reservedOps
      then fail $ "reserved operator " ++ show s
      else pure s

-- | Constructor operator (symbol starting with :, not reserved)
consym :: Parser Text
consym = lexeme $ try $ do
  s <- takeWhile1P (Just "operator character") isSymbolChar
  if T.head s /= ':'
    then fail "not a constructor operator"
    else if Set.member s reservedOps
      then fail $ "reserved operator " ++ show s
      else pure s

isSymbolChar :: Char -> Bool
isSymbolChar c = c `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)

-- | Parse a specific operator (exact match, must not be followed by symbol chars)
operator :: Text -> Parser Text
operator op = lexeme $ try $ do
  _ <- string op
  notFollowedBy (satisfy isSymbolChar)
  pure op

---------------------------------------------------------------------------
-- Literals
---------------------------------------------------------------------------

-- | Integer literal (decimal, octal, hex)
intLiteral :: Parser Integer
intLiteral = lexeme $ choice
  [ try $ char '0' >> (char 'x' <|> char 'X') >> hexNumber
  , try $ char '0' >> (char 'o' <|> char 'O') >> octNumber
  , decNumber
  ]

-- | Float literal
floatLiteral :: Parser Rational
floatLiteral = lexeme $ toRational <$> L.float

-- | Character literal
charLiteral :: Parser Char
charLiteral = lexeme $ between (char '\'') (char '\'') charContent
  where
    charContent = charEscape <|> anySingle

-- | String literal (supports gaps)
stringLiteral :: Parser Text
stringLiteral = lexeme $ do
  _ <- char '"'
  chunks <- many stringContent
  _ <- char '"'
  pure (T.concat chunks)
  where
    stringContent = choice
      [ T.singleton <$> charEscape
      , stringGap
      , T.singleton <$> anySingleBut '"'
      ]
    -- String gap: \ whitespace \ is ignored
    stringGap = do
      _ <- char '\\'
      _ <- some spaceChar
      _ <- char '\\'
      pure T.empty

-- | Character escape sequences
charEscape :: Parser Char
charEscape = char '\\' >> choice
  [ char 'a'  >> pure '\a'
  , char 'b'  >> pure '\b'
  , char 'f'  >> pure '\f'
  , char 'n'  >> pure '\n'
  , char 'r'  >> pure '\r'
  , char 't'  >> pure '\t'
  , char 'v'  >> pure '\v'
  , char '\\' >> pure '\\'
  , char '\'' >> pure '\''
  , char '"'  >> pure '"'
  , char '0'  >> pure '\0'
  , char 'x' >> (chr . fromIntegral <$> hexNumber)
  , char 'o' >> (chr . fromIntegral <$> octNumber)
  , chr . fromIntegral <$> decNumber  -- numeric decimal escape
  , asciiEscape
  ]

asciiEscape :: Parser Char
asciiEscape = choice
  [ string "NUL" >> pure '\NUL'
  , string "SOH" >> pure '\SOH'
  , string "STX" >> pure '\STX'
  , string "ETX" >> pure '\ETX'
  , string "EOT" >> pure '\EOT'
  , string "ENQ" >> pure '\ENQ'
  , string "ACK" >> pure '\ACK'
  , string "BEL" >> pure '\BEL'
  , string "BS"  >> pure '\BS'
  , string "HT"  >> pure '\HT'
  , string "LF"  >> pure '\LF'
  , string "VT"  >> pure '\VT'
  , string "FF"  >> pure '\FF'
  , string "CR"  >> pure '\CR'
  , string "SO"  >> pure '\SO'
  , string "SI"  >> pure '\SI'
  , string "DLE" >> pure '\DLE'
  , string "DC1" >> pure '\DC1'
  , string "DC2" >> pure '\DC2'
  , string "DC3" >> pure '\DC3'
  , string "DC4" >> pure '\DC4'
  , string "NAK" >> pure '\NAK'
  , string "SYN" >> pure '\SYN'
  , string "ETB" >> pure '\ETB'
  , string "CAN" >> pure '\CAN'
  , string "EM"  >> pure '\EM'
  , string "SUB" >> pure '\SUB'
  , string "ESC" >> pure '\ESC'
  , string "FS"  >> pure '\FS'
  , string "GS"  >> pure '\GS'
  , string "RS"  >> pure '\RS'
  , string "US"  >> pure '\US'
  , string "SP"  >> pure '\SP'
  , string "DEL" >> pure '\DEL'
  ]

---------------------------------------------------------------------------
-- Number helpers
---------------------------------------------------------------------------

decNumber :: Parser Integer
decNumber = do
  ds <- takeWhile1P (Just "digit") (\c -> c >= '0' && c <= '9')
  pure (T.foldl' (\acc c -> acc * 10 + fromIntegral (digitToInt c)) 0 ds)

hexNumber :: Parser Integer
hexNumber = do
  ds <- takeWhile1P (Just "hex digit") isHexDigit'
  pure (T.foldl' (\acc c -> acc * 16 + fromIntegral (digitToInt c)) 0 ds)
  where
    isHexDigit' c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

octNumber :: Parser Integer
octNumber = do
  ds <- takeWhile1P (Just "octal digit") (\c -> c >= '0' && c <= '7')
  pure (T.foldl' (\acc c -> acc * 8 + fromIntegral (digitToInt c)) 0 ds)
