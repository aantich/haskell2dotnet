module JSON.Parser
  ( parseJSON
  , Parser(..)
  ) where

import JSON.Types (JSON(..))
import Data.Char (isDigit, isSpace, digitToInt, chr, ord)

-- | Monadic parser type
newtype Parser a = Parser { runParser :: String -> Maybe (a, String) }

instance Functor Parser where
  fmap f (Parser p) = Parser $ \input ->
    case p input of
      Nothing        -> Nothing
      Just (a, rest) -> Just (f a, rest)

instance Applicative Parser where
  pure a = Parser $ \input -> Just (a, input)
  (Parser pf) <*> (Parser pa) = Parser $ \input ->
    case pf input of
      Nothing        -> Nothing
      Just (f, rest) -> case pa rest of
        Nothing         -> Nothing
        Just (a, rest') -> Just (f a, rest')

instance Monad Parser where
  return = pure
  (Parser pa) >>= f = Parser $ \input ->
    case pa input of
      Nothing        -> Nothing
      Just (a, rest) -> runParser (f a) rest

-- | Try first parser, fall back to second on failure
orElse :: Parser a -> Parser a -> Parser a
orElse (Parser p1) (Parser p2) = Parser $ \input ->
  case p1 input of
    Nothing -> p2 input
    result  -> result

-- | Parse a single character satisfying a predicate
satisfy :: (Char -> Bool) -> Parser Char
satisfy pred' = Parser $ \input ->
  case input of
    (c:cs) | pred' c -> Just (c, cs)
    _                -> Nothing

-- | Parse a specific character
char :: Char -> Parser Char
char c = satisfy (== c)

-- | Parse a specific string
string :: String -> Parser String
string []     = pure []
string (c:cs) = do
  _ <- char c
  _ <- string cs
  pure (c:cs)

-- | Parse zero or more occurrences
many :: Parser a -> Parser [a]
many p = manyOne p `orElse` pure []

-- | Parse one or more occurrences
manyOne :: Parser a -> Parser [a]
manyOne p = do
  x  <- p
  xs <- many p
  pure (x:xs)

-- | Skip whitespace
whitespace :: Parser ()
whitespace = do
  _ <- many (satisfy isSpace)
  pure ()

-- | Parse with surrounding whitespace
lexeme :: Parser a -> Parser a
lexeme p = do
  whitespace
  a <- p
  whitespace
  pure a

-- | Parse JSON null
parseNull :: Parser JSON
parseNull = do
  _ <- string "null"
  pure JNull

-- | Parse JSON boolean
parseBool :: Parser JSON
parseBool = parseTrue `orElse` parseFalse
  where
    parseTrue = do
      _ <- string "true"
      pure (JBool True)
    parseFalse = do
      _ <- string "false"
      pure (JBool False)

-- | Parse JSON number (supports negative, decimals, exponents)
parseNumber :: Parser JSON
parseNumber = do
  sign <- (char '-' >> pure (-1.0)) `orElse` pure 1.0
  intPart <- parseDigits
  fracPart <- parseFrac `orElse` pure 0.0
  expPart <- parseExp `orElse` pure 0
  let base = (fromIntegral intPart + fracPart) * sign
  let result = base * (10.0 ^^ expPart)
  pure (JNumber result)

parseDigits :: Parser Integer
parseDigits = do
  ds <- manyOne (satisfy isDigit)
  pure (digitsToInt ds)

digitsToInt :: String -> Integer
digitsToInt = foldl (\acc c -> acc * 10 + fromIntegral (digitToInt c)) 0

parseFrac :: Parser Double
parseFrac = do
  _ <- char '.'
  ds <- manyOne (satisfy isDigit)
  let val = foldr (\c acc -> (acc + fromIntegral (digitToInt c)) / 10.0) 0.0 ds
  pure val

parseExp :: Parser Integer
parseExp = do
  _ <- satisfy (\c -> c == 'e' || c == 'E')
  sign <- (char '+' >> pure 1) `orElse` (char '-' >> pure (-1)) `orElse` pure 1
  ds <- parseDigits
  pure (sign * ds)

-- | Parse a JSON string
parseString :: Parser JSON
parseString = do
  s <- parseStringLiteral
  pure (JString s)

parseStringLiteral :: Parser String
parseStringLiteral = do
  _ <- char '"'
  cs <- many parseStringChar
  _ <- char '"'
  pure cs

parseStringChar :: Parser Char
parseStringChar = parseEscape `orElse` satisfy (\c -> c /= '"' && c /= '\\')

parseEscape :: Parser Char
parseEscape = do
  _ <- char '\\'
  c <- satisfy (const True)
  case c of
    'n'  -> pure '\n'
    't'  -> pure '\t'
    '\\' -> pure '\\'
    '"'  -> pure '"'
    '/'  -> pure '/'
    'u'  -> parseUnicode
    _    -> pure c

parseUnicode :: Parser Char
parseUnicode = do
  d1 <- hexDigit
  d2 <- hexDigit
  d3 <- hexDigit
  d4 <- hexDigit
  pure (chr (d1 * 4096 + d2 * 256 + d3 * 16 + d4))

hexDigit :: Parser Int
hexDigit = Parser $ \input ->
  case input of
    (c:cs)
      | c >= '0' && c <= '9' -> Just (ord c - ord '0', cs)
      | c >= 'a' && c <= 'f' -> Just (ord c - ord 'a' + 10, cs)
      | c >= 'A' && c <= 'F' -> Just (ord c - ord 'A' + 10, cs)
    _ -> Nothing

-- | Parse a JSON array
parseArray :: Parser JSON
parseArray = do
  _ <- char '['
  whitespace
  elems <- parseArrayElems `orElse` pure []
  whitespace
  _ <- char ']'
  pure (JArray elems)

parseArrayElems :: Parser [JSON]
parseArrayElems = do
  first <- lexeme parseValue
  rest  <- many (do { _ <- char ','; lexeme parseValue })
  pure (first : rest)

-- | Parse a JSON object
parseObject :: Parser JSON
parseObject = do
  _ <- char '{'
  whitespace
  pairs <- parseObjectPairs `orElse` pure []
  whitespace
  _ <- char '}'
  pure (JObject pairs)

parseObjectPairs :: Parser [(String, JSON)]
parseObjectPairs = do
  first <- parseKeyValue
  rest  <- many (do { whitespace; _ <- char ','; parseKeyValue })
  pure (first : rest)

parseKeyValue :: Parser (String, JSON)
parseKeyValue = do
  whitespace
  key <- parseStringLiteral
  whitespace
  _ <- char ':'
  whitespace
  val <- parseValue
  pure (key, val)

-- | Parse any JSON value
parseValue :: Parser JSON
parseValue = lexeme $
      parseNull
      `orElse` parseBool
      `orElse` parseNumber
      `orElse` parseString
      `orElse` parseArray
      `orElse` parseObject

-- | Top-level parse function
parseJSON :: String -> Maybe JSON
parseJSON input =
  case runParser (lexeme parseValue) input of
    Just (result, rest)
      | allSpace rest -> Just result
      | otherwise     -> Nothing
    Nothing           -> Nothing
  where
    allSpace = all isSpace
