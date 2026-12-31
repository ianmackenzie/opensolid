{-# LANGUAGE NoOverloadedStrings #-}

module OpenSolid.Step.Parse (parse, Instance (..), Record (..), Value (..)) where

import Control.Applicative (pure, (<$), (<*), (<|>), (*>))
import Control.Monad (void, when)
import Data.Char qualified as Char
import OpenSolid.Map (Map)
import OpenSolid.Map qualified as Map
import OpenSolid.Number qualified as Number
import OpenSolid.Prelude
import OpenSolid.Step.Types (Header (..))
import OpenSolid.Text qualified as Text
import Prelude qualified
import Text.Parsec qualified as P
import Text.Parsec.Text (Parser)
import Text.Read qualified as Read

-- | A numbered instance consists of one record or a group of component records.
data Instance = Simple Record | Complex (NonEmpty Record)
  deriving (Eq, Show)

-- | An entity type name and its positional parameters.
data Record = Record Text (List Value)
  deriving (Eq, Show)

{-| A parameter as it appears in the file, before interpreting the EXPRESS schema.
References retain their original IDs, including forward and cyclic references.
Binary values retain the leading unused-bit count and hexadecimal digits.
-}
data Value
  = Null
  | Derived
  | Reference Int
  | IntegerValue Int
  | RealValue Number
  | StringValue Text
  | BinaryValue Text
  | Enumeration Text
  | Typed Text Value
  | Aggregate (List Value)
  deriving (Eq, Show)

{-| Parse a Part 21 file with the standard three header records and one DATA section.
No schema lookup, reference resolution or geometry extraction is performed.
-}
parse :: Text -> Result Text (Header, Map Int Instance)
parse input = case P.parse file "STEP" input of
  Left message -> Err (Text.show message)
  Right result -> Ok result

file :: Parser (Header, Map Int Instance)
file = do
  whitespace
  statement "ISO-10303-21"
  statement "HEADER"
  header <- fileHeader
  statement "ENDSEC"
  statement "DATA"
  entities <- instances Map.empty
  statement "ENDSEC"
  statement "END-ISO-10303-21"
  P.eof
  pure (header, entities)

whitespace :: Parser ()
whitespace = P.skipMany (void P.space <|> comment)
 where
  comment = P.try (P.string "/*") *> void (P.manyTill P.anyChar (P.try (P.string "*/")))

lexeme :: Parser a -> Parser a
lexeme parser = parser <* whitespace

symbol :: Prelude.String -> Parser ()
symbol = void . lexeme . P.string

statement :: Prelude.String -> Parser ()
statement keyword = symbol keyword *> symbol ";"

parenthesized :: Parser a -> Parser a
parenthesized = P.between (symbol "(") (symbol ")")

list :: Parser a -> Parser (List a)
list parser = parenthesized (P.sepBy parser (symbol ","))

fileHeader :: Parser Header
fileHeader = do
  let field parser = parser <* symbol ","
  let entry keyword parser = symbol keyword *> parenthesized parser <* symbol ";"
  (description, implementationLevel) <-
    entry "FILE_DESCRIPTION" ((,) <$> field (list stringValue) <*> stringValue)
  withSchema <- entry "FILE_NAME" $
    Header description implementationLevel
      <$> field stringValue
      <*> field stringValue
      <*> field (list stringValue)
      <*> field (list stringValue)
      <*> field stringValue
      <*> field stringValue
      <*> stringValue
  withSchema <$> entry "FILE_SCHEMA" (list stringValue)

instances :: Map Int Instance -> Parser (Map Int Instance)
instances accumulated = do
  next <- P.optionMaybe identifier
  case next of
    Nothing -> pure accumulated
    Just key -> do
      when (Map.member key accumulated) (P.parserFail ("Duplicate instance #" <> show key))
      symbol "="
      let components = (:|) <$> record <*> P.many record
      entity <- (Simple <$> record) <|> (Complex <$> parenthesized components)
      symbol ";"
      instances (Map.set key entity accumulated)

record :: Parser Record
record = Record <$> nameToken <*> list value

nameToken :: Parser Text
nameToken = lexeme name

name :: Parser Text
name = do
  let initial c = Char.isAsciiUpper c || c == '_'
  first <- P.satisfy initial
  rest <- P.many (P.satisfy (\c -> initial c || Char.isDigit c))
  pure (fromString (first : rest))

identifier :: Parser Int
identifier = lexeme (P.char '#' *> P.many1 P.digit >>= integer)

integer :: Prelude.String -> Parser Int
integer digits = case Read.readMaybe digits :: Maybe Prelude.Integer of
  Just n | n >= fromIntegral (Prelude.minBound :: Int) && n <= fromIntegral (Prelude.maxBound :: Int) ->
    pure (fromIntegral n)
  _ -> P.parserFail "Integer out of range"

value :: Parser Value
value =
  P.choice
    [ Null <$ symbol "$"
    , Derived <$ symbol "*"
    , Reference <$> identifier
    , StringValue <$> stringValue
    , Enumeration <$> lexeme (P.between (P.char '.') (P.char '.') name)
    , BinaryValue <$> lexeme (P.between (P.char '"') (P.char '"') binary)
    , Aggregate <$> list value
    , Typed <$> nameToken <*> parenthesized value
    , lexeme numeric
    ]
 where
  binary = do
    unused <- P.oneOf "0123"
    digits <- P.many P.hexDigit
    when (unused /= '0' && Prelude.null digits) (P.parserFail "Missing binary digits")
    pure (fromString (unused : digits))

stringValue :: Parser Text
stringValue = lexeme do
  let quote = P.char '\''
  let escaped = '\'' <$ P.try (P.string "''") <|> '\\' <$ P.string "\\\\"
  fromString <$> P.between quote quote (P.many (escaped <|> P.noneOf "'\\"))

numeric :: Parser Value
numeric = do
  let sign = P.option "" ("-" <$ P.char '-' <|> "" <$ P.char '+')
  let signedDigits = (<>) <$> sign <*> P.many1 P.digit
  whole <- signedDigits
  point <- P.optionMaybe (P.char '.')
  case point of
    Nothing -> IntegerValue <$> integer whole
    Just _ -> do
      fraction <- P.many P.digit
      exponent <- P.option "" (P.oneOf "Ee" *> (('e' :) <$> signedDigits))
      -- Haskell requires a digit after the point, even for STEP values like 1.E3.
      let digits = whole <> "." <> (if Prelude.null fraction then "0" else fraction) <> exponent
      case Read.readMaybe digits of
        Just x | not (Prelude.isInfinite x) -> pure (RealValue (Number.fromDouble x))
        _ -> P.parserFail "Real number out of range"
