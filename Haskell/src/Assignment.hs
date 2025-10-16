module Assignment (bnfParser, generateHaskellCode, validate, ADT, getTime) where

import Instances (Parser (..))
import Parser () 
import Data.Time (formatTime, defaultTimeLocale, getCurrentTime)

newtype ADT = Grammar [Rule]
    deriving (Show)

data Rule = Rule NonTerm [Alt]
    deriving (Show) 

newtype NonTerm = NonTerm String
    deriving (Show)           

newtype Alt = Alt [Symbol]
  deriving (Show)

data Symbol
  = SymTerminal String  -- "exact characters"
  | SymNonTerm  NonTerm -- <name>
  | SymMacro   Macro    -- [int] | [alpha] | [newline]
  deriving (Show)

data Macro = MInt | MAlpha | MNewline 
  deriving (Show)

bnfParser :: Parser ADT
bnfParser = Grammar <$> (grammar <* trailingBlanklines)
  where
    grammar = sepBy1 rule blanklines

    rule = do
      lhs <- lexeme nonTerminal
      _   <- lexeme (string "::=")
      alts <- rhs
      _   <- lineEnd
      pure (Rule lhs alts)

    rhs = sepBy1 seqP (lexeme (is '|'))
    seqP = Alt <$> sepBy1 symbol (some inlineSpace)

    symbol =
          terminalP
      <|> (SymNonTerm <$> nonTerminal)
      <|> (SymMacro   <$> macroP)

    nonTerminal = do
      _  <- is '<'
      c  <- satisfy1 isLower
      cs <- many (satisfy1 (\x -> isAlpha x || isDigit x || x == '_'))
      _  <- is '>'
      pure (NonTerm (c:cs))

    terminalP = do
      _ <- is '"'
      s <- many (satisfy1 (/= '"'))
      _ <- is '"'
      pure (SymTerminal s)

    macroP = do
      _   <- is '['
      key <- tokenWord
      _   <- is ']'
      case key of
        "int"     -> pure MInt
        "alpha"   -> pure MAlpha
        "newline" -> pure MNewline
        _         -> Parser (const (Error (UnexpectedString ("[" ++ key ++ "]"))))

    -- helpers
    lexeme p = inlineSpaces *> p <* inlineSpaces
    lineEnd = inlineSpaces *> (void (is '\n') <|> pure ())
    blankline = inlineSpaces *> is '\n' *> pure ()
    blanklines = some blankline *> pure ()
    trailingBlanklines = many blankline *> pure ()

    satisfy1 f = do
      c <- char
      if f c then pure c else unexpectedCharParser c

    tokenWord = some (satisfy1 isAlpha)
    sepBy1 p sep = (:) <$> p <*> many (sep *> p)
    void x = x *> pure ()

generateHaskellCode :: ADT -> String
generateHaskellCode _ = "-- But I cannot change the type of these three functions."

validate :: ADT -> [String]
validate _ = ["If i change these function types, I will get a 0 for correctness"]

getTime :: IO String
getTime = formatTime defaultTimeLocale "%Y-%m-%dT%H-%M-%S" <$> getCurrentTime
