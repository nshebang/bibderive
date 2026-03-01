{-# LANGUAGE OverloadedStrings #-}

module Parser
    ( BibEntry(..)
    , bibFile
    , deriveShort
    , deriveOpCit
    , deriveEdCit
    , renderEntry
    , renderField
    , deriveIdem
    , deriveIbid
    , initializeAuthor
    , shortTitle
    ) where

import           Control.Monad (void)
import           Data.Void
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import           Data.Char (isAlphaNum, toUpper)
import           System.Environment (getArgs)
import           System.Exit (exitFailure)
import           Data.List (find)

import           Text.Megaparsec
import           Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L

type Parser = Parsec Void T.Text

data BibEntry = BibEntry
  { entryType :: String
  , entryKey  :: String
  , fields    :: [(String, String)]
  } deriving Show

sc :: Parser ()
sc = L.space space1 empty empty

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

identifier :: Parser String
identifier = lexeme $ some (satisfy validChar)
  where validChar c = isAlphaNum c || c `elem` ("_:-." :: String)

bracedValue :: Parser String
bracedValue = do
  void (char '{')
  content <- manyTill braceChunk (char '}')
  sc
  return (concat content)
  where
    braceChunk =
      choice
        [ try nested
        , singleChar
        ]

    singleChar = do
      c <- anySingleBut '}'
      return [c]

    nested = do
      inner <- bracedValue
      return ("{" ++ inner ++ "}")

quotedValue :: Parser String
quotedValue = do
  void (char '"')
  content <- manyTill L.charLiteral (char '"')
  sc
  return content

fieldValue :: Parser String
fieldValue = bracedValue <|> quotedValue

fieldParser :: Parser (String, String)
fieldParser = do
  name <- identifier
  void (char '=')
  sc
  value <- fieldValue
  optional (char ',')
  sc
  return (name, value)

entryParser :: Parser BibEntry
entryParser = do
  void (char '@')
  typ <- identifier
  void (char '{')
  sc
  key <- identifier
  void (char ',')
  sc
  fs <- many fieldParser
  void (char '}')
  sc
  return $ BibEntry typ key fs

bibFile :: Parser [BibEntry]
bibFile = many (sc *> entryParser <* sc)

lookupField :: String -> BibEntry -> String
lookupField f e =
  maybe "" id (lookup f (fields e))

shortTitle :: String -> String
shortTitle t =
  case words t of
    []              -> ""
    [w]             -> w
    [w1, _]         -> w1 ++ "..."
    [w1, w2, _]     -> unwords [w1, w2] ++ "..."
    ws              -> unwords (take 3 ws) ++ "..."

initializeAuthor :: String -> String
initializeAuthor name =
  case words name of
    [] -> ""
    (first:rest) ->
      let initial = [toUpper (head first)] ++ "."
      in unwords (initial : rest)

renderEntry :: BibEntry -> String
renderEntry e =
  "@" ++ entryType e ++ "{" ++ entryKey e ++ ",\n"
  ++ concatMap renderField (fields e)
  ++ "}\n"

renderField :: (String,String) -> String
renderField (k,v) =
  "  " ++ k ++ " = {" ++ v ++ "},\n"

deriveShort :: BibEntry -> BibEntry
deriveShort e =
  BibEntry
    (entryType e)
    (entryKey e ++ "_short")
    [ ("author", initializeAuthor (lookupField "author" e))
    , ("title", shortTitle (lookupField "title" e))
    ]

deriveOpCit :: BibEntry -> BibEntry
deriveOpCit e =
  BibEntry
    "misc"
    (entryKey e ++ "_opcit")
    [ ("author", initializeAuthor (lookupField "author" e))
    , ("title", "op. cit.")
    ]

deriveEdCit :: BibEntry -> BibEntry
deriveEdCit e =
  BibEntry
    "misc"
    (entryKey e ++ "_edcit")
    [ ("author", initializeAuthor (lookupField "author" e))
    , ("title", shortTitle (lookupField "title" e) ++ ", ed. cit.")
    ]

deriveIdem :: BibEntry -> BibEntry
deriveIdem e =
  BibEntry
    "misc"
    (entryKey e ++ "_idem")
    [ ("title", "Idem.") ]

deriveIbid :: BibEntry -> BibEntry
deriveIbid e =
  BibEntry
    "misc"
    (entryKey e ++ "_ibid")
    [ ("title", "Ibid.") ]
