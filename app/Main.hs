{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified Data.Text.IO as TIO
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Data.List (find)
import Text.Megaparsec (parse, errorBundlePretty)

import Parser

allDerives :: [String]
allDerives = ["short","opcit","edcit","idem","ibid"]

selectDerive :: BibEntry -> String -> [BibEntry]
selectDerive e "short" = [deriveShort e]
selectDerive e "opcit" = [deriveOpCit e]
selectDerive e "edcit" = [deriveEdCit e]
selectDerive e "idem"  = [deriveIdem e]
selectDerive e "ibid"  = [deriveIbid e]
selectDerive _ _       = []

main :: IO ()
main = do
  args <- getArgs
  case args of
    (file:key:rest) -> do
      content <- TIO.readFile file
      case parse bibFile file content of
        Left err -> putStrLn (errorBundlePretty err) >> exitFailure
        Right entries ->
          case find (\e -> entryKey e == key) entries of
            Nothing -> putStrLn "Key not found." >> exitFailure
            Just e -> do
              let requested =
                    if "--all" `elem` rest
                    then allDerives
                    else rest

                  derived = concatMap (selectDerive e) requested

              mapM_ (putStrLn . renderEntry) derived

    _ -> putStrLn "Usage: bibderive <file.bib> <key> [short opcit edcit idem ibid | --all"

