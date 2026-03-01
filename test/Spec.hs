module Main where

import Test.HUnit
import Parser (shortTitle, initializeAuthor)

main :: IO ()
main = do
  counts <- runTestTT tests
  if failures counts > 0
    then error "Tests failed."
    else return ()

tests :: Test
tests = TestList
  [ shortTitleTestMoreThanThreeWords
  , shortTitleTestOneWord
  , shortTitleTestTwoWords
  , authorInitTest
  ]

{-
Debe recortar títulos de más de tres palabras a las primeras tres
seguidas de puntos suspensivos o elipsis.
-}
shortTitleTestMoreThanThreeWords :: Test
shortTitleTestMoreThanThreeWords =
  TestCase $
    assertEqual
      "short title"
      "Prolegomena to Any..."
      (shortTitle "Prolegomena to Any Future Metaphysics")

{-
Debe dejar títulos de una sola palabra sin cambios
-}
shortTitleTestOneWord :: Test
shortTitleTestOneWord =
  TestCase $
    assertEqual
      "short title with one word"
      "Metaphysics"
      (shortTitle "Metaphysics")

{-
Debe recortar títulos de dos palabras a la primera seguida de puntos
suspensivos o elipsis.
-}
shortTitleTestTwoWords :: Test
shortTitleTestTwoWords =
  TestCase $
    assertEqual
      "short title with two words"
      "Fanged..."
      (shortTitle "Fanged Noumena")

authorInitTest :: Test
authorInitTest =
  TestCase $
    assertEqual
      "author initialization"
      "I. Kant"
      (initializeAuthor "Immanuel Kant")
