module Main where

import Common
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as Lex
import Text.Printf

parseIds :: Parser [(Int, Int)]
parseIds =
  pair `sepBy` char ',' <* optional eol <* eof
  where
    pair = (,) <$> Lex.decimal <* char '-' <*> Lex.decimal

isInvalid1 :: String -> Bool
isInvalid1 s = (take halfLen s) == (drop halfLen s)
  where
    halfLen = length s `div` 2

isInvalid2 :: String -> Bool
isInvalid2 s =
  any allEqual [1 .. length s `div` 2]
  where
    allEqual k =
      case partition k s of
        [] -> False
        (x : xs) -> all (== x) xs

partition :: Int -> String -> [String]
partition n s
  | n <= 0 = []
  | length s `mod` n /= 0 = []
  | otherwise = go s
  where
    go [] = []
    go xs = take n xs : go (drop n xs)

solve :: (String -> Bool) -> [(Int, Int)] -> Int
solve valid =
  sum
    . filter (valid . show)
    . concatMap (uncurry enumFromTo)

main = do
  sampleIds <- parseFile parseIds "./input/day02_sample.txt"
  ids <- parseFile parseIds "./input/day02.txt"
  printf "Sample Part 1: %d\n" $ solve isInvalid1 sampleIds
  printf "Part 1: %d\n" $ solve isInvalid1 ids
  printf "Sample Part 2: %d\n" $ solve isInvalid2 sampleIds
  printf "Part 2: %d\n" $ solve isInvalid2 ids
