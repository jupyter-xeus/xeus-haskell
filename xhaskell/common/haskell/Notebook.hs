module Notebook (cellParts, commentLine) where

import Data.Char (isSpace)
import Data.List (isPrefixOf)

-- A dash operator such as --> is not a comment.
commentLine :: String -> Bool
commentLine line = case dropWhile isSpace line of
  '-':'-':rest -> case dropWhile (== '-') rest of
    [] -> True
    c:_ -> c `notElem` "!#$%&*+./<=>?@\\^|~:"
  _ -> False

-- Keep declaration groups together for signatures, recursion and instances.
-- A complete expression ends at the next unindented, non-continuation line.
cellParts :: (String -> Bool) -> String -> [String]
cellParts complete = go [] . lines
  where
    go acc [] = emit acc []
    go acc (line:rest)
      | null acc && trivia line = go [] rest
      | command line = emit acc (line : go [] rest)
      | null acc || trivia line || continued line = go (line:acc) rest
      | complete (source acc) = source acc : go [line] rest
      | otherwise = go (line:acc) rest
    source = unlines . reverse
    emit [] parts = parts
    emit acc parts = source acc : parts
    trivia line = all isSpace line || commentLine line
    command line = case dropWhile isSpace line of
      ':':c:_ -> c `elem` ['a'..'z']
      _ -> False
    continued line = case line of
      [] -> True
      c:_ -> isSpace c || c `elem` "!#$%&*+./<=>?@^|~:,)]}`"
             || any (\keyword -> keyword `isPrefixOf` line) ["where ", "then ", "else ", "in "]
