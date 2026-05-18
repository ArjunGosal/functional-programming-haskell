-- setting the "warn-incomplete-patterns" flag asks GHC to warn you
-- about possible missing cases in pattern-matching definitions
{-# OPTIONS_GHC -fwarn-incomplete-patterns #-}

-- see https://wiki.haskell.org/Safe_Haskell
{-# LANGUAGE NoGeneralizedNewtypeDeriving, Safe #-}

module Assignment2 (encodeWord , encodeWords , encodeText ,
                    decodeText ,
                    decodeTextWithTree ,
                    ramify ,
                    tabulate ,
                    tree) where

import Types
import Data.List

---------------------------------------------------------------------------------
---------------- DO **NOT** MAKE ANY CHANGES ABOVE THIS LINE --------------------
---------------------------------------------------------------------------------

import Data.Maybe
import Data.List

lookupCode :: Table -> Char -> Code
lookupCode t c = fromJust (lookup c t)

{- Question 1 -}

encodeWord :: Table -> String -> Code
encodeWord _ ""  = []
encodeWord t xs =
    concat (intersperse shortGap (map (lookupCode t) xs))

encodeWords :: Table -> [String] -> Code
encodeWords _ [] = []
encodeWords t ws =
    concat (intersperse mediumGap (map (encodeWord t) ws))

split :: Eq a => [a] -> [a] -> [[a]]
split sep xs = go xs
  where
    n = length sep

    go [] = [[]]
    go ys
      | sep `isPrefixOf` ys = [] : go (drop n ys)
      | otherwise =
          case go (tail ys) of
            (c:cs) -> (head ys : c) : cs
            [] -> [[head ys]]



encodeText :: Table -> String -> Code
encodeText t s =
    encodeWords t (words s)

{- Question 2 -}

decodeText :: Table -> Code -> String
decodeText t xs = unwords (map decodeWord (wordsFrom xs))
  where
    decodeWord w = map decodeLetter (lettersFrom w)

    stripTrailingSilences :: Code -> Code
    stripTrailingSilences [] = []
    stripTrailingSilences cs =
      reverse (dropWhile (== Silence) (reverse cs))

    normalisedTable :: [(Char, Code)]
    normalisedTable =
      [ (ch, stripTrailingSilences code) | (ch, code) <- t ]

    decodeLetter :: Code -> Char
    decodeLetter code =
      let code' = stripTrailingSilences code
      in case find (\(_, c) -> c == code') normalisedTable of
           Just (ch, _) -> ch
           Nothing      -> error ("Unknown code: " ++ show code)

splitOnGap :: Int -> Code -> [Code]
splitOnGap n code = go code []
  where
    go [] acc =
      [reverse acc | not (null acc)]

    go xs acc
      | replicate n Silence `isPrefixOf` xs =
          reverse acc : go (drop n xs) []
      
      | otherwise =
          let (y:ys) = xs
          in go ys (y:acc)


wordsFrom    = splitOnGap 7
lettersFrom  = splitOnGap 3

{- Question 3 -}

decodeTextWithTree :: Tree -> Code -> String
decodeTextWithTree tree code =
  decodeWords code
  where
    decodeWords [] = ""
    decodeWords xs
      | mediumGap `isPrefixOf` xs =
          ' ' : decodeWords (drop (length mediumGap) xs)
      | otherwise =
          let (charPath, rest) = takeLetter xs
          in walkTreeToChar tree charPath : decodeWords rest

takeLetter :: Code -> (Code, Code)
takeLetter [] = ([], [])
takeLetter xs
  | dit `isPrefixOf` xs =
      let (path, rest) = takeLetter (drop (length dit) xs)
      in (dit ++ path, rest)

  | dah `isPrefixOf` xs =
      let (path, rest) = takeLetter (drop (length dah) xs)
      in (dah ++ path, rest)

  | shortGap `isPrefixOf` xs = ([], drop (length shortGap) xs)

  | otherwise = ([], xs)

walkTreeToChar :: Tree -> Code -> Char
walkTreeToChar Empty _ = '?'
walkTreeToChar (Branch maybeChar left right) path =
  case path of
    [] ->
      case maybeChar of
        Just c  -> c
        Nothing -> ' '

    (Beep : Silence : rest) ->
      walkTreeToChar left rest

    (Beep : Beep : Beep : Silence : rest) ->
      walkTreeToChar right rest

    _ -> '?'


{- Question 4 -}

ramify :: Table -> Tree
ramify t = foldl insertChar Empty t
  where
    insertChar :: Tree -> (Char, Code) -> Tree
    insertChar tree (c, code) = insert tree c code

    insert :: Tree -> Char -> Code -> Tree
    insert Empty c code = insert (Branch Nothing Empty Empty) c code
    insert (Branch v l r) c [] = Branch (Just c) l r
    insert (Branch v l r) c (Beep:Silence:rest) =
        Branch v (insert l c rest) r
    insert (Branch v l r) c (Beep:Beep:Beep:Silence:rest) =
        Branch v l (insert r c rest)

{- Question 5 -}

tabulate :: Tree -> Table
tabulate t = go t []
  where
    go Empty _ = []
    go (Branch Nothing l r) path =
        go l (path ++ dit) ++ go r (path ++ dah)
    go (Branch (Just c) l r) path =
        (c, path) : go l (path ++ dit) ++ go r (path ++ dah)

{- Question 6 -}

tree :: String -> Maybe Bracket
tree s = case parseMany s of
            Just (bs, "") -> Just (Round bs)
            _ -> Nothing

parseMany :: String -> Maybe ([Bracket], String)
parseMany s =
    case parseOne s of
      Just (b, rest) ->
        case parseMany rest of
          Just (bs, rest') -> Just (b:bs, rest')
          Nothing          -> Just ([b], rest)
      Nothing -> Just ([], s)

parseOne :: String -> Maybe (Bracket, String)
parseOne ('(':xs) =
    case parseMany xs of
      Just (bs, ')':rest) -> Just (Round bs, rest)
      _ -> Nothing
parseOne ('{':xs) =
    case parseMany xs of
      Just (bs, '}':rest) -> Just (Curly bs, rest)
      _ -> Nothing
parseOne _ = Nothing
