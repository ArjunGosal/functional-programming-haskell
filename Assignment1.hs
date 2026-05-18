-- setting the "warn-incomplete-patterns" flag asks GHC to warn you
-- about possible missing cases in pattern-matching definitions
{-# OPTIONS_GHC -fwarn-incomplete-patterns #-}

-- see https://wiki.haskell.org/Safe_Haskell
{-# LANGUAGE NoGeneralizedNewtypeDeriving, Safe #-}

module Assignment1 ( put,
                     moveLeft,
                     moveRight,
                     moveUp,
                     moveDown,
                     Grid(..),
                     GridWithAPointer(..),
                     putTatamiDown,
                     putTatamiUp,
                     putTatamiLeft,
                     putTatamiRight,
                     cover
             ) where

import Data.Char (isLetter)

-- these two function are to correctly measure the width of an entry of a grid, 
-- i.e. so that the width of "\ESC[44m55\ESC[0m" ignored the escape sequences
stripANSI :: String -> String
stripANSI [] = []
stripANSI ('\ESC':'[':xs) = stripANSI (drop 1 (dropWhile (not . isLetter) xs))
stripANSI (x:xs) = x : stripANSI xs

visibleLength :: String -> Int
visibleLength = length . stripANSI

newtype Grid a = Grid { grid :: [[a]] } deriving Eq

instance (Show a) => Show (Grid a) where
  show (Grid g)
    | null g = ""
    | otherwise = unlines (map showRow g)
    where
      strGrid = map (map show) g
      colWidths = [maximum (map visibleLength col) | col <- transpose strGrid]
      showRow row = unwords [padRight w s | (w, s) <- zip colWidths (map show row)]
      padRight n s = s ++ replicate (n - visibleLength s) ' '

transpose :: [[a]] -> [[a]]
transpose [] = []
transpose ([]:_) = []
transpose x = map head x : transpose (map tail x)


newtype GridWithAPointer a = GridWithAPointer (Grid a, [a], a, [a], Grid a)
  deriving Eq


---------------------------------------------------------------------------------
---------------- DO **NOT** MAKE ANY CHANGES ABOVE THIS LINE --------------------
---------------------------------------------------------------------------------

---------------------------------------------------------------------------------
-- TASK 1
---------------------------------------------------------------------------------

instance (Show a) => Show (GridWithAPointer a) where
  show (GridWithAPointer (Grid above, left, focus, right, Grid below)) =
    let     
      highlight x = "\ESC[44m" ++ show x ++ "\ESC[0m"

      focusedRow = map show (reverse left) ++ [highlight focus] ++ map show right

      fullGrid = Grid (map (map show) above ++ [focusedRow] ++ map (map show) below)
    in
      show fullGrid



---------------------------------------------------------------------------------
-- TASK 2
---------------------------------------------------------------------------------

put :: a -> GridWithAPointer a -> GridWithAPointer a
put x (GridWithAPointer (above, left, _, right, below)) =
    GridWithAPointer (above, left, x, right, below)

moveLeft :: GridWithAPointer a -> GridWithAPointer a
moveLeft (GridWithAPointer (above, l:ls, f, rs, below)) =
    GridWithAPointer (above, ls, l, f:rs, below)
moveLeft _ = error "Cannot move left"

moveRight :: GridWithAPointer a -> GridWithAPointer a
moveRight (GridWithAPointer (above, ls, f, r:rs, below)) =
    GridWithAPointer (above, f:ls, r, rs, below)
moveRight _ = error "Cannot move right"

moveUp :: GridWithAPointer a -> GridWithAPointer a
moveUp (GridWithAPointer (Grid (r:rs), ls, f, rs', below)) =
    GridWithAPointer (Grid rs, newLeft, newFocus, newRight, Grid (current : grid below))
  where
    current = reverse ls ++ [f] ++ rs'
    (newLeft, newFocus:newRight) = splitAt (length ls) r
moveUp _ = error "Cannot move up"

moveDown :: GridWithAPointer a -> GridWithAPointer a
moveDown (GridWithAPointer (above, ls, f, rs', Grid (r:rs))) =
    GridWithAPointer (Grid (current : grid above), newLeft, newFocus, newRight, Grid rs)
  where
    current = reverse ls ++ [f] ++ rs'
    (newLeft, newFocus:newRight) = splitAt (length ls) r
moveDown _ = error "Cannot move down"

---------------------------------------------------------------------------------
-- TASK 3
---------------------------------------------------------------------------------

putTatamiUp :: Integer -> GridWithAPointer Integer -> GridWithAPointer Integer
putTatamiUp n g =
    let g1 = put n g
        g2 = moveUp g1
        g3 = put n g2
    in moveDown g3

putTatamiDown :: Integer -> GridWithAPointer Integer -> GridWithAPointer Integer
putTatamiDown n g =
    let g1 = put n g
        g2 = moveDown g1
        g3 = put n g2
    in moveUp g3

putTatamiRight :: Integer -> GridWithAPointer Integer -> GridWithAPointer Integer
putTatamiRight n g =
    let g1 = put n g
        g2 = moveRight g1
        g3 = put n g2
    in moveLeft g3

putTatamiLeft :: Integer -> GridWithAPointer Integer -> GridWithAPointer Integer
putTatamiLeft n g =
    let g1 = put n g
        g2 = moveLeft g1
        g3 = put n g2
    in moveRight g3

-- ================================================================
-- TASK 4
-- ================================================================

gridHeight :: Grid a -> Int
gridHeight (Grid g) = length g

gridWidth :: Grid a -> Int
gridWidth (Grid g)
  | null g    = 0
  | otherwise = length (head g)


cover :: GridWithAPointer Integer -> GridWithAPointer Integer
cover g = fillRows 1 True g
  where
    fillRows n horizontal gridState
      | isComplete gridState = gridState
      | horizontal = fillRowHorizontally n gridState
      | otherwise  = fillRowVertically n gridState


-- Temporary stub for compilation
fillRows :: Integer -> Bool -> GridWithAPointer Integer -> GridWithAPointer Integer
fillRows _ _ g = g


fillRowHorizontally :: Integer -> GridWithAPointer Integer -> GridWithAPointer Integer
fillRowHorizontally n g' =
  let w = gridWidth (extractGrid g')
      go i m g1
        | i >= w    = fillRows m False (moveDown g1)
        | otherwise = go (i + 2) (m + 1) (putTatamiRight m g1)
  in
      if w < 2
        then error "Cannot cover odd width grid horizontally"
        else go 0 n g'


fillRowVertically :: Integer -> GridWithAPointer Integer -> GridWithAPointer Integer
fillRowVertically n g' =
  let h = gridHeight (extractGrid g')
      go i m g1
        | i >= h    = fillRows m True (moveRight g1)
        | otherwise = go (i + 2) (m + 1) (putTatamiDown m g1)
  in
      if h < 2
        then error "Cannot cover odd height grid vertically"
        else go 0 n g'


moveRightTwice :: GridWithAPointer a -> GridWithAPointer a
moveRightTwice = moveRight . moveRight

moveDownTwice :: GridWithAPointer a -> GridWithAPointer a
moveDownTwice = moveDown . moveDown


isComplete :: GridWithAPointer (Num a, Eq a) => GridWithAPointer a -> Bool
isComplete (GridWithAPointer (Grid a) _ _ _ _) = all (all (/= 0)) a

extractGrid :: GridWithAPointer a -> Grid a
extractGrid (GridWithAPointer g _ _ _ _) = g


main :: IO ()
main = do
    let g = Grid [[1,2,3],[4,5,6],[7,8,9]]
    let pointer = GridWithAPointer g [1,2,3] 4 [5,6] (Grid [[7,8,9]])
    print pointer


