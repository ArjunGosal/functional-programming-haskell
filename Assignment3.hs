-- setting the "warn-incomplete-patterns" flag asks GHC to warn you
-- about possible missing cases in pattern-matching definitions
{-# OPTIONS_GHC -fwarn-incomplete-patterns #-}

-- see https://wiki.haskell.org/Safe_Haskell
{-# LANGUAGE NoGeneralizedNewtypeDeriving, Safe #-}

module Assignment3 (toRose, fromRose, trace, roundRobin, schedule) where

import Types
import Control.Monad.State
import Data.Functor.Identity
import Data.List 

---------------------------------------------------------------------------------
---------------- DO **NOT** MAKE ANY CHANGES ABOVE THIS LINE --------------------
---------------------------------------------------------------------------------

{- Question 1 -}

toRose :: Free [] a -> Rose a 
toRose (Pure x) = Lf x
toRose (Free branches) = Br (map toRose branches)

fromRose :: Rose a -> Free [] a
fromRose (Lf x) = Pure x
fromRose (Br branches) = Free (map fromRose branches)


{- Question 2 -}

trace :: FreeState s a -> State ([s],s) a
trace (Pure x) = return x
trace (Free stateComp) = do
  (history, currentState) <- get
  let (nextFree, newState) = runState stateComp currentState
  put (history ++ [newState], newState)
  trace nextFree


{- Question 3 -}

roundRobin :: [YieldState s ()] -> State s ()
roundRobin [] = return ()
roundRobin (thread:rest) = case thread of
  Pure () -> roundRobin rest
  
  Free (FLeft stateOp) -> do
    nextThread <- stateOp
    roundRobin (nextThread:rest)
  
  Free (FRight (Yield nextThread)) -> do
    roundRobin (rest ++ [nextThread])


{- Question 4 -}

schedule :: [SleepState s ()] -> State s ()
schedule threads = scheduleWithCounters (map (\t -> (0, t)) threads)

scheduleWithCounters :: [(Int, SleepState s ())] -> State s ()
scheduleWithCounters [] = return ()
scheduleWithCounters threads = 
  case findRunnable threads of
    Nothing -> 
      let threads' = map (\(counter, thread) -> (max 0 (counter - 1), thread)) threads
      in scheduleWithCounters threads'
    
    Just (idx, (_, thread)) ->
      runThread idx threads

findRunnable :: [(Int, SleepState s ())] -> Maybe (Int, (Int, SleepState s ()))
findRunnable threads = 
  case findIndex (\(counter, _) -> counter == 0) threads of
    Nothing -> Nothing
    Just i -> Just (i, threads !! i)

runThread :: Int -> [(Int, SleepState s ())] -> State s ()
runThread idx threads = 
  let (counter, thread) = threads !! idx
  in case thread of
    Pure () -> 
      let threads' = take idx threads ++ drop (idx + 1) threads
      in scheduleWithCounters threads'
    
    Free (FLeft stateOp) -> do
      nextThread <- stateOp
      let threads' = updateThreads idx nextThread threads
      runThread idx threads'
    
    Free (FRight (Sleep n nextThread)) -> 
      let threads' = updateAt idx (n, nextThread) threads
      in scheduleWithCounters threads'

updateThreads :: Int -> SleepState s () -> [(Int, SleepState s ())] -> [(Int, SleepState s ())]
updateThreads idx newThread threads = 
  [ if i == idx 
    then (counter, newThread)
    else (max 0 (counter - 1), thread)
  | (i, (counter, thread)) <- zip [0..] threads 
  ]

updateAt :: Int -> a -> [a] -> [a]
updateAt idx val xs = take idx xs ++ [val] ++ drop (idx + 1) xs
