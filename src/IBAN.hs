--
-- INFOB3CC Concurrency
-- Practical 1: IBAN calculator
--
-- https://ics-websites.science.uu.nl/docs/vakken/b3cc/assessment.html
--
module IBAN (

  Mode(..), Config(..),
  count, list, search

) where

import Control.Concurrent
import Control.Monad                                      ( replicateM_, unless )
import Crypto.Hash.SHA1                                   ( hash )
import Data.Atomics                                       ( readForCAS, casIORef, peekTicket )
import Data.IORef
import System.IO
import Data.ByteString.Char8                              ( ByteString )
import qualified Data.ByteString.Char8                    as B8


-- -----------------------------------------------------------------------------
-- 0. m-test
-- -----------------------------------------------------------------------------

-- Checks the m-test (assumes number >= 0 and m > 0)
mtest :: Int -> Int -> Bool
mtest m number = weightedSum number 1 0 `rem` m == 0
  where
    weightedSum :: Int -> Int -> Int -> Int
    weightedSum 0 _ acc = acc
    weightedSum n k acc =
      let (q, d) = n `quotRem` 10
          acc'   = acc + k * d
          k'     = k + 1
      in acc' `seq` k' `seq` weightedSum q k' acc'

-- Splits [cfgLower, cfgUpper) over the threads.
-- First r threads get one extra number so the load is balanced.
threadRange :: Config -> Int -> (Int, Int)
threadRange config tid = (start, end)
  where
    b      = cfgLower config
    e      = cfgUpper config
    p      = cfgThreads config
    total  = e - b
    (q, r) = total `quotRem` p
    start  = b + tid * q + min tid r
    len    = q + if tid < r then 1 else 0
    end    = start + len


-- -----------------------------------------------------------------------------
-- 1. Counting mode (3pt)
-- -----------------------------------------------------------------------------

count :: Config -> IO Int
count config = do
  counter <- newIORef 0
  forkThreads (cfgThreads config) (countWorker config counter)
  readIORef counter

countWorker :: Config -> IORef Int -> Int -> IO ()
countWorker config counter tid = do
  let (start, end) = threadRange config tid
      localCount   = countRange (cfgModulus config) start end
  evaluate localCount
  addCAS counter localCount

countRange :: Int -> Int -> Int -> Int
countRange m start end = go start 0
  where
    go :: Int -> Int -> Int
    go i acc
      | i >= end  = acc
      | otherwise =
          let acc' = if mtest m i then acc + 1 else acc
          in acc' `seq` go (i + 1) acc'

-- CAS loop to add delta to the shared counter
addCAS :: IORef Int -> Int -> IO ()
addCAS ref delta = do
  ticket <- readForCAS ref
  loop ticket
  where
    loop tick = do
      let newVal = peekTicket tick + delta
      evaluate newVal -- avoid storing unevaluated thunks in the IORef
      (ok, tick') <- casIORef ref tick newVal
      if ok
        then return ()
        else loop tick'


-- -----------------------------------------------------------------------------
-- 2. List mode (3pt)
-- -----------------------------------------------------------------------------

list :: Handle -> Config -> IO ()
list handle config = do
  seqVar <- newMVar 1
  forkThreads (cfgThreads config) (listWorker handle config seqVar)

-- seqVar acts as both the sequence counter and the lock for the handle
listWorker :: Handle -> Config -> MVar Int -> Int -> IO ()
listWorker handle config seqVar tid = go start
  where
    (start, end) = threadRange config tid
    m            = cfgModulus config

    go :: Int -> IO ()
    go i
      | i >= end  = return ()
      | mtest m i = do
          let accStr = show i
          -- format before taking the lock
          forceString accStr
          seqNum <- takeMVar seqVar
          let nextSeq = seqNum + 1
          hPutStrLn handle (show seqNum ++ ' ' : accStr)
          evaluate nextSeq
          putMVar seqVar nextSeq
          go (i + 1)
      | otherwise = go (i + 1)

forceString :: String -> IO ()
forceString []     = return ()
forceString (c:cs) = c `seq` forceString cs


-- -----------------------------------------------------------------------------
-- 3. Search mode (4pt)
-- -----------------------------------------------------------------------------

searchCutoff :: Int
searchCutoff = 2048

-- Unbounded FIFO queue using MVars (from Threads 3 lecture)
type Stream a = MVar (Item a)
data Item a   = Item a (Stream a)

data Queue a = Queue
  { qRead  :: MVar (Stream a)
  , qWrite :: MVar (Stream a)
  }

newQueue :: IO (Queue a)
newQueue = do
  hole     <- newEmptyMVar
  readEnd  <- newMVar hole
  writeEnd <- newMVar hole
  return (Queue readEnd writeEnd)

enqueue :: Queue a -> a -> IO ()
enqueue q val = do
  newHole <- newEmptyMVar
  oldHole <- takeMVar (qWrite q)
  putMVar oldHole (Item val newHole)
  putMVar (qWrite q) newHole

dequeue :: Queue a -> IO a
dequeue q = do
  readHole          <- takeMVar (qRead q)
  Item val nextHole <- takeMVar readHole
  putMVar (qRead q) nextHole
  return val

data WorkItem
  = Range !Int !Int
  | Stop

search :: Config -> ByteString -> IO (Maybe Int)
search config query
  | cfgLower config >= cfgUpper config = return Nothing
  | otherwise = do
      queue      <- newQueue
      -- number of unfinished ranges (in queue + currently being processed)
      pendingRef <- newIORef 1
      stoppedRef <- newIORef False
      resultRef  <- newIORef Nothing
      enqueue queue (Range (cfgLower config) (cfgUpper config))
      forkThreads (cfgThreads config)
        (searchWorker config query queue pendingRef stoppedRef resultRef)
      readIORef resultRef

-- Push a Stop item for each worker so blocked threads can wake up and exit
signalStop :: Queue WorkItem -> IORef Bool -> Int -> IO ()
signalStop queue stoppedRef numThreads = do
  alreadyStopped <- atomicModifyIORef' stoppedRef (\s -> (True, s))
  unless alreadyStopped $
    replicateM_ numThreads (enqueue queue Stop)

searchWorker
  :: Config
  -> ByteString
  -> Queue WorkItem
  -> IORef Int
  -> IORef Bool
  -> IORef (Maybe Int)
  -> Int
  -> IO ()
searchWorker config query queue pendingRef stoppedRef resultRef _tid = loop
  where
    m          = cfgModulus config
    numThreads = cfgThreads config

    loop :: IO ()
    loop = do
      stopped <- readIORef stoppedRef
      unless stopped $ do
        item <- dequeue queue
        case item of
          Stop -> return ()
          Range lo hi -> do
            stoppedNow <- readIORef stoppedRef
            unless stoppedNow $ do
              -- take at most searchCutoff numbers and put the rest back in two halves
              let selfEnd = lo + searchCutoff
              chunkEnd <- if selfEnd >= hi
                then return hi
                else do
                  let mid = selfEnd + (hi - selfEnd) `quot` 2
                  -- increment pendingRef first so it can't hit 0 before enqueue finishes
                  if mid > selfEnd
                    then do
                      atomicModifyIORef' pendingRef (\n -> let n' = n + 2 in (n', ()))
                      enqueue queue (Range selfEnd mid)
                      enqueue queue (Range mid hi)
                    else do
                      atomicModifyIORef' pendingRef (\n -> let n' = n + 1 in (n', ()))
                      enqueue queue (Range selfEnd hi)
                  return selfEnd
              found <- searchChunk m query stoppedRef lo chunkEnd
              case found of
                Just match -> do
                  -- save result before stopping threads
                  atomicModifyIORef' resultRef (\r -> case r of
                    Nothing -> (Just match, ())
                    Just _  -> (r, ()))
                  signalStop queue stoppedRef numThreads
                Nothing -> do
                  remaining <- atomicModifyIORef' pendingRef (\n -> let n' = n - 1 in (n', n'))
                  if remaining == 0
                    then signalStop queue stoppedRef numThreads
                    else loop

-- Checks a chunk for the target hash; polls stoppedRef so we can stop early
searchChunk :: Int -> ByteString -> IORef Bool -> Int -> Int -> IO (Maybe Int)
searchChunk m query stoppedRef start end = go start
  where
    go :: Int -> IO (Maybe Int)
    go i
      | i >= end  = return Nothing
      | mtest m i = do
          stopped <- readIORef stoppedRef
          if stopped
            then return Nothing
            else if checkHash query (show i)
              then return (Just i)
              else go (i + 1)
      | otherwise = go (i + 1)


-- -----------------------------------------------------------------------------
-- Starting framework
-- -----------------------------------------------------------------------------

data Mode = Count | List | Search ByteString
  deriving Show

data Config = Config
  { cfgLower   :: !Int
  , cfgUpper   :: !Int
  , cfgModulus :: !Int
  , cfgThreads :: !Int
  }
  deriving Show

-- Evaluates a term, before continuing with the next IO operation.
--
evaluate :: Int -> IO ()
evaluate x = x `seq` return ()

-- Forks 'n' threads. Waits until those threads have finished. Each thread
-- runs the supplied function given its thread ID in the range [0..n).
--
forkThreads :: Int -> (Int -> IO ()) -> IO ()
forkThreads n work = do
  -- Fork the threads and create a list of the MVars which
  -- per thread tell whether the work has finished.
  finishVars <- mapM work' [0 .. n - 1]
  -- Wait on all MVars
  mapM_ takeMVar finishVars
  where
    work' :: Int -> IO (MVar ())
    work' index = do
      var <- newEmptyMVar
      _   <- forkOn index (work index >> putMVar var ())
      return var

-- Checks whether 'value' has the expected hash.
--
checkHash :: ByteString -> String -> Bool
checkHash expected value = expected == hash (B8.pack value)
