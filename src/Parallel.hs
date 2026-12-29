module Parallel (inParallel) where

import Control.Concurrent
import Control.Monad (replicateM_)
import Data.List (uncons)

-- | Apply an action to all items, using all processors. The results keep their order.
inParallel :: (a -> IO b) -> [a] -> IO [b]
inParallel action items = do
    slots <- mapM (\item -> (,) item <$> newEmptyMVar) items
    queue <- newMVar slots
    let work = modifyMVar queue (pure . maybe ([], Nothing) (\(next, rest) -> (rest, Just next)) . uncons)
            >>= mapM_ (\(item, slot) -> action item >>= putMVar slot >> work)
    workers <- getNumCapabilities
    replicateM_ workers (forkIO work)
    mapM (takeMVar . snd) slots
