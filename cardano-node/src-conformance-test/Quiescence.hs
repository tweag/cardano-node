{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Lock-step synchronisation between the point schedule and the NUT.
--
-- The conformance tests are order-based: they assume (as under IOSim) that the
-- node has fully reacted to one tick of the point schedule before the next is
-- dispatched. But under IO, we actually need to wait in wall-clock time for this
-- precondition to hold!
--
-- Technically under black-box testing, this is impossible. However, since we
-- control all other nodes in the environment we have a pretty good proxy: just wait
-- for all of them to stop doing things. The argument is that the NUT might
-- receive a message from the point schedule which causes it to react. It might
-- change its tip (which we can detect directly), or it might issue a ChainSync
-- or BlockFetch request to one of our controlled nodes.
--
-- This module provides some custom tracers which can be added to the
-- PeerSimulator for tracking whenever a CS/BF protocol gets hit.
--
-- Our servers alone cannot tell "done" apart from "quietly busy": The NUT
-- may legitimately leave a server in 'ClientAgency' for a long time. So the
-- NUT is settled when:
--
--   * no server is 'Busy' or 'Stale', i.e. we are not in the middle of
--     answering a request; and
--   * neither the servers nor the tip have changed for some time.
module Quiescence
  ( Quiescence
  , newQuiescence
  , quiescenceTracer
  , quiescenceSchedulerTracer
  , waitForQuiescence
  ) where

import Data.Maybe (fromMaybe)
import           Control.Monad (unless)
import           Control.Tracer (Tracer (..))
import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import           GHC.Generics (Generic)
import           NoThunks.Class (NoThunks)

import           Ouroboros.Consensus.Util.IOLike (DiffTime, IOLike, Time,
                   MonadDelay (..), MonadMonotonicTime (..),
                   MonadSTM (..), StrictTVar, diffTime,
                   modifyTVar, newTVarIO, readTVar, readTVarIO, writeTVar)

import           Test.Consensus.PeerSimulator.Trace
import           Test.Consensus.PointSchedule.Peers (Peer (..), PeerId)
import           Test.Consensus.PointSchedule.NodeState (NodeState)

data Protocol = ChainSync | BlockFetch
  deriving (Eq, Ord, Show, Generic, NoThunks)

data ServerState
  = Busy  -- ^ The server is handling a request from the NUT.
  | Blocked  -- ^ The server cannot respond to a request; the NUT is thus blocked on the server.
  | Idle  -- ^ The server is idle, and ready to respond to a request from the NUT at any time.
  | Stale  -- ^ A new tick has woken up a 'Blocked' server and we don't yet know what state it's in.
  deriving (Eq, Show, Generic, NoThunks)

data Quiescence m = Quiescence
  { qStates :: StrictTVar m (Map (PeerId, Protocol) ServerState)
    -- | Bumped on every state change, to detect activity during the
    -- confirming round trip.
  , qEvents :: StrictTVar m Int
  }

newQuiescence :: IOLike m => m (Quiescence m)
newQuiescence =
  Quiescence
    <$> newTVarIO M.empty
    <*> newTVarIO 0

getTraceEvent
    :: TraceEvent blk
    -> Maybe ((PeerId, Protocol), TraceScheduledServerHandlerEvent (NodeState blk) blk)
getTraceEvent (TraceScheduledChainSyncServerEvent pid (TraceHandlerEventCS ev)) =
  Just ((pid, ChainSync), ev)
getTraceEvent (TraceScheduledBlockFetchServerEvent pid (TraceHandlerEventBF ev)) =
  Just ((pid, BlockFetch), ev)
getTraceEvent _ = Nothing

-- | To be passed to 'makePeerSimulatorResources', to observe the servers.
quiescenceTracer :: IOLike m => Quiescence m -> Tracer m (TraceEvent blk)
quiescenceTracer Quiescence{qStates, qEvents} = Tracer $ \ev -> fromMaybe (pure ()) $ do
  (pid, handlerEv) <- getTraceEvent ev
  pure $ atomically $ do
    modifyTVar qStates $ M.insert pid $ case handlerEv of
        TraceHandling {} -> Busy
        TraceRestarting {} -> Blocked
        TraceDoneHandling {} -> Idle
    modifyTVar qEvents (+ 1)

-- | Once a tick awakens a peer, we no longer know what its protocols are
-- doing. This tracer is intended to be passed to 'runScheduler'.
quiescenceSchedulerTracer :: IOLike m => Quiescence m -> Tracer m (TraceSchedulerEvent blk)
quiescenceSchedulerTracer Quiescence {qStates, qEvents} = Tracer $ \case
  TraceNewTick _ _ (Peer pid _) _ _ _ -> atomically $ do
    states <- readTVar qStates
    let isWoken (pid', _) st = pid' == pid && st == Blocked
        woken = M.filterWithKey isWoken states
    unless (M.null woken) $ do
      writeTVar qStates $ (Stale <$ woken) <> states
      modifyTVar qEvents (+ 1)
  _ -> pure ()

-- | Block until all activity in the environment has settled. That is, until
-- the NUT has stopped communicating with the blockfetch or chainsync protocols
-- on any of the simulated peers.
waitForQuiescence :: forall a. Eq a => Quiescence IO -> IO a -> IO a
waitForQuiescence Quiescence {qStates, qEvents} roundTrip = do
  statesAtStart <- readTVarIO qStates
  eventsAtStart <- readTVarIO qEvents
  now <- getMonotonicTime
  baseline@(events, _) <- observe
  let reacting =
        any (`elem` [Busy, Stale]) statesAtStart || events /= eventsAtStart
  settle (if reacting then longQuiet else shortQuiet) now baseline
  where
    -- Wait for @roundTrip@ to settle for @dur@ time after @start@. Any change
    -- restarts the timer and forces a long quiet period, since the NUT may
    -- have follow-up work that is not immediately visible.
    settle :: DiffTime -> Time -> (Int, a) -> IO a
    settle dur start prev = do
      before <- getMonotonicTime
      cur <- observe
      after <- getMonotonicTime
      let pace = threadDelay $ max 0 $ pollInterval - diffTime after before
      -- Check if we are in a settled state.
      case cur == prev of
        True ->
          -- If so, have we waited long enough? If yes, return the most recent
          -- result. If no, continue waiting.
          case diffTime after start >= dur of
            True -> pure $ snd cur
            False -> do
              pace
              settle dur start cur
        False -> do
          -- Something changed! Start a new @longQuiet@ window beginning now.
          pace
          settle longQuiet after cur

    -- Wait for the environment to be idle, then sample the event count and
    -- tip.
    observe :: IO (Int, a)
    observe = do
      -- Wait for the simulated peers to settle...
      atomically $ do
        states <- readTVar qStates
        check $ all (`elem` [Blocked, Idle]) states
      tip <- roundTrip
      events <- readTVarIO qEvents
      pure (events, tip)

    shortQuiet, longQuiet, pollInterval :: DiffTime
    shortQuiet = 0.02
    longQuiet = 0.05
    pollInterval = 0.01

