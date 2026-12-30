{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Query
  ( getRemoteChainTip
  ) where

import           Cardano.Node.Run ()
import           Control.Monad (void)
import           Data.Function (fix)
import           Ouroboros.Consensus.Block (CodecConfig, Header, Point, Proxy (Proxy))
import           Ouroboros.Consensus.Network.NodeToNode (Codecs (..))
import qualified Ouroboros.Consensus.Network.NodeToNode as Consensus.N2N
import           Ouroboros.Consensus.Node.NetworkProtocolVersion (SupportedNetworkProtocolVersion)
import           Ouroboros.Consensus.Node.Run (SerialiseNodeToNodeConstraints)
import           Ouroboros.Consensus.Util.IOLike (newEmptyMVar, takeMVar, putMVar, async, StrictMVar)
import           Ouroboros.Network.Block (Tip, StandardHash)
import           Ouroboros.Network.Driver (runPeer)
import           Ouroboros.Network.IOManager (withIOManager)
import           Ouroboros.Network.Magic (NetworkMagic)
import           Ouroboros.Network.Mux (MiniProtocol (..), MiniProtocolCb (..),
                   OuroborosApplication (..), RunMiniProtocol (..))
import qualified Ouroboros.Network.NodeToNode as N2N
import           Ouroboros.Network.PeerSelection.PeerSharing.Codec (decodeRemoteAddress,
                   encodeRemoteAddress)
import           Ouroboros.Network.Protocol.ChainSync.Client (ChainSyncClient (..),
                   ClientStIdle (..), ClientStIntersect (..), chainSyncClientPeer)
import qualified Ouroboros.Network.Snocket as Snocket
import           Ouroboros.Network.Util.ShowProxy (ShowProxy)

import           Control.Tracer (nullTracer)
import qualified Network.Mux as Mux
import qualified Network.Socket as Socket

import           Test.Consensus.OrphanInstances ()
import           Test.Consensus.PeerSimulator.Config ()

import           MiniProtocols (forallVersionsN2N)

-- | Return an 'IO' action which when run, will query the current chain tip of
-- a remote node via the node-to-node (N2N) ChainSync mini-protocol. The
-- returned action will block until the tip is received.
getRemoteChainTip
  :: forall blk.
  ( SerialiseNodeToNodeConstraints blk
  , ShowProxy blk
  , ShowProxy (Header blk)
  , SupportedNetworkProtocolVersion blk
  , StandardHash blk
  )
  => CodecConfig blk
  -> NetworkMagic
  -> Socket.SockAddr
  -> IO (IO (Tip blk))
getRemoteChainTip codecCfg networkMagic nutAddress = do
  sem <- newEmptyMVar
  res <- newEmptyMVar
  withIOManager $ \iocp -> do
    let sn = Snocket.socketSnocket iocp
    void $ async $
      N2N.connectTo sn N2N.nullNetworkConnectTracers
        (forallVersionsN2N (Proxy @blk) networkMagic $ \version blockVersion ->
          let Consensus.N2N.Codecs { cChainSyncCodec } =
                Consensus.N2N.defaultCodecs codecCfg blockVersion encodeRemoteAddress decodeRemoteAddress version
          in OuroborosApplication
              [ MiniProtocol
                  { miniProtocolNum    = N2N.chainSyncMiniProtocolNum
                  , miniProtocolStart  = Mux.StartEagerly
                  , miniProtocolLimits = N2N.chainSyncProtocolLimits N2N.defaultMiniProtocolParameters
                  , miniProtocolRun    = InitiatorProtocolOnly $ MiniProtocolCb $ \_ channel ->
                      runPeer nullTracer cChainSyncCodec channel
                        $ chainSyncClientPeer $ chainSyncGetTip sem res
                  }
              ])
        Nothing
        nutAddress
    pure $ do
      putMVar sem ()
      takeMVar res

-- | An online ChainSync client that returns the server's current chain tip.
-- Fill the @MVar IO ()@ in order to request the current tip, and have it fill
-- the @MVar IO (Tip blk)@.
chainSyncGetTip
  :: StrictMVar IO ()
     -- ^ Timing semaphor. Fill with @()@ to perform a query.
  -> StrictMVar IO (Tip blk)
     -- ^ Output MVar. Set to the current 'Tip' when the timing semaphor is
     -- filled.
  -> ChainSyncClient
       (Header blk)
       (Point blk)
       (Tip blk)
       IO
       forever
chainSyncGetTip sem mvar = ChainSyncClient $ fix $ \loop -> do
  -- Wait until the semaphor is filled.
  takeMVar sem
  let respond tip = ChainSyncClient $ do
        -- Fill the result with the current tip, and then wait until the next
        -- semaphor comes in.
        putMVar mvar tip
        loop
  pure $
    -- Sends @MsgFindIntersect []@ — an intersection request with an empty point
    -- list. Because no intersection with an empty set can exist, the server always
    -- replies immediately with @MsgIntersectNotFound tip@, where @tip@ is its
    -- current chain tip.
    --
    -- @MsgFindIntersect []@ is preferred over @MsgRequestNext@ for this purpose
    -- because @MsgRequestNext@ asks the server to stream the next block, which may
    -- block if the server is already at its tip, and implies we intend to start
    -- syncing. @MsgFindIntersect []@ is semantically a pure tip query and
    -- guarantees an immediate response regardless of the server's state.
    SendMsgFindIntersect [] ClientStIntersect
      { recvMsgIntersectFound    = const respond
      , recvMsgIntersectNotFound = respond
      }

