{-# OPTIONS_GHC -Wno-missing-fields #-}
{-# OPTIONS_GHC -Wno-orphans        #-}
{-# OPTIONS_GHC -Wno-unused-matches #-}


{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Main (main) where

import           Cardano.Node.Configuration.POM (defaultPartialNodeConfiguration,
                   makeNodeConfiguration, ncProtocolConfig, parseNodeConfigurationFP)
import           Cardano.Node.Protocol.Cardano (mkCardanoProtocolParams)
import           Cardano.Node.Run ()
import           Cardano.Node.Types (ConfigYamlFilePath (..), NodeProtocolConfiguration (..))
import           Cardano.Protocol.Crypto (StandardCrypto)
import           Ouroboros.Consensus.Block (GetHeader (getHeader), Header, blockPoint)
import           Data.Ord (comparing)
import           Ouroboros.Consensus.Cardano (CardanoBlock)
import           IssueTestBlock ()
import           Ouroboros.Consensus.Cardano.Node (CardanoProtocolParams, protocolInfoCardano)
import           Ouroboros.Consensus.Config (topLevelConfigBlock, topLevelConfigCodec,
                   topLevelConfigStorage)
import           Ouroboros.Consensus.Config.SecurityParam (SecurityParam (..))
import           Cardano.Ledger.BaseTypes (unNonZero)
import           Ouroboros.Consensus.Config.SupportsNode (ConfigSupportsNode, getNetworkMagic)
import           Ouroboros.Consensus.Ledger.SupportsProtocol (LedgerSupportsProtocol)
import           Ouroboros.Consensus.MiniProtocol.ChainSync.Client.State
                   (ChainSyncClientHandleCollection (cschcMap))
import           Ouroboros.Consensus.Node (ProtocolInfo (pInfoConfig))
import           Ouroboros.Consensus.Node.InitStorage (nodeImmutableDbChunkInfo)
import           Ouroboros.Consensus.Node.NetworkProtocolVersion (SupportedNetworkProtocolVersion)
import           Ouroboros.Consensus.Node.Run (SerialiseNodeToNodeConstraints)
import           Ouroboros.Consensus.Storage.ChainDB.API (ChainDB (ChainDB, getCurrentChain))
import           Ouroboros.Consensus.Util.IOLike (MonadAsync (async, uninterruptibleCancel),
                   MonadCatch (try), MonadDelay (threadDelay), MonadSTM (atomically, retry),
                   SomeException, newTVarIO, readTVar)
import           Control.Exception (displayException)
import qualified Ouroboros.Network.AnchoredFragment as AF
import           Ouroboros.Network.Block (Tip (Tip, TipGenesis))
import           Ouroboros.Network.PeerSelection.LedgerPeers (RelayAccessPoint (..))
import           Ouroboros.Network.PeerSelection.RelayAccessPoint (PortNumber)
import           Ouroboros.Network.Util.ShowProxy (ShowProxy)

import           Control.Error.Util (hoistEither)
import           Control.Monad (unless)
import           Control.Monad.Trans.Class (lift)
import           Control.Monad.Trans.Except
import           Control.Tracer (Tracer (..), nullTracer, traceWith)
import           Data.Aeson (Value, eitherDecodeFileStrict, encodeFile, object, (.=))
import           Data.Foldable
import           Data.Functor ((<&>))
import qualified Data.List.NonEmpty as NonEmpty
import           Data.Map (Map)
import qualified Data.Map as M
import qualified Data.Map.Merge.Lazy as M
import           Data.Maybe (isNothing)
import           Data.Set (Set)
import qualified Data.Set as S
import           Data.Traversable
import qualified Network.Socket as Socket
import           Options
import           System.Environment (getArgs)
import           System.IO (hPutStrLn, stderr)

import           Test.Consensus.BlockTree (prettyBlockTree)
import           Test.Consensus.Genesis.Setup (AdjustMaxSize (..), ConformanceTest (..))
import           Test.Consensus.Genesis.Setup.GenChains
import           Test.Consensus.Genesis.TestSuite (at, getTest)
import qualified Test.Consensus.Genesis.TestSuite.All as All
import           Test.Consensus.Serialize (ReifiedTestCase (..), Seed (..))
import           Test.Consensus.OrphanInstances ()
import           Test.Consensus.PeerSimulator.Config ()
import           Test.Consensus.PeerSimulator.NodeLifecycle
import           Test.Consensus.PeerSimulator.Resources (PeerSimulatorResources (..),
                   makePeerSimulatorResources)
import           Test.Consensus.PeerSimulator.Run
import           Test.Consensus.PeerSimulator.StateView
import           Test.Consensus.PeerSimulator.Trace
import           Test.Consensus.PointSchedule
import           Test.Consensus.PointSchedule.Peers (PeerId (..), getPeerIds)
import           Test.QuickCheck (Args (..), Property, isSuccess,
                   quickCheckWithResult, stdArgs)
import           Test.QuickCheck.Gen (unGen)

import           ExitCodes
import           Query
import           Server (run)
import           StateViewUnavailable (handleStateViewUnavailable,
                   makeConformanceShrinkTree)
import qualified Test.Consensus.Genesis.ShrinkIndex as Ix
import           Test.Consensus.Genesis.ShrinkIndex (ShrinkIndex, ShrinkTree)

-- | Required by 'All.testSuite'. Blocks are ordered by their point
-- (slot, then hash), which is consistent with block identity.
instance Ord (CardanoBlock StandardCrypto) where
  compare = comparing blockPoint

instance HasPointScheduleTestParams (CardanoBlock StandardCrypto) where
  data ProtocolInfoArgs (CardanoBlock StandardCrypto) = CardanoInfoArgs (CardanoProtocolParams StandardCrypto)
  mkProtocolInfo _ _ _ (CardanoInfoArgs args) = fst $ protocolInfoCardano @_ @IO args
  getProtocolInfoArgs = fmap (CardanoInfoArgs . either (error . mappend "getProtocolInfoArgs: ") id) $ runExceptT $ do
    -- Here we can point to a custom configuration file if we want to, but for now we just use the default one.
    pnc <- lift $ parseNodeConfigurationFP (Just $ ConfigYamlFilePath "configuration/cardano/mainnet-config.yaml")
    nc <- hoistEither $ makeNodeConfiguration $ defaultPartialNodeConfiguration <> pnc
    let NodeProtocolConfigurationCardano byronConfig shelleyConfig alonzoConfig conwayConfig hardforkConfig checkpointsConfig = ncProtocolConfig nc
    withExceptT show $ mkCardanoProtocolParams
      byronConfig shelleyConfig alonzoConfig conwayConfig hardforkConfig checkpointsConfig Nothing
  getChunkInfoFromTopLevelConfig = nodeImmutableDbChunkInfo . topLevelConfigStorage

data TestResult = TestSuccess | TestFailure deriving (Eq, Ord, Show, Enum, Bounded)

-- | This function makes implicit reference to the fact that 'ExitCodes.Success'
-- is defined as the empty status flag pattern.
testResultToFlag :: TestResult -> Set StatusFlag
testResultToFlag result = case result of
  TestFailure -> S.singleton TestFailed
  TestSuccess -> mempty

boolToTestResult :: Bool -> TestResult
boolToTestResult True = TestSuccess
boolToTestResult False = TestFailure

-- | A 'ShrinkIndex' signaling whether shrinking should proceed.
data ContinuationIndex = ContinueShrinkingWith ShrinkIndex
                       | ShrinkNoMore ShrinkIndex
                       deriving (Eq, Ord, Show)

-- | Try to get the following index from the updating function to continue
-- shrinking. On failure, signal the end of shrinking and apply the given
-- transformation to the input index.
tryContinueIndex :: (ShrinkIndex -> Maybe ShrinkIndex) -- ^ Updating function.
                 -> (ShrinkIndex -> ShrinkIndex) -- ^ Failed update index transformation.
                 -> ShrinkIndex
                 -> ContinuationIndex
tryContinueIndex upd f ix = case upd ix of
  Nothing -> ShrinkNoMore $ f ix
  Just ix' -> ContinueShrinkingWith ix'

-- | Update a 'ShrinkIndex' according to the 'TestResult' and signal if
-- shrinking should proceed. The index under test is @base <> rel@, where
-- @base@ is the shrink index stored in the test file and @rel@ is the index
-- given on the command line.
-- POSTCONDITION: A 'ContinueShrinkingWith' index is relative to @base@; a
-- 'ShrinkNoMore' index is absolute.
indexUpdate :: TestResult
            -> ShrinkTree a
            -> ShrinkIndex -- ^ Base index (from the test file).
            -> ShrinkIndex -- ^ Index relative to the base.
            -> ContinuationIndex
indexUpdate res tree base rel = absolutize $ case res of
  TestSuccess
    -- A (global) test pass at the base.
    | rel == mempty -> ShrinkNoMore mempty
    -- A (local) test pass, i.e. shrunk input is not a property counterexample.
    -- If sibling nodes have been exhausted, rollback to the parent index.
    | otherwise -> tryContinueIndex (relative Ix.succ) (fold . Ix.parent) rel
  -- When the test fails, try to stretch.
  TestFailure -> tryContinueIndex (relative Ix.stretch) id rel
 where
  -- Lift a tree operation on absolute indices to one on indices relative to
  -- the base. 'Ix.succ' and 'Ix.stretch' only modify the tail of a non-empty
  -- @rel@ (or extend it), so their results always lie within the base's
  -- subtree.
  relative f r = f tree (base <> r) <&> \ix ->
    case Ix.stripPrefix base ix of
      Just r' -> r'
      Nothing -> error $ mconcat
        [ "indexUpdate: impossible! "
        , show ix
        , " escaped the subtree at "
        , show base
        ]
  absolutize = \case
    ShrinkNoMore r -> ShrinkNoMore $ base <> r
    cont -> cont

buildPeerMap :: SimPeerPort -> PointSchedule blk -> Map PeerId PortNumber
buildPeerMap firstPort = M.fromList . flip zip [getSimPeerPort firstPort ..] . getPeerIds . psSchedule

toRelayAP :: PortNumber -> RelayAccessPoint
toRelayAP = RelayAccessAddress $ read "127.0.0.1"

makeTopology :: Foldable t => t PortNumber -> Value
makeTopology ports = object
  [ "localRoots" .=
      [ object
        [ "accessPoints" .= fmap toRelayAP (toList ports)
        , "advertise" .= True
        , "valency" .= num_peers
        , "warmValency" .= (num_peers + 1)
        , "diffusionMode" .= id @String "InitiatorAndResponder"
        ]
      ]
  , "useLedgerAfterSlot" .= id @Int (-1)
  , "publicRoots" .= id @[()] []
  , "bootstrapPeers" .= Nothing @String
  ]
  -- NetworkTopology
  --   { localRootPeersGroups =
  --       LocalRootPeersGroups $
  --         pure $
  --           LocalRootPeersGroup
  --             { localRoots =
  --                 RootConfig
  --                   { rootAccessPoints = fmap toRelayAP $ toList ports
  --                   , rootAdvertise = DoAdvertisePeer -- is this the right value?
  --                   }
  --             , hotValency = coerce num_peers
  --             , warmValency = coerce $ num_peers + 1
  --             , rootDiffusionMode = InitiatorOnlyDiffusionMode -- is this the right value?
  --             , extraFlags = ()
  --             }
  --   , publicRootPeers = []
  --   , useLedgerPeers = DontUseLedgerPeers -- is this the right value?
  --   , peerSnapshotPath = Nothing
  --   , extraConfig = ()
  --   }
 where
  num_peers = length ports

main :: IO ()
main = flip handleStateViewUnavailable (do
    hPutStrLn stderr "The test's shrinker inspected the StateView, which is unavailable"
    exitWithStatus InternalError) $ do
  args <- getArgs
  opts <- parseOptions args

  rtc <- eitherDecodeFileStrict @(ReifiedTestCase All.TestKey) (optTestFile opts) >>= \case
    Left err -> do
      hPutStrLn stderr $ "Failed to parse test file: " <> err
      exitWithStatus BadUsage
    Right rtc' -> pure rtc'

  let ct = getTest $ at All.testSuite $ rtcTestKey rtc

  -- The seed only reproduces the intended test case if the generator hasn't
  -- changed since the test file was produced.
  unless (rtcTestVersion rtc == ctVersion ct) $ do
    hPutStrLn stderr $ mconcat
      [ "Test version mismatch for "
      , show $ rtcTestKey rtc
      , ": test file has "
      , show $ rtcTestVersion rtc
      , ", but the runner has "
      , show $ ctVersion ct
      , ". Try generating a new test file."
      ]
    exitWithStatus BadUsage

  -- Deterministically generate the test case from the serialized seed, using
  -- the test's adjustment of QuickCheck's default maximum size.
  let Seed seed = rtcSeed rtc
      AdjustMaxSize adjustMaxSize = ctAdjustMaxSize ct
      chain0 = unGen (ctGenerator ct) seed $ adjustMaxSize $ rtcSize rtc

  let tree = makeConformanceShrinkTree ct chain0
      inputIndex = optShrinkIndex opts
  -- Note that both no index and the empty index must
  -- return the original chain. See [NOTE: shrink-index-properties]

  -- The test file may already carry a shrink index ('rtcShrinkIndex'); the
  -- command-line @inputIndex@ is relative to it.
  let baseIndex = rtcShrinkIndex rtc
      relIndex = fold inputIndex
  chain <- case Ix.lookup (baseIndex <> relIndex) tree of
    Nothing -> do
      hPutStrLn stderr "Incorrect shrink index"
      exitWithStatus BadUsage
    Just chain' -> pure chain'

  res <-
    try @_ @SomeException $
      runServer @(CardanoBlock StandardCrypto)
        (optNutPort opts)
        (optSimPeerPort opts)
        (optOutputTopologyFile opts)
        (ctProperty ct)
        chain
  case res of
    Left err -> do
      hPutStrLn stderr $ "conformance-test-runner: internal error: " <> displayException err
      exitWithStatus InternalError
    Right testRes -> do
      mightContinueShrinking <- case indexUpdate testRes tree baseIndex relIndex of
        ContinueShrinkingWith ix -> do
          print ix
          pure $ S.singleton ContinueShrinking
        -- This following case includes a minimal counterexample being found or
        -- a global test success. A check for the latter case is needed to
        -- account for the edge case were the root node is a minimal
        -- counterexample.
        ShrinkNoMore ix -> do
          let isGlobalSuccess =
                testRes == TestSuccess &&
                 (isNothing inputIndex || inputIndex == Just mempty)
          case (not isGlobalSuccess, Ix.lookup ix tree) of
            (True, Just minimalChain) -> do
              putStrLn "Minimal counterexample:"
              putStrLn $ unlines $ prettyBlockTree $ gtBlockTree minimalChain
              for_ (optMinimalTestOutput opts) $ \minimalTestFilePath ->
                encodeFile minimalTestFilePath $ rtc { rtcShrinkIndex = ix }
            _ -> pure ()
          pure mempty
      exitWithStatus . Flags $ testResultToFlag testRes <> mightContinueShrinking

zipMaps :: Ord k => Map k a -> Map k b -> Map k (a, b)
zipMaps = M.merge M.dropMissing M.dropMissing $ M.zipWithMatched $ const (,)

runServer ::
  forall blk.
  ( ConfigSupportsNode blk
  , Eq blk
  , HasPointScheduleTestParams blk
  , LedgerSupportsProtocol blk
  , SerialiseNodeToNodeConstraints blk
  , ShowProxy blk
  , ShowProxy (Header blk)
  , SupportedNetworkProtocolVersion blk
  )
  => NutPort  -- ^ Node-to-node TCP port of the node under test
  -> SimPeerPort  -- ^ Starting port for simulated peers
  -> FilePath  -- ^ File path to output the generated topology file
  -> (GenesisTestFull blk -> StateView blk -> Property)  -- ^ Test property
  -> GenesisTestFull blk
  -> IO TestResult
runServer nutPort firstPort outputTopologyPath prop gt@(GenesisTest {gtSchedule, gtSecurityParam, gtForecastRange, gtGenesisWindow, gtBlockTree}) = do
  let peerMap = buildPeerMap firstPort gtSchedule

  -- Print out the generated block tree so that the person running the test
  -- knows what's going on. We probably don't want to do this in real code.
  Prelude.putStrLn $ unlines $ prettyBlockTree gtBlockTree

  -- Write out the generated topology file.
  encodeFile outputTopologyPath $ makeTopology peerMap

  args <- getProtocolInfoArgs
  let config = pInfoConfig $ mkProtocolInfo gtSecurityParam gtForecastRange gtGenesisWindow args


  -- Make a new peer simulator, and then for each peer in it, spin up a new
  -- ChainSync and BlockFetch server.
  peerSim <-
    makePeerSimulatorResources nullTracer gtBlockTree $
      NonEmpty.fromList $ M.keys peerMap
  peerServers <-
    for (zipMaps peerMap $ psrPeers peerSim) $ \(port, res) -> do
      -- Make a TMVar for the chainsync and blockfetch channels exposed through
      -- the miniprotocols. These get threaded into the server, which will fill
      -- them once the NUT has connected.
      csChannelTMV <- newTVarIO False
      bfChannelTMV <- newTVarIO False

      putStrLn $ "Starting server on " <> show port
      let sockAddr =
            Socket.SockAddrInet port $
              Socket.tupleToHostAddress (127, 0, 0, 1)

      thread <- async $ run (topLevelConfigCodec config) (topLevelConfigBlock config) res csChannelTMV bfChannelTMV sockAddr

      pure ((csChannelTMV, bfChannelTMV), thread)

  -- Now, take each of the resulting TMVars. This blocks until the NUT has
  -- connected to all of our simulated peers.
  atomically $ do
    for_ peerServers $ \((csChanTMV, bfChanTMV), _thread) -> do
      csChan <- readTVar csChanTMV
      bfChan <- readTVar bfChanTMV
      unless (csChan && bfChan) retry

  putStrLn "Connected!"

  -- Build up a fake 'NodeLifecycle' we can pass to the point schedule runner.
  -- We should refactor that code so as to not require this, but this is good
  -- enough for an MVP.
  svts <- defaultStateViewTracers
  let lifecycle =
        NodeLifecycle
          (Just 1000000)
          (const $ pure $ LiveNode
            { lnChainDb = ChainDB
                { getCurrentChain = pure $ AF.Empty AF.AnchorGenesis
                }
            , lnStateTracer = nullTracer
            , lnStateViewTracers = svts
            , lnCopyToImmDb = pure $ error "lnCopyToImmDb"
            , lnPeers = M.keysSet peerMap
            })
          $ const $ pure $ LiveIntervalResult
            { lirPeerResults = []
            , lirActive = mempty
            }

  (_, stateViewTracers) <- runScheduler
    (Tracer $ traceWith nullTracer . TraceSchedulerEvent)
    (cschcMap (psrHandles peerSim))
    gtSchedule
    (psrPeers peerSim)
    lifecycle

  -- Give the NUT a chance to catch up to all the messages coming from the
  -- simulated peers.
  threadDelay 2

  -- Ask the NUT what chain tip it ended up at via node-to-node ChainSync.
  -- Blocks until the tip is received.
  tip <- getRemoteChainTip
    (topLevelConfigCodec config)
    (getNetworkMagic (topLevelConfigBlock config))
    (Socket.SockAddrInet (getNutPort nutPort) $ Socket.tupleToHostAddress (127, 0, 0, 1))
  let tipHash = case tip of
        TipGenesis -> error "Genesis point is not a valid tip for the NUT"
        Tip _ h _  -> h

  -- Reconstruct the "selected chain" that the NUT ended up on. We can do this
  -- as an oracle, because we know what the block tree was. Thus, we can just
  -- check the NUT's tip against every possible branch in the tree.
  --
  -- 'deforestBlockTree' yields fragments anchored at genesis, but test
  -- properties interpret the anchor of 'svSelectedChain' as the NUT's
  -- immutable tip (cf. 'getCurrentChain'). We cannot observe the immutable
  -- tip of a black-box node, so we reconstruct it per the ChainDB invariant:
  -- the current chain holds (at most) the newest @k@ blocks, and is anchored
  -- at the immutable tip.
  let blocks = deforestBlockTree gtBlockTree
      selectedChain =
        AF.anchorNewest (unNonZero $ maxRollbacks gtSecurityParam) $
          blocks M.! tipHash

  -- Finally, build a 'StateView' we can use to evaluate the test's acceptance
  -- criteria.
  results <- svtGetPeerSimulatorResults stateViewTracers
  let sv = StateView
        { svSelectedChain = AF.mapAnchoredFragment getHeader selectedChain
        , svPeerSimulatorResults = results
        , svTipBlock = Just $ either (error "selected chain is empty") id $ AF.head selectedChain
        , svTrace =
            -- 'svTrace' is a trace of what the NUT actually did. Such a thing
            -- makes sense when we observing the internal state of
            -- @cardano-node@ (like the tests were originally designed for),
            -- but much less sense for alternative, black-box implementations.
            -- Thankfully, almost no tests actually inspect this field.
            error "conformance-test can't inspect svTrace"
        }

  -- Kill all of the simulated peers.
  for_ peerServers $ uninterruptibleCancel . snd

  -- Evaluate the test's acceptance criteria.
  qcRes <- quickCheckWithResult stdArgs {maxSuccess = 1, chatty = False} $ prop gt sv
  pure . boolToTestResult $ isSuccess qcRes
