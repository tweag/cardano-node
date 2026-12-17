{-# OPTIONS_GHC -Wno-orphans #-}

{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeSynonymInstances #-}

module Main (main) where

import           Control.Monad (unless)
import           Data.Aeson (eitherDecode)
import           Data.Aeson.Encode.Pretty (encodePretty)
import qualified Data.ByteString.Lazy as BS
import           Data.Foldable (fold)
import           Data.Ord (comparing)
import qualified ExitCodes as Exit
import           Options.Applicative
import           System.Environment (getArgs)
import           System.IO (hPutStr, hPutStrLn, stderr)

import           Cardano.Protocol.Crypto (StandardCrypto)
import           Ouroboros.Consensus.Block (blockPoint)
import           Ouroboros.Consensus.Cardano (CardanoBlock)
import           Ouroboros.Consensus.Cardano.Condense ()
import           Ouroboros.Consensus.Shelley.Ledger.SupportsProtocol ()

import           IssueTestBlock ()

import           StateViewUnavailable (handleStateViewUnavailable,
                   makeConformanceShrinkTree)
import           Test.Consensus.BlockTree (prettyBlockTree)
import           Test.Consensus.Genesis.Setup (AdjustMaxSize (..), ConformanceTest (..))
import qualified Test.Consensus.Genesis.ShrinkIndex as Ix
import           Test.Consensus.Genesis.ShrinkIndex (ShrinkIndex, path)
import           Test.Consensus.Genesis.TestSuite (at, getTest)
import qualified Test.Consensus.Genesis.TestSuite.All as All
import           Test.Consensus.OrphanInstances ()
import           Test.Consensus.PointSchedule (GenesisTest (..), GenesisTestFull,
                   PointSchedule (..))
import           Test.Consensus.PointSchedule.Peers (Peer (..), peersList)
import           Test.Consensus.PointSchedule.SinglePeer (SchedulePoint (..))
import           Test.Consensus.Serialize (ReifiedTestCase (..), Seed (..))
import           Test.QuickCheck (Args (..), stdArgs)
import           Test.QuickCheck.Gen (unGen)

-- | Required by 'All.testSuite'. Duplicated from @conformance-test-runner@.
-- TODO: move to a shared location.
instance Ord (CardanoBlock StandardCrypto) where
  compare = comparing blockPoint

nameString, versionString :: String
nameString    = "conformance-test-viewer"
versionString = "v0.0"



data Options = Options
  { optInputPath    :: Maybe FilePath -- ^ Where to read input (default stdin)
  , optShrinkIndex  :: Maybe ShrinkIndex -- ^ Which shrink of the input to analyze
  , optOutputPath   :: Maybe FilePath -- ^ Where to write output (default stdout)
  }

options :: ParserInfo Options
options = info
  (optionParser <**> helper <**> simpleVersioner versionString) $
  mconcat
    [ fullDesc
    , progDesc "A tool for viewing shrunken test cases."
    , header "viewer - a conformance test viewer"
    ]

optionParser :: Parser Options
optionParser = Options
  <$> (optional $ argument str
    (mconcat
        [ metavar "FILE_PATH"
        , help "File path for the test case file (JSON); defaults to stdin"
        ]))
  <*> (optional $ fmap path $ option auto
    (mconcat
        [ long "shrink-index"
        , short 'i'
        , metavar "SHRINK_INDEX"
        , help "An index pointing to a shrunk test case"
        ]))
  <*> (optional $ option str
    (long "output" <> mconcat
        [ metavar "FILE_PATH"
        , help "File path for writing output"
        ]))



main :: IO ()
main = flip handleStateViewUnavailable (do
    hPutStrLn stderr "The test's shrinker inspected the StateView, which is unavailable"
    Exit.exitWithStatus Exit.InternalError) $ do
  args <- getArgs
  opts <- getOptions args

  input <- maybe BS.getContents BS.readFile $ optInputPath opts
  rtc <- case eitherDecode @(ReifiedTestCase All.TestKey) input of
    Left err -> do
      hPutStrLn stderr $ "Failed to parse input test: " <> err
      Exit.exitWithStatus Exit.BadUsage
    Right rtc' -> pure rtc'

  let ct :: ConformanceTest (CardanoBlock StandardCrypto)
      ct = getTest $ at All.testSuite (rtcTestKey rtc)

  unless (rtcTestVersion rtc == ctVersion ct) $ do
    hPutStrLn stderr $ mconcat
      [ "Test version mismatch for "
      , show $ rtcTestKey rtc
      , ": test file has "
      , show $ rtcTestVersion rtc
      , ", but the viewer has "
      , show $ ctVersion ct
      , ". Try generating a new test file."
      ]
    Exit.exitWithStatus Exit.BadUsage

  -- Deterministically regenerate the test case from the seed, exactly
  -- as the runner does.
  let Seed seed = rtcSeed rtc
      AdjustMaxSize adjustMaxSize = ctAdjustMaxSize ct
      chain0 = unGen (ctGenerator ct) seed $ adjustMaxSize $ rtcSize rtc
      tree = makeConformanceShrinkTree ct chain0

  -- The given shrink index is relative to the one already in the test file.
  let shrinkIndex = rtcShrinkIndex rtc <> fold (optShrinkIndex opts)
  chain <- case Ix.lookup shrinkIndex tree of
    Nothing -> do
      hPutStrLn stderr "Descendant does not exist. :("
      Exit.exitWithStatus Exit.BadUsage
    Just chain' -> pure chain'

  -- Written to stderr so stdout stays pipeable JSON.
  hPutStr stderr $ unlines $ prettyChain chain

  let bytes = encodePretty rtc { rtcShrinkIndex = shrinkIndex }
  case optOutputPath opts of
    Nothing -> BS.putStr bytes >> putStrLn ""
    Just oPath -> BS.writeFile oPath bytes



-- | Parse command line options
getOptions :: [String] -> IO Options
getOptions args = do
  case execParserPure defaultPrefs options args of
    Success opts -> pure opts
    Failure failure -> do
      let (msg, _) = renderFailure failure nameString
      hPutStrLn stderr msg
      Exit.exitWithStatus Exit.BadUsage
    CompletionInvoked compl -> do
      execCompletion compl nameString >>= putStr
      Exit.exitWithStatus Exit.Success


-- | Render the block tree and point schedule of a test case.
--
-- 'prettyPointSchedule' requires 'CondenseList' / 'Terse' instances which
-- only exist for 'TestBlock', so we print blocks via their 'blockPoint'.
prettyChain :: GenesisTestFull (CardanoBlock StandardCrypto) -> [String]
prettyChain GenesisTest {gtBlockTree, gtSchedule} =
  [ "Block tree:" ]
  ++ fmap ("  " <>) (prettyBlockTree gtBlockTree)
  ++ [ "Point schedule:"
     , "  start order: " <> show (psStartOrder gtSchedule)
     , "  min end time: " <> show (psMinEndTime gtSchedule)
     ]
  ++ concatMap prettyPeer (peersList $ psSchedule gtSchedule)
  where
    prettyPeer (Peer pid sched) =
      ("  " <> show pid <> ":")
        : fmap (\(t, sp) -> "    " <> show t <> "  " <> prettyPoint sp) sched
    prettyPoint sp = case sp of
      ScheduleTipPoint b    -> "TP " <> prettyBlock b
      ScheduleHeaderPoint b -> "HP " <> prettyBlock b
      ScheduleBlockPoint b  -> "BP " <> prettyBlock b
    prettyBlock = show . fmap blockPoint
