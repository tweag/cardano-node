{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeApplications #-}

module Main (main) where

import           Control.Applicative (asum)
import           Control.Monad (guard)
import           Control.Monad.Trans (lift)
import           Control.Monad.Trans.Maybe (MaybeT(..), runMaybeT)
import           Data.Aeson (encode)
import qualified Data.ByteString.Lazy.Char8 as BSL
import           Data.Foldable (find, traverse_)
import           Options.Applicative (CompletionResult (execCompletion), Parser, ParserInfo,
                   ParserResult (CompletionInvoked, Failure, Success), argument, auto, command,
                   defaultPrefs, eitherReader, execParserPure, fullDesc, header, help, helper,
                   info, long, metavar, optional, option, progDesc, renderFailure,
                   showDefault, strOption, value, subparser, (<**>))
import           System.Environment (getArgs)
import           System.Exit (exitFailure, exitSuccess)
import           System.IO (hPutStrLn, stderr)
import           Text.Read (readMaybe)

import           Test.Consensus.Genesis.Setup (AdjustMaxSize (..), ConformanceTest (..))
import           Test.Consensus.Genesis.TestSuite (at, getTest, keyName, suiteKeys)
import qualified Test.Consensus.PeerSimulator.Tests.Rollback as All
import           Test.Consensus.Serialize (ReifiedTestCase (..), Seed (..))
import           Test.QuickCheck.Exception (isDiscard)
import           Test.QuickCheck.Gen (unGen)
import           Test.QuickCheck.Random (newQCGen)
import           Test.Util.TestBlock (TestBlock)
import           Control.Exception (SomeException, evaluate, throwIO, try)

data Command
  = ListClasses
  | Generate GenerateOpts

data GenerateOpts = GenerateOpts
  { genSeed   :: Maybe Seed
  , genOutput :: Maybe FilePath
  , genSize   :: Int
  , genKey    :: All.TestKey
  }

parseKey :: String -> Either String All.TestKey
parseKey s = maybe (Left $ "Unknown test class: " <> s) Right $
  find ((== s) . keyName) allKeys

parseSeed :: String -> Either String Seed
parseSeed s = maybe (Left $ "Invalid seed: " <> s) (Right . Seed) $ readMaybe s

generateP :: Parser GenerateOpts
generateP = GenerateOpts
  <$> optional (option (eitherReader parseSeed)
        (mconcat
          [ long "seed"
          , metavar "SEED"
          , help "Seed for test case generation"
          ]))
  <*> optional (strOption
        (mconcat
          [ long "output"
          , metavar "FILE"
          , help "Output file"
          ]))
  <*> option auto
        (mconcat
          [ long "size"
          , metavar "SIZE"
          , value 100
          , showDefault
          , help "Size parameter for test case generation"
          ])
  <*> argument (eitherReader parseKey)
        (mconcat
          [ metavar "CLASS"
          , help "Test class, as given by `list-classes`"
          ])

options :: ParserInfo Command
options =
  info
    (commandP <**> helper)
    ( mconcat
        [ fullDesc
        , progDesc "Generate conformance tests"
        , header "conformance-test-gen - A conformance test generator"
        ]
    )

commandP :: Parser Command
commandP =
  subparser
    ( command
        "list-classes"
        ( info
            (pure ListClasses)
            (progDesc "List available conformance test keys")
        )
    <> command
        "generate"
        ( info
            (Generate <$> generateP <**> helper)
            (progDesc "Generate a serialized conformance test case")
        )
    )

parseOptions :: [String] -> IO Command
parseOptions args =
  case execParserPure defaultPrefs options args of
    Success cmd -> pure cmd
    Failure failure -> do
      let (msg, _) = renderFailure failure "conformance-test-gen"
      hPutStrLn stderr msg
      exitFailure
    CompletionInvoked compl -> do
      msg <- execCompletion compl "conformance-test-gen"
      putStr msg
      exitSuccess

main :: IO ()
main = do
  cmd <- getArgs >>= parseOptions
  case cmd of
    ListClasses -> traverse_ (putStrLn . keyName) allKeys
    Generate opts -> do
      let key = genKey opts
          ct = getTest $ at (All.testSuite @TestBlock) key
          size = genSize opts
      seed <- case genSeed opts of
        Just s -> do
          generatorAccepts ct size s >>= \case
            True -> pure s
            False -> do
              hPutStrLn stderr $ unwords
                [ "The generator for"
                , keyName key
                , "discards explicitly-given seed"
                , show s
                ]
              exitFailure
        Nothing -> findSeed ct size
      let rtc = ReifiedTestCase
            { rtcTestKey = key
            , rtcTestVersion = ctVersion ct
            , rtcShrinkIndex = mempty
            , rtcSize = size
            , rtcSeed = seed
            }
      maybe BSL.putStrLn BSL.writeFile (genOutput opts) $ encode rtc


-- | Find a seed that isn't discarded by the given test.
findSeed
  :: ConformanceTest TestBlock ()
  -> Int  -- ^ Size parameter
  -> IO Seed
findSeed ct size = do
  let maxAttempts = 1000

  res <-
    runMaybeT $ asum $ replicate maxAttempts $ do
      candidate <- lift $ fmap Seed newQCGen
      guard =<< lift (generatorAccepts ct size candidate)
      pure candidate

  case res of
    Just seed -> pure seed
    Nothing -> do
      hPutStrLn stderr $ unwords
        [ "No accepted seed found after"
        , show maxAttempts
        , "attempts."
        ]
      exitFailure


-- | Whether the test's generator produces a test case for the given seed,
-- rather than calling QuickCheck's 'discard'.
generatorAccepts :: ConformanceTest TestBlock () -> Int -> Seed -> IO Bool
generatorAccepts ct size (Seed seed) = do
  let AdjustMaxSize adjustMaxSize = ctAdjustMaxSize ct
  res <- try @SomeException $ evaluate $
           unGen (ctGenerator ct) seed $
             adjustMaxSize size
  case res of
    Right _ -> pure True
    Left e
      | isDiscard e -> pure False
      | otherwise -> throwIO e

allKeys :: [All.TestKey]
allKeys = suiteKeys $ All.testSuite @TestBlock

