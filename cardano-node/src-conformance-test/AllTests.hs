{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}

module AllTests where

import           Data.Aeson (ToJSON, FromJSON)
import           GHC.Generics
import           Ouroboros.Consensus.Block (GetHeader, HasHeader)
import           Test.Consensus.Genesis.Setup.GenChains (IssueTestBlock)
import           Test.Consensus.Genesis.TestSuite
import qualified Test.Consensus.PeerSimulator.Tests.Rollback as Rollback

data TestKey
  = Rollback !Rollback.TestKey
  deriving stock (Show, Eq, Ord, Generic)
  deriving SmallKey via Generically TestKey
  deriving (ToJSON, FromJSON) via WrappedKeyType TestKey

instance KeyType TestKey where
  toKey = \case
    Rollback k -> superKey "Rollback" k

-- | The test suite containing all conformance tests.
testSuite ::
  ( GetHeader blk
  , HasHeader blk
  , IssueTestBlock blk
  , Ord blk
  ) => TestSuite blk TestKey ()
testSuite = mkTestSuite $ \case
  Rollback k -> at Rollback.testSuite k

