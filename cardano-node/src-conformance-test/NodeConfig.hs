{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Generate per-test configuration for the node under test.
module NodeConfig (writeNodeConfig) where

import           Cardano.Ledger.BaseTypes (unNonZero)
import           IssueTestBlock (ctcConfigDir)
import           Ouroboros.Consensus.Config.SecurityParam (SecurityParam, maxRollbacks)

import           Data.Foldable (for_)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import           System.Directory (copyFile, createDirectoryIfMissing, doesFileExist,
                   listDirectory)
import           System.FilePath ((</>))

-- | Copy the template node configuration into the given directory, patching
-- the Shelley genesis so that the node under test uses the test's 'k'.
writeNodeConfig :: SecurityParam -> FilePath -> IO ()
writeNodeConfig k outDir = do
  createDirectoryIfMissing True outDir
  entries <- listDirectory ctcConfigDir
  for_ entries $ \entry -> do
    let src = ctcConfigDir </> entry
    -- Copy over only the files ('doesFileExist' returns false for directories)
    doesFileExist src >>= \case
      True -> copyFile src $ outDir </> entry
      False -> pure ()

  let kJSON = Aeson.toJSON $ unNonZero $ maxRollbacks k

  -- Shelley-based eras read @k@ from here.
  patchJSON "shelley-genesis.json" $
    KeyMap.insert "securityParam" kJSON

  -- The Cardano 'TopLevelConfig' takes @k@ from the /Byron/ genesis (it only
  -- asserts that it agrees with the Shelley one), so we must patch it too.
  patchJSON "byron-genesis.json" $ \obj ->
    case KeyMap.lookup "protocolConsts" obj of
      Just (Aeson.Object consts) ->
        KeyMap.insert "protocolConsts"
          (Aeson.Object $ KeyMap.insert "k" kJSON consts) obj
      _ -> error "writeNodeConfig: byron-genesis.json has no protocolConsts"

  -- Patching the Byron genesis changes its hash, so unpin it.
  patchJSON "mainnet-config.json" $
    KeyMap.delete "ByronGenesisHash"
  where
    patchJSON :: FilePath -> (Aeson.Object -> Aeson.Object) -> IO ()
    patchJSON file f =
      Aeson.eitherDecodeFileStrict' (ctcConfigDir </> file) >>= \case
        Right (Aeson.Object obj) ->
          Aeson.encodeFile (outDir </> file) $ Aeson.Object $ f obj
        Right _ -> error $ "writeNodeConfig: " <> file <> " is not a JSON object"
        Left err -> error $ "writeNodeConfig: " <> err
