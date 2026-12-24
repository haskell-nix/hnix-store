{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Output paths of input-addressed derivations
module System.Nix.Derivation.OutputPath
  ( inputAddressedDerivation
  , InputAddressedDerivationError(..)
  ) where

import Control.Monad (when)
import Crypto.Hash (SHA256, hash)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Dependent.Sum (DSum(..))
import Data.Map qualified
import Data.Set (Set)
import Data.Text.Encoding qualified
import Data.Text.Lazy qualified
import Data.Text.Lazy.Builder qualified
import System.Nix.Derivation
import System.Nix.Derivation.ATerm (buildDerivation)
import System.Nix.Derivation.Traditional (withoutName)
import System.Nix.Hash (HashAlgo(..))
import System.Nix.OutputName (OutputName, outputNameToText, outputStoreObjectName)
import System.Nix.StorePath (StoreDir, InvalidNameError, StorePath, storePathToText)
import System.Nix.StorePath.ContentAddressed (makeStorePath)

-- | Reason why 'inputAddressedDerivation' can't compute the output paths
data InputAddressedDerivationError
  = InputAddressedDerivationError_NoOutputs
  | InputAddressedDerivationError_InvalidOutputPathName InvalidNameError
  -- ^ The derivation's name with an output's name appended isn't a valid
  -- store path name
  deriving (Eq, Ord, Show)

-- | Compute the output paths of an input-addressed derivation and add them
-- to its outputs and environment. Inputs that are outputs of other
-- derivations aren't supported.
--
-- If the environment contains @__json@, its value has to be formatted as Nix
-- writes it: with sorted keys, without whitespace between tokens and without
-- unnecessary escapes. Nix versions before 2.36 reformat the value before
-- they compute the output paths, so with another format they reject the
-- derivation.
inputAddressedDerivation
  :: StoreDir
  -> Derivation' (Set StorePath) (Set OutputName)
  -> Either InputAddressedDerivationError Derivation
inputAddressedDerivation storeDir drv = do
  when (null (outputs drv)) $ Left InputAddressedDerivationError_NoOutputs
  outputPaths <-
    first InputAddressedDerivationError_InvalidOutputPathName
    $ Data.Map.traverseWithKey (\outputName () -> outputPath outputName) outputNames
  pure drv
    { inputs = derivationInputs
    , outputs = DerivationType_InputAddressing :=> fmap InputAddressedDerivationOutput outputPaths
    , env = fmap (storePathToText storeDir) (byText outputPaths) <> env drv
    }
 where
  outputNames = Data.Map.fromSet (const ()) (outputs drv)
  derivationInputs = DerivationInputs { srcs = inputs drv, drvs = mempty }
  byText = Data.Map.mapKeys outputNameToText
  -- We don't know the output paths yet, so hash the derivation with empty ones.
  derivationHash =
    hash @ByteString @SHA256
    . Data.Text.Encoding.encodeUtf8
    . Data.Text.Lazy.toStrict
    . Data.Text.Lazy.Builder.toLazyText
    . buildDerivation storeDir
    $ withoutName drv
        { inputs = derivationInputs
        , outputs = FreeformDerivationOutput Nothing Nothing <$ outputNames
        , env = ("" <$ byText outputNames) <> env drv
        }
  outputPath outputName =
    makeStorePath
      storeDir
      ("output:" <> Data.Text.Encoding.encodeUtf8 (outputNameToText outputName))
      (HashAlgo_SHA256 :=> derivationHash)
      <$> outputStoreObjectName (name drv) outputName
