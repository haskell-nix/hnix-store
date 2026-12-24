{-# LANGUAGE OverloadedStrings #-}

module OutputPath where

import Data.Attoparsec.Text.Lazy qualified
import Data.Default.Class (Default(def))
import Data.Map qualified
import Data.Text.Lazy.Builder qualified
import Data.Text.Lazy.IO qualified
import Test.Hspec.Nix (forceRight)
import Test.Tasty (TestTree)
import Test.Tasty.QuickCheck (ioProperty, once, testProperty, (===))

import System.Nix.Derivation (Derivation'(..), DerivationInputs(..), fromSpecificOutputs)
import System.Nix.Derivation.ATerm (buildDerivation, parseDerivation)
import System.Nix.Derivation.OutputPath (InputAddressedDerivationError(..), inputAddressedDerivation)
import System.Nix.Derivation.Traditional (withName, withoutName)
import System.Nix.StorePath (mkStorePathName)

-- | @input-addressed.drv@ was written by Nix, from an expression with the
-- outputs @out@ and @dev@ and a source file.
test_inputAddressedDerivation :: TestTree
test_inputAddressedDerivation =
  testProperty "computes the same output paths as Nix" $ once $ ioProperty $ do
    writtenByNix <- Data.Text.Lazy.IO.readFile "tests/input-addressed.drv"
    let parsed =
          withName (forceRight $ mkStorePathName "input-addressed")
          $ forceRight
          $ Data.Attoparsec.Text.Lazy.parseOnly (parseDerivation def) writtenByNix
        outputNames = Data.Map.keysSet $ outputs parsed
        withoutOutputPaths = parsed
          { inputs = srcs $ inputs parsed
          , outputs = outputNames
          , env = Data.Map.delete "out" $ Data.Map.delete "dev" $ env parsed
          }
        computed = forceRight $ inputAddressedDerivation def withoutOutputPaths
    pure $
      Data.Text.Lazy.Builder.toLazyText
        (buildDerivation def $ withoutName computed { outputs = fromSpecificOutputs def (name computed) (outputs computed) })
      === writtenByNix

test_inputAddressedDerivationWithoutOutputs :: TestTree
test_inputAddressedDerivationWithoutOutputs =
  testProperty "fails without outputs" $ once $
    inputAddressedDerivation def Derivation
      { name = forceRight $ mkStorePathName "without-outputs"
      , outputs = mempty
      , inputs = mempty
      , platform = "x86_64-linux"
      , builder = "/bin/sh"
      , args = mempty
      , env = mempty
      }
    === Left InputAddressedDerivationError_NoOutputs
