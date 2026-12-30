{-# LANGUAGE OverloadedStrings #-}

module DerivedPathSpec where

import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.QuickCheck (prop)
import Test.Hspec.Nix (forceRight, roundtrips)

import System.Nix.Arbitrary ()
import System.Nix.DerivedPath (DerivedPath(..), OutputsSpec(..), SingleDerivedPath(..))
import System.Nix.OutputName (mkOutputName)
import System.Nix.StorePath (StoreDir(..), parseBasePathFromText)

import System.Nix.DerivedPath qualified

-- | @foo.drv^bar.drv@
dynamicDerivation :: SingleDerivedPath
dynamicDerivation =
  SingleDerivedPath_Built
    (SingleDerivedPath_Opaque $ forceRight $ parseBasePathFromText "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo.drv")
    (forceRight $ mkOutputName "bar.drv")

dynamicDerivationOutput :: SingleDerivedPath
dynamicDerivationOutput =
  SingleDerivedPath_Built dynamicDerivation (forceRight $ mkOutputName "out")

allDynamicDerivationOutputs :: DerivedPath
allDynamicDerivationOutputs = DerivedPath_Built dynamicDerivation OutputsSpec_All

spec :: Spec
spec = do
  let storeDir = StoreDir "/nix/store"

  describe "SingleDerivedPath" $ do
    prop "roundtrips" $ \sd ->
      roundtrips
        (System.Nix.DerivedPath.singleDerivedPathToText sd)
        (System.Nix.DerivedPath.parseSingleDerivedPath sd)

    prop "roundtrips with ^" $ \sd ->
      roundtrips
        (System.Nix.DerivedPath.singleDerivedPathToTextWithCaret sd)
        (System.Nix.DerivedPath.parseSingleDerivedPath sd)

    it "singleDerivedPathToText writes !" $
      System.Nix.DerivedPath.singleDerivedPathToText storeDir dynamicDerivationOutput
        `shouldBe` "/nix/store/g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo.drv!bar.drv!out"

    it "singleDerivedPathToTextWithCaret writes ^" $
      System.Nix.DerivedPath.singleDerivedPathToTextWithCaret storeDir dynamicDerivationOutput
        `shouldBe` "/nix/store/g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo.drv^bar.drv^out"

  describe "DerivedPath" $ do
    prop "roundtrips" $ \sd ->
      roundtrips
        (System.Nix.DerivedPath.derivedPathToText sd)
        (System.Nix.DerivedPath.parseDerivedPath sd)

    prop "roundtrips with ^" $ \sd ->
      roundtrips
        (System.Nix.DerivedPath.derivedPathToTextWithCaret sd)
        (System.Nix.DerivedPath.parseDerivedPath sd)

    it "derivedPathToText writes !" $
      System.Nix.DerivedPath.derivedPathToText storeDir allDynamicDerivationOutputs
        `shouldBe` "/nix/store/g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo.drv!bar.drv!*"

    it "derivedPathToTextWithCaret writes ^" $
      System.Nix.DerivedPath.derivedPathToTextWithCaret storeDir allDynamicDerivationOutputs
        `shouldBe` "/nix/store/g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo.drv^bar.drv^*"

    -- Nix's DerivedPath::to_string_legacy only writes ! before the last two
    -- outputs of a deeper path.
    it "parses a path with both separators" $
      System.Nix.DerivedPath.parseDerivedPath storeDir
        "/nix/store/g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo.drv^bar.drv!out!*"
        `shouldBe` Right (DerivedPath_Built dynamicDerivationOutput OutputsSpec_All)
