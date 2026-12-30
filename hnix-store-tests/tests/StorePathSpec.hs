{-# LANGUAGE OverloadedStrings #-}

module StorePathSpec where

import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.QuickCheck (prop)
import Test.Hspec.Nix (roundtrips)
import Test.QuickCheck ((===))

import System.Nix.Arbitrary ()
import System.Nix.StorePath

import Data.Attoparsec.Text qualified

spec :: Spec
spec = do
  describe "StorePath" $ do
    prop "roundtrips using parsePath . storePathToRawFilePath" $
      \storeDir ->
        roundtrips
          (storePathToRawFilePath storeDir)
          (parsePath storeDir)

    prop "roundtrips using parsePathFromText . storePathToText" $
      \storeDir ->
        roundtrips
          (storePathToText storeDir)
          (parsePathFromText storeDir)

    prop "roundtrips using pathParser . storePathToText" $
      \storeDir ->
        roundtrips
          (storePathToText storeDir)
          (Data.Attoparsec.Text.parseOnly $ pathParser storeDir)

    prop "roundtrips using parseBasePath . storePathBaseToRawFilePath" $
      roundtrips
        storePathBaseToRawFilePath
        parseBasePath

    prop "roundtrips using parseBasePathFromText . storePathBaseToText" $
      roundtrips
        storePathBaseToText
        parseBasePathFromText

  describe "pathParser" $
    it "parses a name with a leading dot" $
      fmap (unStorePathName . storePathName)
        (Data.Attoparsec.Text.parseOnly
          (pathParser (StoreDir "/nix/store"))
          "/nix/store/g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-.hidden")
        `shouldBe` Right ".hidden"

  describe "parsePathAndSubpathFromText" $ do
    prop "splits a path into the store path and the rest" $
      \storeDir storePath segments ->
        let subpath = foldMap (("/" <>) . unStorePathName) (segments :: [StorePathName])
        in parsePathAndSubpathFromText storeDir (storePathToText storeDir storePath <> subpath)
             === Right (storePath, subpath)

    it "rejects a path outside the store" $
      parsePathAndSubpathFromText (StoreDir "/nix/store") "/usr/bin/ld"
        `shouldBe` Left (RootDirMismatch (StoreDir "/nix/store") (StoreDir "/usr/bin"))
