{-# LANGUAGE CPP #-}
{-# OPTIONS_GHC -Wno-orphans #-}
module System.Nix.Arbitrary.StorePath where

#if !MIN_VERSION_base(4,18,0)
import Control.Applicative (liftA2)
#endif
import Crypto.Hash (MD5, SHA1, SHA256, SHA512)
import Data.ByteString.Char8 qualified
import Data.Text qualified
import System.Nix.StorePath (StoreDir(..)
  , StorePath
  , StorePathName
  , StorePathHashPart
  )
import System.Nix.StorePath qualified

import Test.QuickCheck (Arbitrary(arbitrary), choose, elements, oneof, suchThatMap, vectorOf)

instance Arbitrary StoreDir where
  arbitrary =
    StoreDir
    . (Data.ByteString.Char8.singleton '/' <>) -- TODO(srk): nasty, see #237
    . Data.ByteString.Char8.pack <$> arbitrary

instance Arbitrary StorePath where
  arbitrary =
    liftA2 System.Nix.StorePath.unsafeMakeStorePath
      arbitrary
      arbitrary

instance Arbitrary StorePathName where
  arbitrary =
    text `suchThatMap` (either (const Nothing) Just . System.Nix.StorePath.mkStorePathName)
   where
    text = do
      nameLength <- choose (1, System.Nix.StorePath.storePathNameMaxLength)
      Data.Text.pack <$> vectorOf nameLength (elements validCharacters)
    validCharacters = ['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "+-._?="

instance Arbitrary StorePathHashPart where
  arbitrary =
    oneof
      [ System.Nix.StorePath.mkStorePathHashPart @MD5
        . Data.ByteString.Char8.pack <$> arbitrary
      , System.Nix.StorePath.mkStorePathHashPart @SHA1
        . Data.ByteString.Char8.pack <$> arbitrary
      , System.Nix.StorePath.mkStorePathHashPart @SHA256
        . Data.ByteString.Char8.pack <$> arbitrary
      , System.Nix.StorePath.mkStorePathHashPart @SHA512
        . Data.ByteString.Char8.pack <$> arbitrary
      ]
