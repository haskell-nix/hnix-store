{-# LANGUAGE OverloadedStrings #-}

module FileSystemSpec (spec) where

import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

import Data.ByteString.Char8 qualified
import System.Directory qualified

import System.Nix.Store.Remote.FileSystem

spec :: Spec
spec = do
  describe "canonicalPath" $ do
    it "removes empty, . and .. components" $
      canonicalPath "//tmp/./link/../root/" `shouldBe` "/tmp/root"

    it "stays at / when there are too many .. components" $
      fmap canonicalPath ["/", "/..", "/../../tmp"] `shouldBe` ["/", "/", "/tmp"]

  describe "canonicalAbsolutePath" $
    it "starts a relative path at the working directory" $ do
      workingDirectory <- Data.ByteString.Char8.pack <$> System.Directory.getCurrentDirectory
      canonicalAbsolutePath "missing/../root" `shouldReturn` canonicalPath (workingDirectory <> "/root")

  describe "replaceSymbolicLink" $ do
    it "creates missing parent directories" $
      withSystemTempDirectory "replace-symbolic-link" $ \directory -> do
        let link = directory </> "missing" </> "parent" </> "link"
        replaceSymbolicLink "/target" $ Data.ByteString.Char8.pack link
        System.Directory.getSymbolicLinkTarget link `shouldReturn` "/target"

    it "replaces a symlink and doesn't leave other files" $
      withSystemTempDirectory "replace-symbolic-link" $ \directory -> do
        let link = directory </> "link"
        System.Directory.createFileLink "/old-target" link
        replaceSymbolicLink "/target" $ Data.ByteString.Char8.pack link
        System.Directory.getSymbolicLinkTarget link `shouldReturn` "/target"
        System.Directory.listDirectory directory `shouldReturn` ["link"]
