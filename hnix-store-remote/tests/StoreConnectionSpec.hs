{-# LANGUAGE OverloadedStrings #-}

module StoreConnectionSpec where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

import System.Environment qualified
import System.Nix.Store.Remote (parseStoreConnection, storeConnectionFromEnvironment)
import System.Nix.Store.Remote.Types (StoreConnection(..), StoreConnectionError(..), StoreSocketPath(..))

spec :: Spec
spec = do
  let socketConnection = Right . StoreConnection_Socket . StoreSocketPath

  describe "parseStoreConnection" $ do
    let defaultSocket = "/nix/var/nix/daemon-socket/socket"
        parse = parseStoreConnection $ StoreSocketPath defaultSocket

    it "uses the default socket for daemon, auto, unix:// and the empty URL" $
      fmap parse ["daemon", "auto", "unix://", ""]
        `shouldBe` replicate 4 (socketConnection defaultSocket)

    it "uses the socket of a unix:// URL" $
      parse "unix:///tmp/test-store/socket"
        `shouldBe` socketConnection "/tmp/test-store/socket"

    it "decodes and normalizes the path of the socket" $
      parse "unix:///tmp/other/..//test%20store/%C3%A9"
        `shouldBe` socketConnection "/tmp/test store/\233"

    it "ignores settings that don't change the socket" $
      fmap parse
        [ "unix:///tmp/test-store/socket?root=/tmp/test-store"
        , "daemon?max-connections=7&trusted=true"
        ]
        `shouldBe` fmap socketConnection ["/tmp/test-store/socket", defaultSocket]

    it "rejects settings that change the default socket" $
      fmap parse ["daemon?root=/tmp/test-store", "auto?trusted=true&state=/tmp/state"]
        `shouldBe` fmap (Left . StoreConnectionError_SettingWithoutSocketPath) ["root", "state"]

    it "rejects invalid socket paths" $
      fmap (parse . ("unix://" <>)) invalidSocketPaths
        `shouldBe` fmap (Left . StoreConnectionError_InvalidSocketPath) invalidSocketPaths

    it "rejects stores that aren't daemons" $
      fmap parse ["local", "ssh-ng://builder"]
        `shouldBe` fmap (Left . StoreConnectionError_NotADaemon) ["local", "ssh-ng://builder"]

  describe "storeConnectionFromEnvironment" $ do
    it "uses the socket in NIX_REMOTE" $
      withNixEnvironment
        [("NIX_REMOTE", "unix:///remote/socket"), ("NIX_DAEMON_SOCKET_PATH", "/socket"), ("NIX_STATE_DIR", "/state")]
        storeConnectionFromEnvironment
        `shouldReturn` socketConnection "/remote/socket"

    it "prefers NIX_DAEMON_SOCKET_PATH over NIX_STATE_DIR" $
      withNixEnvironment
        [("NIX_DAEMON_SOCKET_PATH", "/socket"), ("NIX_STATE_DIR", "/state")]
        storeConnectionFromEnvironment
        `shouldReturn` socketConnection "/socket"

    it "finds the socket in NIX_STATE_DIR" $
      withNixEnvironment [("NIX_STATE_DIR", "/state")] storeConnectionFromEnvironment
        `shouldReturn` socketConnection "/state/daemon-socket/socket"
 where
  invalidSocketPaths = ["relative/socket", "/tmp/%2", "/tmp/%zz", "/tmp/%00", "/tmp/%ff"]

-- | Run an action with only the given variables set, of those that
-- 'storeConnectionFromEnvironment' reads
withNixEnvironment :: [(String, String)] -> IO a -> IO a
withNixEnvironment variables action =
  bracket
    (traverse System.Environment.lookupEnv names)
    (setVariables . zip names)
    (const $ setVariables [(name, lookup name variables) | name <- names] >> action)
 where
  names = ["NIX_REMOTE", "NIX_DAEMON_SOCKET_PATH", "NIX_STATE_DIR"]
  setVariables variableValues =
    forM_ variableValues $ \(name, value) ->
      maybe (System.Environment.unsetEnv name) (System.Environment.setEnv name) value
