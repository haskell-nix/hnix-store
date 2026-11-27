{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Rank2Types #-}

module System.Nix.Store.Remote
  ( module System.Nix.Store.Types
  , module System.Nix.Store.Remote.Client
  , module System.Nix.Store.Remote.MonadStore
  , module System.Nix.Store.Remote.Types
  -- * Compat
  , MonadStore
  -- * Daemon connections
  , storeSocketPathFromEnvironment
  , parseStoreConnection
  , storeConnectionFromEnvironment
  -- * Runners
  , runStore
  , runStoreConnection
  , runStoreConnectionWithVersion
  , runStoreSocket
  , runStoreSocketWithVersion
  -- ** Daemon
  , runDaemon
  , runDaemonConnection
  , justdoit
  ) where

import Control.Monad (guard)
import Control.Monad.Catch (MonadMask)
import Control.Monad.Conc.Class (MonadConc)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.ByteString (ByteString)
import Data.Default.Class (Default(def))
import Network.Socket (Family, SockAddr(SockAddrUnix))
import System.Nix.Store.Types (RepairMode(..))
import System.Nix.Store.Remote.MonadStore
  ( runRemoteStoreT
  , MonadRemoteStore(..)
  , RemoteStoreT
  , RemoteStoreError(RemoteStoreError_GetAddrInfoFailed))
import System.Nix.Store.Remote.Client
import System.Nix.Store.Remote.FileSystem (canonicalPath)
import System.Nix.Store.Remote.Server (WorkerHelper, runProxyDaemon)
import System.Nix.Store.Remote.Types

import Control.Monad.Catch qualified
import Data.ByteString qualified
import Data.ByteString.Char8 qualified
import Data.Maybe qualified
import Data.Text (Text)
import Data.Text qualified
import Data.Text.Encoding qualified
import Network.Socket qualified
import Numeric qualified
import System.Environment qualified
import System.FilePath qualified
-- see TODO bellow
--import System.Directory qualified

-- wip justdoit
import System.Nix.StorePath (StorePath)
import System.Nix.StorePath qualified

-- * Compat

type MonadStore = RemoteStoreT IO

-- * Daemon connections

-- | The path of the daemon's socket: @NIX_DAEMON_SOCKET_PATH@ if it's set,
-- otherwise @daemon-socket/socket@ in @NIX_STATE_DIR@ if that's set, and
-- otherwise the default 'StoreSocketPath'
storeSocketPathFromEnvironment :: IO StoreSocketPath
storeSocketPathFromEnvironment = do
  socketPath <- nonEmptyEnvironmentVariable "NIX_DAEMON_SOCKET_PATH"
  stateDirectory <- nonEmptyEnvironmentVariable "NIX_STATE_DIR"
  pure $ case (socketPath, stateDirectory) of
    (Just path, _) -> StoreSocketPath path
    (Nothing, Just directory) ->
      StoreSocketPath
      $ directory
        System.FilePath.</> "daemon-socket"
        System.FilePath.</> "socket"
    (Nothing, Nothing) -> def
 where
  nonEmptyEnvironmentVariable name =
    (\case
      Just value | not (null value) -> Just value
      _ -> Nothing)
    <$> System.Environment.lookupEnv name

-- | Parse a Nix store URL into a daemon connection. Unlike in Nix, @auto@
-- and the empty URL always mean the default socket, because this library
-- can't open a store without a daemon.
--
-- The store settings after @?@ are ignored. Only @root@ and @state@ are
-- rejected if the URL doesn't contain the path of the socket, because Nix can
-- derive the path from them.
parseStoreConnection
  :: StoreSocketPath -- ^ The default socket
  -> Text
  -> Either StoreConnectionError StoreConnection
parseStoreConnection defaultSocket storeUrl
  | storeWithoutSettings `elem` ["", "auto", "daemon", "unix://"] =
      case filter (`elem` ["root", "state"]) settingNames of
        [] -> Right $ StoreConnection_Socket defaultSocket
        settingName : _ -> Left $ StoreConnectionError_SettingWithoutSocketPath settingName
  | Just encodedPath <- Data.Text.stripPrefix "unix://" storeWithoutSettings =
      maybe
        (Left $ StoreConnectionError_InvalidSocketPath encodedPath)
        (Right . StoreConnection_Socket . StoreSocketPath)
        $ decodeSocketPath encodedPath
  | otherwise =
      Left $ StoreConnectionError_NotADaemon storeUrl
 where
  (storeWithoutSettings, settings) = Data.Text.breakOn "?" storeUrl
  settingNames =
    Data.Text.takeWhile (/= '=')
    <$> Data.Text.splitOn "&" (Data.Text.drop 1 settings)

  decodeSocketPath :: Text -> Maybe FilePath
  decodeSocketPath encodedPath = do
    path <- percentDecode $ Data.Text.Encoding.encodeUtf8 encodedPath
    guard $ "/" `Data.ByteString.isPrefixOf` path && not (Data.ByteString.elem 0 path)
    either (const Nothing) (Just . Data.Text.unpack)
      $ Data.Text.Encoding.decodeUtf8'
      $ canonicalPath path

-- | Replace each @%@ and the two hexadecimal digits after it by the byte that
-- they encode
percentDecode :: ByteString -> Maybe ByteString
percentDecode encoded =
  case Data.ByteString.Char8.break (== '%') encoded of
    (unescaped, "") -> Just unescaped
    (unescaped, escaped) -> do
      let (digits, rest) = Data.ByteString.splitAt 2 $ Data.ByteString.drop 1 escaped
      guard $ Data.ByteString.length digits == 2
      (byte, "") <- Data.Maybe.listToMaybe $ Numeric.readHex $ Data.ByteString.Char8.unpack digits
      ((unescaped <> Data.ByteString.singleton byte) <>) <$> percentDecode rest

-- | Parse @NIX_REMOTE@ with 'parseStoreConnection', using
-- 'storeSocketPathFromEnvironment' as the default socket
storeConnectionFromEnvironment :: IO (Either StoreConnectionError StoreConnection)
storeConnectionFromEnvironment = do
  defaultSocket <- storeSocketPathFromEnvironment
  storeUrl <- maybe "" Data.Text.pack <$> System.Environment.lookupEnv "NIX_REMOTE"
  pure $ parseStoreConnection defaultSocket storeUrl

-- * Runners

runStore
  :: ( MonadIO m
     , MonadMask m
     )
  => RemoteStoreT m a
  -> Run m a
runStore = runStoreConnection def

runStoreConnection
  :: ( MonadIO m
     , MonadMask m
     )
  => StoreConnection
  -> RemoteStoreT m a
  -> Run m a
runStoreConnection = runStoreConnectionWithVersion def

-- | Like 'runStoreConnection', but with a custom protocol version, for
-- example 'builderRpcV0'
runStoreConnectionWithVersion
  :: ( MonadIO m
     , MonadMask m
     )
  => ProtoVersion
  -> StoreConnection
  -> RemoteStoreT m a
  -> Run m a
runStoreConnectionWithVersion offeredVersion sc k =
  connectionToSocket sc
  >>= \case
    Left e -> pure (Left e, mempty)
    Right (fam, sock) -> runStoreSocketWithVersion offeredVersion fam sock k

runStoreSocket
  :: ( MonadIO m
     , MonadMask m
     )
  => Family
  -> SockAddr
  -> RemoteStoreT m a
  -> Run m a
runStoreSocket = runStoreSocketWithVersion def

-- | Like 'runStoreSocket', but with a custom protocol version, for
-- example 'builderRpcV0'
runStoreSocketWithVersion
  :: ( MonadIO m
     , MonadMask m
     )
  => ProtoVersion
  -> Family
  -> SockAddr
  -> RemoteStoreT m a
  -> Run m a
runStoreSocketWithVersion offeredVersion sockFamily sockAddr code =
  Control.Monad.Catch.bracket
    (liftIO open)
    (liftIO . Network.Socket.close . hasStoreSocket)
    (\s -> runRemoteStoreT s $ setProtoVersion offeredVersion >> greetServer >> code)
  where
    open = do
      soc <-
        Network.Socket.socket
          sockFamily
          Network.Socket.Stream
          Network.Socket.defaultProtocol
      Network.Socket.connect soc sockAddr
      pure soc

justdoit :: Run IO (Bool, Bool)
justdoit = do
  runDaemonConnection runStore (pure ()) (StoreConnection_Socket "/tmp/dsock") $
    runStoreConnection (StoreConnection_Socket "/tmp/dsock")
      $ do
        a <- isValidPath pth
        b <- isValidPath pth
        pure (a, b)
  where
    pth :: StorePath
    pth =
      either (error . show) id
      $ System.Nix.StorePath.parsePathFromText
        def
        "/nix/store/yyznqbwam67cmp7zfwk0rkgmi9yqsdsm-hnix-store-core-0.8.0.0"

runDaemon
  :: forall m a
  . ( MonadIO m
    , MonadConc m
    )
  => WorkerHelper m
  -> m a
  -> m a
runDaemon workerHelper =
  runDaemonConnection
    workerHelper
    (pure ())
    def

-- | Run an emulated nix daemon using given @StoreConnection@
-- the deamon will close when the continuation returns.
runDaemonConnection
  :: forall m a
  . ( MonadIO m
    , MonadConc m
    )
  => WorkerHelper m
  -> RemoteStoreT m ()
  -> StoreConnection
  -> m a
  -> m a
runDaemonConnection workerHelper postGreet sc k =
  connectionToSocket sc
  >>= \case
    Left e -> error $ show e
    Right (fam, sock) -> runDaemonSocket workerHelper postGreet fam sock k

-- | Run an emulated nix daemon using given @StoreConnection@
-- the deamon will close when the continuation returns.
runDaemonSocket
  :: forall m a
  . ( MonadIO m
    , MonadConc m
    )
  => WorkerHelper m
  -> RemoteStoreT m ()
  -> Family
  -> SockAddr
  -> m a
  -> m a
runDaemonSocket workerHelper postGreet sockFamily sockAddr k =
  Control.Monad.Catch.bracket
    (liftIO
      $ Network.Socket.socket
          sockFamily
          Network.Socket.Stream
          Network.Socket.defaultProtocol
    )
    (\lsock -> liftIO $ Network.Socket.close lsock)
    $ \lsock -> do
    -- TODO: the: (\lsock -> liftIO $ Network.Socket.close lsock *> System.Directory.removeFile f)
    -- branch should really be (and even removeFile is currently omitted)
    -- a file lock followed by unlink *before* bind rather than after close.  If
    -- the program crashes (or loses power or something) then a stale unix
    -- socket will stick around and prevent the daemon from starting.  using a
    -- lock file instead means only one "copy" of the daemon can hold the lock,
    -- and can safely unlink the socket before binding no matter how shutdown
    -- occured.

    -- set up the listening socket
    liftIO $ Network.Socket.bind lsock sockAddr
    runProxyDaemon workerHelper postGreet lsock k

connectionToSocket
  :: MonadIO m
  => StoreConnection
  -> m (Either RemoteStoreError (Family, SockAddr))
connectionToSocket (StoreConnection_Socket (StoreSocketPath f)) =
  pure $ pure
    ( Network.Socket.AF_UNIX
    , SockAddrUnix f
    )
connectionToSocket (StoreConnection_TCP StoreTCP{..}) = do
  addrInfo <- liftIO $ Network.Socket.getAddrInfo
    (Just Network.Socket.defaultHints)
    (Just storeTCPHost)
    (Just $ show storeTCPPort)
  case addrInfo of
      (sockAddr:_) ->
        pure $ pure
          ( Network.Socket.addrFamily sockAddr
          , Network.Socket.addrAddress sockAddr
          )
      _ -> pure (Left RemoteStoreError_GetAddrInfoFailed)
