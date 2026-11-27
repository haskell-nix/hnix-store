{-# OPTIONS_GHC -Wno-orphans #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
module System.Nix.Store.Remote.Types.StoreConfig
  ( ProtoStoreConfig(..)
  , StoreSocketPath(..)
  , StoreTCP(..)
  , StoreConnection(..)
  , StoreConnectionError(..)
  , HasStoreSocket(..)
  ) where

import Data.Default.Class (Default(def))
import Data.String (IsString)
import Data.Text (Text)
import GHC.Generics (Generic)
import Network.Socket (Socket)
import System.Nix.StorePath (HasStoreDir(..), StoreDir)
import System.Nix.Store.Remote.Types.ProtoVersion (HasProtoVersion(..), ProtoVersion)

class HasStoreSocket r where
  hasStoreSocket :: r -> Socket

instance HasStoreSocket Socket where
  hasStoreSocket = id

data ProtoStoreConfig = ProtoStoreConfig
  { protoStoreConfigDir :: StoreDir
  , protoStoreConfigProtoVersion :: ProtoVersion
  } deriving (Eq, Generic, Show)

instance Default ProtoStoreConfig where
  def = ProtoStoreConfig def def

instance HasStoreDir StoreDir where
  hasStoreDir = id

instance HasStoreDir ProtoStoreConfig where
  hasStoreDir = protoStoreConfigDir

instance HasProtoVersion ProtoStoreConfig where
  hasProtoVersion = protoStoreConfigProtoVersion

newtype StoreSocketPath = StoreSocketPath
  { unStoreSocketPath :: FilePath
  }
  deriving newtype (IsString)
  deriving stock (Eq, Generic, Ord, Show)

instance Default StoreSocketPath where
  def = StoreSocketPath "/nix/var/nix/daemon-socket/socket"

data StoreTCP = StoreTCP
  { storeTCPHost :: String
  , storeTCPPort :: Int
  } deriving (Eq, Generic, Ord, Show)

data StoreConnection
  = StoreConnection_Socket StoreSocketPath
  | StoreConnection_TCP StoreTCP
  deriving (Eq, Generic, Ord, Show)

-- | Reason why a Nix store URL can't be used as a 'StoreConnection'
data StoreConnectionError
  = StoreConnectionError_InvalidSocketPath Text
  -- ^ The path after @unix://@ isn't an absolute, percent-encoded path
  | StoreConnectionError_NotADaemon Text
  -- ^ The URL is that of another type of store, such as @local@ or @ssh-ng://@
  | StoreConnectionError_SettingWithoutSocketPath Text
  -- ^ The URL has this setting, which changes the path of the default socket
  -- in some versions of Nix
  deriving (Eq, Generic, Ord, Show)

instance Default StoreConnection where
  def = StoreConnection_Socket def
