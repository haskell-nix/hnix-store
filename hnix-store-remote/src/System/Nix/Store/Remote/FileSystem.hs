{-# LANGUAGE OverloadedStrings #-}

-- | Paths and symlinks outside the store, handled like Nix does
module System.Nix.Store.Remote.FileSystem
  ( canonicalPath
  , canonicalAbsolutePath
  , replaceSymbolicLink
  ) where

import Control.Exception (onException, tryJust)
import Control.Monad (guard, unless, void)
import Data.ByteString (ByteString)
import System.IO.Error (isAlreadyExistsError)
import System.Posix.ByteString
  ( RawFilePath
  , accessModes
  , createDirectory
  , createSymbolicLink
  , fileExist
  , getWorkingDirectory
  , removeLink
  , rename
  )

import Data.ByteString qualified
import Data.ByteString.Char8 qualified
import Data.List qualified

-- | Remove empty, @.@ and @..@ components from an absolute path, like
-- @canonPath@ in Nix. This doesn't look at the file system: a @..@ removes
-- the component before it, even if that is a symlink to another directory.
canonicalPath :: RawFilePath -> RawFilePath
canonicalPath path
  | null reversedComponents = "/"
  | otherwise = foldMap ("/" <>) $ reverse reversedComponents
 where
  reversedComponents =
    Data.List.foldl' addComponent [] $ Data.ByteString.Char8.split '/' path

  addComponent :: [ByteString] -> ByteString -> [ByteString]
  addComponent parents = \case
    "" -> parents
    "." -> parents
    ".." -> drop 1 parents
    component -> component : parents

-- | Like 'canonicalPath', but a relative path is relative to the working
-- directory
canonicalAbsolutePath :: RawFilePath -> IO RawFilePath
canonicalAbsolutePath path
  | "/" `Data.ByteString.isPrefixOf` path = pure $ canonicalPath path
  | otherwise = do
      workingDirectory <- getWorkingDirectory
      pure $ canonicalPath $ workingDirectory <> "/" <> path

-- | Create a symlink at the given absolute path, or atomically replace the
-- file there. Creates missing parent directories.
replaceSymbolicLink
  :: RawFilePath -- ^ Target of the symlink
  -> RawFilePath -- ^ Path of the symlink
  -> IO ()
replaceSymbolicLink target path = do
  createDirectories directory
  createAndRename (0 :: Int)
 where
  (directory, fileName) = Data.ByteString.Char8.breakEnd (== '/') path

  createAndRename attempt = do
    let temporaryLink =
          directory <> "." <> Data.ByteString.Char8.pack (show attempt) <> "_" <> fileName
    created <- tryJust (guard . isAlreadyExistsError) $ createSymbolicLink target temporaryLink
    case created of
      Left () -> createAndRename (attempt + 1)
      Right () -> rename temporaryLink path `onException` removeLink temporaryLink

createDirectories :: RawFilePath -> IO ()
createDirectories directory = do
  exists <- fileExist directory
  unless exists $ do
    createDirectories $ parentDirectory directory
    -- Another process can create the directory first.
    void $ tryJust (guard . isAlreadyExistsError) $ createDirectory directory accessModes
 where
  parentDirectory =
    fst . Data.ByteString.Char8.breakEnd (== '/') . Data.ByteString.Char8.dropWhileEnd (== '/')
