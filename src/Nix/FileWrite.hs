{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | A file of the user's written whole, so that a run cut short leaves the
-- old bytes or the new ones and never a part of either.
--
-- The new bytes go to a new file beside the old one, which is renamed over
-- it.  The new file is another file, so what the old one had beyond its bytes
-- is given to it first: who may read and write it.
module Nix.FileWrite
  ( replaceFile,

    -- * The mode a file keeps
    GroupBits (..),
    otherGroupMode,
  )
where

import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.Foldable (traverse_)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import GHC.IO.Exception (IOException (ioe_description))
import Nix.Store.Tree (flushFile)
import System.Directory (doesFileExist, removeFile, renameFile)
import System.FilePath (takeDirectory, takeFileName)
import System.IO (Handle, IOMode (AppendMode), hClose, openBinaryTempFile, openBinaryTempFileWithDefaultPermissions, withBinaryFile)
#if defined(mingw32_HOST_OS)
import Control.Exception (bracketOnError, catch, try)
import Control.Monad (when)
import Nix.Store.Access (copyFileList)
#else
import Control.Exception (bracketOnError, catch, throwIO, try)
import Control.Monad (unless, when)
import Foreign.C.Error (throwErrnoIfMinus1)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..))
import System.IO.Error (isPermissionError)
import System.Posix.Files (fileGroup, fileMode, fileOwner, getFileStatus, setFileMode, setOwnerAndGroup)
import System.Posix.Internals (withFilePath)
#endif

-- | Put the bytes in the file at the path, or say why they are not, naming
-- the file as upstream names one it cannot write.  Until the last step the
-- file is as it was, and a failure leaves nothing beside it.
--
-- A file that is there keeps who may read and write it ('takeAccess'), and
-- one that is not has the mode the file mask leaves.  A file that may not be
-- written to is refused, although the rename would replace it.  So is one in
-- a folder that takes no new file, one that is a mount point, and on POSIX
-- one of another user's, though each could be written in place.
--
-- The path is to be no link's, which the rename would replace.
replaceFile :: FilePath -> ByteString -> ExceptT Text IO ()
replaceFile target bytes = do
  there <- liftIO (doesFileExist target)
  when there $ step "opening file" (withBinaryFile target AppendMode (const (pure ())))
  let (creating, create)
        | there = ("making a new file beside", openBinaryTempFile)
        | otherwise = ("opening file", openBinaryTempFileWithDefaultPermissions)
      new = step creating (create (takeDirectory target) ('.' : takeFileName target <> newSuffix))
      fill (staged, handle) = do
        when there $ step "keeping the access of" (takeAccess target staged)
        step "writing file" (BS.hPut handle bytes *> hClose handle *> flushFile staged)
        step "replacing" (renameFile staged target)
  ExceptT . bracketOnError (runExceptT new) (traverse_ discard) $ \case
    Left why -> pure (Left why)
    Right staged -> do
      outcome <- runExceptT (fill staged)
      outcome <$ when (isLeft outcome) (discard staged)
  where
    step :: Text -> IO a -> ExceptT Text IO a
    step doing action = ExceptT (first (failed doing) <$> try action)
    failed doing (failure :: IOException) = doing <> " \"" <> T.pack target <> "\": " <> T.pack (ioe_description failure)

-- | What the name of a file being written ends in, which says whose it is
-- where a run was cut short.
newSuffix :: String
newSuffix = ".nova-nix"

-- | Close and remove a new file that did not come to take a place.  That it
-- cannot be is not what the caller is told.
discard :: (FilePath, Handle) -> IO ()
discard (staged, handle) = quietly (hClose handle) *> quietly (removeFile staged)
  where
    quietly action = action `catch` \(_ :: IOException) -> pure ()

-- | Give the second file, which nobody else can open yet, the access of the
-- first, so that no account can do more with it than it could with that one.
--
-- On POSIX that is the owner, the group, the access control list and the
-- mode.  An owner that cannot be given is a failure, since the file would
-- change hands.  A group that cannot be given, as a user cannot give one it
-- is not in, is let go, and the mode is narrowed by what the change of group
-- could open ('otherGroupMode').  On Windows it is the access list.
takeAccess :: FilePath -> FilePath -> IO ()
#if defined(mingw32_HOST_OS)
takeAccess = copyFileList
#else
takeAccess old new = do
  wanted <- getFileStatus old
  given <- getFileStatus new
  -- The owner and the group are first, since a change of either can clear
  -- bits of the mode.
  unless (fileOwner given == fileOwner wanted) $ setOwnerAndGroup new (fileOwner wanted) unchanged
  sameGroup <-
    if fileGroup given == fileGroup wanted
      then pure True
      else (True <$ setOwnerAndGroup new unchanged (fileGroup wanted)) `catch` \failure -> if isPermissionError failure then pure False else throwIO failure
  masks <- copyAccessList old new
  let mode = fromIntegral (fileMode wanted) .&. modeBits
  setFileMode new (fromIntegral (if sameGroup then mode else otherGroupMode masks mode))
  where
    unchanged :: (Num a) => a
    unchanged = -1

-- | Give the second file the access control list of the first, and say what
-- the group bits of the first one's mode are.
copyAccessList :: FilePath -> FilePath -> IO GroupBits
copyAccessList old new =
  withFilePath old $ \from -> withFilePath new $ \to -> do
    masks <- throwErrnoIfMinus1 "nn_access_list_copy" (c_nn_access_list_copy from to)
    pure (if masks == 0 then BitsOfGroup else MaskOfList)

foreign import ccall unsafe "nn_access_list.h nn_access_list_copy"
  c_nn_access_list_copy :: CString -> CString -> IO CInt

-- | The bits of a mode below its file type.
modeBits :: Word32
modeBits = 0o7777
#endif

-- | What the group bits of a file's mode say.
data GroupBits
  = -- | What the file's group may do.
    BitsOfGroup
  | -- | The most any account or group that the file's access control list
    -- names may do, its own group among them.
    MaskOfList
  deriving (Eq, Show, Enum, Bounded)

-- | The mode of a file that takes the place of one of the mode given and has
-- another group, so that no account can do more with it.  Whoever is in the
-- new group was one of the others, and whoever was in the old group now is, so
-- both may do only what both could.  What a list leaves the group is not in
-- the mode, so then the owner alone keeps access.
otherGroupMode :: GroupBits -> Word32 -> Word32
otherGroupMode bits mode = case bits of
  BitsOfGroup -> owner .|. (shared `shiftL` groupShift) .|. shared
  MaskOfList -> owner
  where
    owner = mode .&. 0o700
    shared = (mode `shiftR` groupShift) .&. mode .&. 0o7
    groupShift = 3
