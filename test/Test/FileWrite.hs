{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Tests of a file written whole in the place of another: what it keeps of
-- the one that was there, what refuses it, and that nothing is left beside
-- it.
module Test.FileWrite
  ( testFileWrite,
  )
where

import Control.Exception (IOException, bracket_, try)
import Control.Monad (void)
import Control.Monad.Except (runExceptT)
import Data.Bifunctor (first)
import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as T
import DirDacl (entryDacl)
import Nix.FileWrite (GroupBits (..), otherGroupMode, replaceFile)
import NodeStatus (NodeStatus (..), nodeStatus)
import qualified System.Directory as Dir
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (IOMode (AppendMode), withBinaryFile)
import qualified System.Info as SI
import qualified System.Process as Proc
import Test.Harness (TestResult (..), andThen, assertEqual, forceRemoveIfExists, runTest, runTestM)

-- | A file replaced on this machine.
testFileWrite :: IO [Bool]
testFileWrite = do
  putStrLn "file-write"
  base <- Dir.getTemporaryDirectory >>= Dir.canonicalizePath
  let root = base </> "nova-nix-test-file-write"
      replacing path bytes = runExceptT (replaceFile path bytes)
      -- A folder of its own for each test, which holds what the test makes.
      within name action = do
        let folder = root </> name
        Dir.createDirectoryIfMissing True folder
        action folder
      modeOf path = fmap nsPermissions <$> nodeStatus path
      onWindows = SI.os == "mingw32"
      -- On Windows the reason is in the system's own words.
      refusedAs label doing path why outcome =
        let named = doing <> " \"" <> T.pack path <> "\": "
            compared = if onWindows then T.take (T.length named) else id
         in assertEqual label (Left (compared (named <> why))) (first compared outcome)
      -- What a class of accounts may do, the owner's 6 bits up, the group's 3.
      mayDo classShift mode = (mode `shiftR` classShift) .&. 0o7
      allows held may = held .&. may == held
      opensNothing bits mode =
        mayDo 6 narrowed == mayDo 6 mode && and [mayDo new narrowed `allows` mayDo old mode | new <- [0, 3], old <- [0, 3]]
        where
          narrowed = otherGroupMode bits mode
  bracket_ (forceRemoveIfExists root *> Dir.createDirectoryIfMissing True root) (forceRemoveIfExists root) $
    sequence
      [ runTest "whatever the mode, a file of another group opens to nobody what the one before it did not" $
          assertEqual "modes that open something" [] [(bits, mode) | bits <- [minBound .. maxBound], mode <- [0 .. 0o777], not (opensNothing bits mode)],
        runTest "a file that everyone may read stays so in another group, and one that its group alone may read is closed" $
          assertEqual "modes" [0o644, 0o600, 0o644, 0o600] (map (otherGroupMode BitsOfGroup) [0o644, 0o640, 0o664, 0o604])
            `andThen` assertEqual "a list's mask" 0o600 (otherGroupMode MaskOfList 0o664),
        runTestM "a file that is not there is made as any new file is, and nothing is left beside it" . within "new" $ \folder -> do
          BS.writeFile (folder </> "plain") "x"
          outcome <- replacing (folder </> "made") "bytes"
          modes <- traverse (modeOf . (folder </>)) ["plain", "made"]
          bytes <- BS.readFile (folder </> "made")
          names <- Dir.listDirectory folder
          pure $
            assertEqual "outcome" (Right ()) outcome
              `andThen` assertEqual "bytes" "bytes" bytes
              `andThen` assertEqual "mode" (take 1 modes) (drop 1 modes)
              `andThen` assertEqual "names" ["made", "plain"] (sort names),
        runTestM "a file that is there keeps its mode, and nothing is left beside it" . within "kept" $ \folder -> do
          let file = folder </> "file"
          BS.writeFile file "old"
          -- No file mask gives a new file this one.
          permissions <- Dir.getPermissions file
          Dir.setPermissions file (Dir.setOwnerExecutable True permissions)
          before <- modeOf file
          outcome <- replacing file "new"
          after <- modeOf file
          bytes <- BS.readFile file
          names <- Dir.listDirectory folder
          pure $
            assertEqual "outcome" (Right ()) outcome
              `andThen` assertEqual "bytes" "new" bytes
              `andThen` assertEqual "mode" before after
              `andThen` assertEqual "names" ["file"] names,
        keepsList root replacing,
        runTestM "a folder in the way fails the write, which leaves nothing beside it" . within "failed" $ \folder -> do
          Dir.createDirectory (folder </> "file")
          outcome <- replacing (folder </> "file") "bytes"
          names <- Dir.listDirectory folder
          pure $
            assertEqual "refused" (Left True) (either (Left . (("replacing \"" <> T.pack (folder </> "file") <> "\": ") `T.isPrefixOf`)) Right outcome)
              `andThen` assertEqual "names" ["file"] names,
        runTestM "a file that may not be written to is refused in upstream's words, and stays" . within "read-only" $ \folder -> do
          let file = folder </> "file"
          BS.writeFile file "old"
          permissions <- Dir.getPermissions file
          Dir.setPermissions file (Dir.setOwnerWritable False permissions)
          -- Root writes to it all the same.
          writable <- try (withBinaryFile file AppendMode (const (pure ())))
          outcome <- replacing file "new"
          bytes <- BS.readFile file
          pure $ case writable of
            Right () -> Pass
            Left (_ :: IOException) -> refusedAs "refusal" "opening file" file "Permission denied" outcome `andThen` assertEqual "bytes" "old" bytes,
        runTestM "a folder that takes no new file is refused, naming the file and no other" . within "closed" $ \folder -> do
          let inside = folder </> "inside"
              file = inside </> "file"
          Dir.createDirectory inside
          BS.writeFile file "old"
          permissions <- Dir.getPermissions inside
          (probe, there, absent) <-
            bracket_ (Dir.setPermissions inside (Dir.setOwnerWritable False permissions)) (Dir.setPermissions inside permissions) $
              (,,) <$> try (BS.writeFile (inside </> "probe") "") <*> replacing file "new" <*> replacing (inside </> "new") "new"
          bytes <- BS.readFile file
          pure $ case probe of
            Right () -> Pass
            Left (_ :: IOException) ->
              refusedAs "a file there" "making a new file beside" file "Permission denied" there
                `andThen` refusedAs "none there" "opening file" (inside </> "new") "Permission denied" absent
                `andThen` assertEqual "bytes" "old" bytes,
        runTestM "a folder that is not there is named by the file" . within "absent" $ \folder ->
          refusedAs "refusal" "opening file" (folder </> "no" </> "file") "No such file or directory" <$> replacing (folder </> "no" </> "file") "x",
        foreignGroup root replacing
      ]

-- | A file's own access list, given by the host's own command and read back
-- by it.
keepsList :: FilePath -> (FilePath -> ByteString -> IO (Either Text ())) -> IO Bool
keepsList root replacing = runTestM "a file keeps its access list, and a file with none gets none" $ do
  let folder = root </> "list"
      file = folder </> "file"
  Dir.createDirectoryIfMissing True folder
  BS.writeFile file "old"
  given <- giveList file
  case given of
    Nothing -> Pass <$ putStrLn "  SKIP  no command here gives a file an access list"
    Just listOf -> do
      listed <- listOf file
      outcome <- replacing file "new"
      after <- listOf file
      -- One in a folder that gives each new file a list.
      BS.writeFile (folder </> "plain") "old"
      plain <- listOf (folder </> "plain")
      pure $
        assertEqual "outcome" (Right ()) outcome
          `andThen` assertEqual "a list of its own" True (listed /= plain)
          `andThen` assertEqual "list" listed after

-- | Give a file an access list, and say how one is read, or 'Nothing' on a
-- host with no command for it.
giveList :: FilePath -> IO (Maybe (FilePath -> IO Text))
giveList file = case SI.os of
  "mingw32" -> Just (fmap (T.pack . show) . entryDacl) <$ quiet "icacls" [file, "/inheritance:d"]
  "darwin" -> Just (reading "/bin/ls" ["-le"]) <$ quiet "/bin/chmod" ["+a", "everyone allow readextattr", file]
  _ ->
    Dir.findExecutable "setfacl" >>= \case
      Nothing -> pure Nothing
      Just setfacl -> do
        given <- try (quiet setfacl ["-m", "u:65534:rw,g::-,m::rw", file])
        pure $ case given of
          Left (_ :: IOException) -> Nothing
          Right () -> Just (reading "getfacl" ["--omit-header", "--absolute-names", "--numeric"])
  where
    quiet command arguments = void (Proc.readProcess command arguments "")
    -- Past the line of the file itself, which has its time and size.
    reading command arguments path = T.unlines . (if SI.os == "darwin" then drop 1 else id) . T.lines . T.pack <$> Proc.readProcess command (arguments ++ [path]) ""

-- | A file of a group that the user is not in, as one moved out of @/tmp@ is
-- on macOS, whose files have their folder's group.
foreignGroup :: FilePath -> (FilePath -> ByteString -> IO (Either Text ())) -> IO Bool
foreignGroup root replacing = runTestM "a file of a group that the user is not in is replaced, open to nobody it was closed to" $ do
  -- The group of /tmp, which root is in.
  groups <- if SI.os == "darwin" then words <$> Proc.readProcess "/usr/bin/id" ["-G"] "" else pure ["0"]
  if "0" `elem` groups
    then Pass <$ putStrLn "  SKIP  no file here has a group that the user is not in"
    else do
      let outside = "/private/tmp" </> takeFileName (takeDirectory root) <> "-group"
          moved mode name = do
            let file = root </> name
            Dir.createDirectoryIfMissing True outside
            BS.writeFile (outside </> name) "old"
            Proc.callProcess "/bin/chmod" [mode, outside </> name]
            Dir.renameFile (outside </> name) file
            outcome <- replacing file "new"
            (,,) outcome <$> BS.readFile file <*> (fmap nsPermissions <$> nodeStatus file)
      bracket_ (pure ()) (Dir.removePathForcibly outside) $
        assertEqual "replaced" [(Right (), "new", Just 0o644), (Right (), "new", Just 0o600)]
          <$> traverse (uncurry moved) [("644", "open"), ("640", "shared")]
