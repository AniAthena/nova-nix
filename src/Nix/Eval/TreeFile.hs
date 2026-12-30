{-# LANGUAGE LambdaCase #-}

-- | Finding the files of a source tree, in an evaluation.
--
-- A tree that was fetched is a stranger's, and what leads to a file of it is
-- theirs as well ("Nix.Eval.TreePath").  What is found here is the path of a
-- file of the tree with no link left on it, so that what was checked is what
-- is read.
module Nix.Eval.TreeFile
  ( treeFile,
    treeImport,
    pathOfTree,
  )
where

import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Nix.ErrorText (escapedControls)
import Nix.Eval.Policy (bytesComponents, directoryExpression, hostPathRules)
import Nix.Eval.TreePath (PathRefusal (..), SourceTree (..), TreeLinks (..), TreePath, TreeWalk (..), shownTreePath, treePathFrom, treePathValue, treeRoot, walkTree)
import Nix.Eval.Types (MonadEval (..), PathExistence (..))

-- | Where the file at a path of a source tree is ('walkTree'): the path is
-- one with no link on the way, so that it is read in the tree by whatever
-- reads it.  A flake's files are all found here, those that open it and the
-- one that is evaluated, so that a flake cannot have a file of the host's
-- read in place of one of its own.
treeFile :: (MonadEval m) => TreeLinks -> SourceTree -> TreePath -> m TreePath
treeFile links tree path =
  walkTree hostPathRules links (treeLinkAt . treePathValue tree) (bytesComponents (TE.encodeUtf8 (stRoot tree))) path >>= \case
    LeadsTo found -> pure found
    LeadsNowhere -> refused path "' leads to no place in its source tree"
    MeetsLink link
      | link == treeRoot -> throwEvalError ("file '" <> stShown tree <> "' is a symlink")
      | link == path -> refused link "' is a symlink"
      | otherwise -> refused link "' (or its ancestor) is a symlink"
    EndlessLinks -> throwEvalError ("infinite symlink recursion in path '" <> shownTreePath tree path <> "'")
  where
    refused at reason = throwEvalError ("path '" <> shownTreePath tree at <> reason)

-- | 'treeFile' for a file that is imported: where a directory is there, the
-- 'directoryExpression' in it, as an import reads that of a directory it is
-- given.  What is there is then no directory, for which an import would do so
-- again.
treeImport :: (MonadEval m) => SourceTree -> TreePath -> m TreePath
treeImport tree path = do
  found <- treeFile FollowLinks tree path
  directory <- isDirectory found
  if directory then pathOfTree tree (treePathFrom hostPathRules found) directoryExpression >>= treeFile FollowLinks tree >>= noDirectory else pure found
  where
    isDirectory = doesPathExist ExistsAsDirectory . treePathValue tree
    noDirectory found = do
      directory <- isDirectory found
      if directory then throwEvalError ("file '" <> shownTreePath tree found <> "' is not a regular file") else pure found

-- | What a reading of a path in a source tree makes of its text, a refusal
-- naming the text and the tree.
pathOfTree :: (MonadEval m) => SourceTree -> (Text -> Either PathRefusal TreePath) -> Text -> m TreePath
pathOfTree tree reading text = either (throwEvalError . refusal) pure (reading text)
  where
    refusal = \case
      ClimbsOut -> "'" <> escapedControls text <> "' leads out of the source tree '" <> stShown tree <> "'"
      UnusableName name -> "'" <> escapedControls text <> "' is no path of the source tree '" <> stShown tree <> "': no file here has the name '" <> escapedControls name <> "'"
