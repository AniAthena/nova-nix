{-# LANGUAGE LambdaCase #-}

-- | Paths in a source tree, and where the tree's links lead one.
--
-- A tree that was fetched is a stranger's: its links lead where its author
-- made them lead, and so do the directory a reference gives in it and the
-- path a flake gives to another beside it.  A file of a tree is therefore
-- found by its names from the tree's root, a t'TreePath', and the links on the
-- way are followed as if the tree were the whole file system ('walkTree').
-- What is outside is neither read nor asked about, and the path a walk ends
-- at has no link left on it, so that a reader of that path reads what the
-- walk found, by whatever rules it follows a link.
module Nix.Eval.TreePath
  ( -- * Trees
    SourceTree (..),
    treePathValue,
    treePathOf,
    shownTreePath,

    -- * Paths in one
    TreePath,
    PathRefusal (..),
    treeRoot,
    treePathNames,
    treePathText,
    treeDirectory,
    treePathFrom,
    belowDirectory,

    -- * Walking one
    TreeLinks (..),
    TreeWalk (..),
    walkTree,
    readTreeTarget,
  )
where

import Control.Monad (foldM)
import Data.ByteString (ByteString)
import Data.List (stripPrefix)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.ErrorText (escapedControls)
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.Policy (LinkRead (..), LinkTarget (..), PathRules (..), isDriveBytes, linkTarget, symlinkFollowLimit)
import Nix.Pc.AnyCase (namesNoWindowsFile)

-- ---------------------------------------------------------------------------
-- Trees
-- ---------------------------------------------------------------------------

-- | A source tree.
data SourceTree = SourceTree
  { -- | The path of its root, as a path value.
    stRoot :: !Text,
    -- | What messages write for that path, with no slash at its end.
    stShown :: !Text
  }
  deriving (Eq, Show)

-- | A path of a tree as a path value.
treePathValue :: SourceTree -> TreePath -> Text
treePathValue tree path = canonPathValue (stRoot tree <> "/" <> treePathText path)

-- | The path of a tree that a path value is, if it is one.
treePathOf :: PathRules -> SourceTree -> Text -> Either PathRefusal TreePath
treePathOf rules tree path = maybe (Left ClimbsOut) (usable rules) (stripPrefix (pathNames (stRoot tree)) (pathNames path))

-- | A path of a tree as messages write it.  The names are a stranger's.
shownTreePath :: SourceTree -> TreePath -> Text
shownTreePath tree path
  | path == treeRoot = stShown tree
  | otherwise = stShown tree <> "/" <> escapedControls (treePathText path)

-- ---------------------------------------------------------------------------
-- Paths in one
-- ---------------------------------------------------------------------------

-- | A path in a tree: the names from its root, none of which leads up or is
-- more than one name on the host.
newtype TreePath = TreePath [Text]
  deriving (Eq, Show)

-- | Why there is no such path in a tree.
data PathRefusal
  = -- | It climbs above the tree's root.
    ClimbsOut
  | -- | It has a name that the host gives no file, or reads as a path.
    UnusableName !Text
  deriving (Eq, Show)

-- | The root of a tree.
treeRoot :: TreePath
treeRoot = TreePath []

-- | The names that lead from the root to a path.
treePathNames :: TreePath -> [Text]
treePathNames (TreePath names) = names

-- | A path's names with slashes between them, empty for the root.
treePathText :: TreePath -> Text
treePathText = T.intercalate "/" . treePathNames

-- | The directory of a tree that a reference names.  A @..@ at the root
-- stays there, as in a file system.
treeDirectory :: PathRules -> Text -> Either PathRefusal TreePath
treeDirectory rules = usable rules . reverse . foldl' step [] . pathNames
  where
    step above name = case name of
      "." -> above
      ".." -> drop 1 above
      _ -> name : above

-- | The path a relative one leads to from a directory of a tree, unless it
-- climbs out of the tree.
treePathFrom :: PathRules -> TreePath -> Text -> Either PathRefusal TreePath
treePathFrom rules (TreePath from) path = foldM step (reverse from) (pathNames path) >>= usable rules . reverse
  where
    step above name = case (name, above) of
      (".", _) -> Right above
      ("..", []) -> Left ClimbsOut
      ("..", _ : further) -> Right further
      _ -> Right (name : above)

-- | A path below a directory of a tree, given from that directory.
belowDirectory :: TreePath -> TreePath -> TreePath
belowDirectory (TreePath directory) (TreePath path) = TreePath (directory ++ path)

-- | The names a path is written with.
pathNames :: Text -> [Text]
pathNames = filter (not . T.null) . T.split (== '/')

-- | A path from its names, if a tree can have each.
usable :: PathRules -> [Text] -> Either PathRefusal TreePath
usable rules = fmap TreePath . traverse (\name -> if isTreeName rules name then Right name else Left (UnusableName name))

-- | Whether a name is that of one entry of a directory on the host.  Windows
-- reads a backslash as a slash, a colon as the end of a drive or the start of
-- a stream, and some names as a device or as another name.
isTreeName :: PathRules -> Text -> Bool
isTreeName rules name = name `notElem` ["", ".", ".."] && T.all (`notElem` separators) name && not (rules == WindowsPaths && namesNoWindowsFile name)
  where
    separators :: String
    separators = case rules of
      PosixPaths -> "/\0"
      WindowsPaths -> "/\0\\:"

-- ---------------------------------------------------------------------------
-- Walking one
-- ---------------------------------------------------------------------------

-- | What becomes of a link on the way to a file of a tree.
data TreeLinks
  = -- | It is followed, inside the tree.
    FollowLinks
  | -- | The walk ends at it.
    StopAtLinks
  deriving (Eq, Show)

-- | How a walk to a path of a tree went.
data TreeWalk
  = -- | It ended at the path, on which there is no link.  Whether anything is
    -- there is not said.
    LeadsTo !TreePath
  | -- | A link on the way names no path of a tree: a volume, a share or a
    -- device on Windows, or a name that is not text.
    LeadsNowhere
  | -- | A link is at the path given, and links are not followed; or that is
    -- the root, and the tree is a link and no tree.
    MeetsLink !TreePath
  | -- | More links are on the way than a path may lead through.
    EndlessLinks
  deriving (Eq, Show)

-- | Walk to a path of a tree, given the components of the tree's own path
-- and a reader of the link at a path of the tree.  The tree's root is the
-- root of the walk: a @..@ there stays, and an absolute target starts there,
-- as upstream has it, one on a drive as well.  One below the tree's own path
-- is the path it names in the tree.
--
-- A link is met where the directory that holds it is, as a file system meets
-- it, so the reader is only asked about a path on which every directory is
-- one of the tree and no link.
walkTree :: (Monad m) => PathRules -> TreeLinks -> (TreePath -> m LinkRead) -> [ByteString] -> TreePath -> m TreeWalk
walkTree rules links readLink root (TreePath names) =
  readLink treeRoot >>= \case
    NoLink -> go symlinkFollowLimit [] names
    _ -> pure (MeetsLink treeRoot)
  where
    go left above = \case
      [] -> pure (LeadsTo (TreePath (reverse above)))
      "." : rest -> go left above rest
      ".." : rest -> go left (drop 1 above) rest
      name : rest
        | isTreeName rules name -> readLink here >>= follow
        | otherwise -> pure LeadsNowhere
        where
          here = TreePath (reverse (name : above))
          follow = \case
            NoLink -> go left (name : above) rest
            _ | links == StopAtLinks -> pure (MeetsLink here)
            LinkTo _ | left <= 0 -> pure EndlessLinks
            LinkTo target -> case linkTarget rules target of
              Just (RelativeTarget steps) -> from above steps
              Just (AbsoluteTarget steps) -> from [] (fromMaybe (withoutDrive steps) (stripPrefix (withoutDrive root) (withoutDrive steps)))
              Nothing -> pure LeadsNowhere
            LinkInPlace -> pure LeadsNowhere
            LinkUnspelled -> pure LeadsNowhere
          from start steps = either (const (pure LeadsNowhere)) (go (left - 1) start . (++ rest)) (traverse TE.decodeUtf8' steps)
    withoutDrive = dropWhile (\component -> rules == WindowsPaths && isDriveBytes component)

-- | What a walk through a tree makes of a link's target, given the bytes the
-- host holds for it.  Unlike a walk of the file system it enters no volume:
-- one is outside every tree.
readTreeTarget :: PathRules -> Maybe ByteString -> LinkRead
readTreeTarget rules target = case target of
  Nothing -> LinkUnspelled
  Just spelled
    | isJust (linkTarget rules spelled) -> LinkTo spelled
    | otherwise -> LinkInPlace
