-- | The names Windows gives no file.
module Nix.WindowsName
  ( namesNoWindowsFile,
  )
where

import Data.Char (isControl)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Pc.AnyCase (AnyCase (..))

-- | Whether Windows gives no file a name: it holds a character that is not
-- for names, ends with a dot or a space, which Windows drops, or is a
-- device's, whatever follows its first dot.  Of the characters that separate
-- the parts of a path nothing is said.
namesNoWindowsFile :: Text -> Bool
namesNoWindowsFile name =
  T.any (\c -> isControl c || c `elem` ("<>\"|?*" :: String)) name
    || any (`T.isSuffixOf` name) [".", " "]
    || AnyCase (T.dropWhileEnd (== ' ') (T.takeWhile (/= '.') name)) `elem` deviceNames

deviceNames :: [AnyCase]
deviceNames =
  map AnyCase $
    ["CON", "PRN", "AUX", "NUL", "CONIN$", "CONOUT$"]
      <> [port <> T.singleton number | port <- ["COM", "LPT"], number <- "123456789\185\178\179"]
