-- | The settings a flake asks for, its @nixConfig@, brought to the user:
-- which of them a command uses, asked where the user has not said, and the
-- answers the user has kept.  What becomes of each is decided in
-- "Nix.Flake.Settings".
module Command.FlakeSettings
  ( takenSettings,
  )
where

import Command.Session (cliLogger, failError, failWith, ioFailureMessage)
import Control.Exception (IOException, try)
import Control.Monad (filterM, unless, when)
import Control.Monad.Except (runExceptT)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Foldable (for_)
import Data.Maybe (isJust)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Nix.DataHome (dataDirectory, readDataHome, shownInDataDirectory)
import Nix.FileWrite (replaceFile)
import Nix.Flake.Settings (AcceptSettings, AskedSetting, Consent (..), TrustedSettings, allowQuestion, ignoredWarning, noTrustedSettings, readTrustedSettings, rememberAnswer, rememberQuestion, renderTrustedSettings, savedNotice, saysYes, settingConsent)
import Nix.HostPath (asciiPath)
import Nix.Logger (Logger, logMessage, logWarning)
import Nix.Profile.Generation (readHome)
import System.Directory (canonicalizePath, createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import System.IO (hFlush, hIsTerminalDevice, isEOF, stderr, stdin)
import System.IO.Error (isDoesNotExistError)
import System.OsPath (OsPath)
import qualified System.OsPath as OP

-- | The settings a command uses of those a flake asks for.  One the user
-- does not take is warned of.
takenSettings :: AcceptSettings -> [AskedSetting] -> IO [AskedSetting]
takenSettings accept asked
  | all ((== Granted) . settingConsent accept noTrustedSettings) asked = pure asked
  | otherwise = do
      logger <- cliLogger
      answers <- findAnswers logger
      trusted <- keptAnswers answers
      terminal <- (&&) <$> hIsTerminalDevice stdin <*> hIsTerminalDevice stderr
      let allowed setting = case settingConsent accept trusted setting of
            Granted -> pure True
            Remembered answer -> answer <$ logMessage logger (savedNotice (anShown answers) setting)
            Unsaid
              | terminal -> askedOf answers setting
              | otherwise -> pure False
          used setting = do
            taken <- allowed setting
            taken <$ unless taken (logWarning logger (ignoredWarning setting))
      filterM used asked

-- | Ask the user whether a setting is used, and whether to keep the answer.
askedOf :: Answers -> AskedSetting -> IO Bool
askedOf answers setting = do
  allowed <- ask (allowQuestion setting)
  when (isJust (rememberAnswer setting allowed noTrustedSettings)) $ do
    keep <- ask (rememberQuestion allowed)
    when keep (keepAnswer answers setting allowed)
  pure allowed

-- | Put a question to the terminal, which an input that ends answers with no.
ask :: T.Text -> IO Bool
ask question = do
  TIO.hPutStr stderr (question <> " ")
  hFlush stderr
  ended <- isEOF
  if ended then pure False else saysYes . TE.decodeUtf8Lenient <$> BC.hGetLine stdin

-- ---------------------------------------------------------------------------
-- The answers the user has kept
-- ---------------------------------------------------------------------------

-- | The file of the answers, and what messages call it.
data Answers = Answers
  { anFile :: !FilePath,
    anShown :: !T.Text
  }

findAnswers :: Logger -> IO Answers
findAnswers logger = do
  home <- readDataHome (readHome logger) >>= either failError pure
  file <- OP.decodeFS (dataDirectory home OP.</> trustedSettingsFile)
  pure (Answers file (shownInDataDirectory home trustedSettingsFile))

trustedSettingsFile :: OsPath
trustedSettingsFile = asciiPath "trusted-settings.json"

-- | The answers in the file, none where there is no file.  One that cannot
-- be read fails the command: it may say that a value is not trusted, and a
-- new answer would be written over it.
keptAnswers :: Answers -> IO TrustedSettings
keptAnswers answers =
  try (BS.readFile (anFile answers)) >>= either unread (either malformed pure . readTrustedSettings)
  where
    unread :: IOException -> IO TrustedSettings
    unread failure
      | isDoesNotExistError failure = pure noTrustedSettings
      | otherwise = failWith ("error: cannot read the trusted settings: " <> T.pack (ioFailureMessage failure))
    malformed why = failError ("cannot read the trusted settings in " <> anShown answers <> ": " <> why)

-- | Keep an answer, beside those that are in the file by now.  Where the
-- file is a link, the file it leads to is written.
keepAnswer :: Answers -> AskedSetting -> Bool -> IO ()
keepAnswer answers setting allowed = do
  kept <- keptAnswers answers
  for_ (rememberAnswer setting allowed kept) $ \updated -> do
    createDirectoryIfMissing True (takeDirectory (anFile answers))
    file <- canonicalizePath (anFile answers)
    runExceptT (replaceFile file (renderTrustedSettings updated)) >>= either (failWith . ("error: " <>)) pure
