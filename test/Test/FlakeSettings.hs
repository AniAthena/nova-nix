-- | Tests of what becomes of the settings a flake asks for: which are used,
-- what is asked, and the answers that are kept.
module Test.FlakeSettings
  ( testFlakeSettings,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (isPrint)
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Config (ConfigAssignment (..))
import Nix.Flake.File (ConfigSetting (..), FlakeSetting (..))
import Nix.Flake.Settings (AcceptSettings (..), AskedSetting (..), Consent (..), allowQuestion, askedSettings, ignoredWarning, noTrustedSettings, readTrustedSettings, rememberAnswer, rememberQuestion, renderTrustedSettings, savedNotice, saysYes, settingAssignments, settingConsent)
import Test.Harness (TestResult (..), andThen, assertEqual, runTest)
import qualified Test.QuickCheck as QC

-- | What becomes of a flake's settings.
testFlakeSettings :: IO [Bool]
testFlakeSettings = do
  putStrLn "flake-settings"
  keepsAnswers <- property (QC.forAll (QC.listOf genAnswer) answersAreKept)
  showsNothingHidden <- property (QC.forAll genValue questionShowsAll)
  sequence
    [ runTest "a setting's value is spelled as nix.conf spells it" $
        assertEqual
          "settings"
          [ AskedSetting "a-list" "one two",
            AskedSetting "a-number" "-3",
            AskedSetting "a-path" "/nix/store/x-source/hook",
            AskedSetting "a-string" "as it is",
            AskedSetting "no" "false",
            AskedSetting "yes" "true"
          ]
          (askedSettings (Map.insert "a-path" (SettingPath "/nix/store/x-source/hook") (Map.map SettingValue written)))
          `andThen` assertEqual
            "assignments"
            [ConfigAssignment "a-list" "one two", ConfigAssignment "a-number" "-3", ConfigAssignment "a-string" "as it is", ConfigAssignment "no" "false", ConfigAssignment "yes" "true"]
            (settingAssignments written),
      runTest "a shell's prompt and a commit's summary are used without asking, and nothing else is" $
        assertEqual
          "consents"
          (replicate 6 Granted ++ replicate 7 Unsaid)
          ( map
              (\name -> settingConsent AcceptTrusted noTrustedSettings (AskedSetting name "value"))
              [ "bash-prompt",
                "bash-prompt-prefix",
                "bash-prompt-suffix",
                "extra-bash-prompt",
                "commit-lock-file-summary",
                "commit-lockfile-summary",
                "flake-registry",
                "extra-flake-registry",
                "substituters",
                "extra-substituters",
                "accept-flake-config",
                "extra-extra-bash-prompt",
                "Bash-prompt"
              ]
          ),
      runTest "every setting is used where the user accepts them all" $
        assertEqual "consent" Granted (settingConsent AcceptEvery (answered "sandbox" "false" False) (AskedSetting "sandbox" "false")),
      runTest "an answer that was kept is for that value alone" $
        assertEqual
          "consents"
          [Remembered True, Unsaid, Unsaid, Remembered False]
          [ settingConsent AcceptTrusted (answered "substituters" "https://a.invalid" True) (AskedSetting "substituters" "https://a.invalid"),
            settingConsent AcceptTrusted (answered "substituters" "https://a.invalid" True) (AskedSetting "substituters" "https://a.invalid https://b.invalid"),
            settingConsent AcceptTrusted (answered "substituters" "https://a.invalid" True) (AskedSetting "extra-substituters" "https://a.invalid"),
            settingConsent AcceptTrusted (answered "sandbox" "false" False) (AskedSetting "sandbox" "false")
          ],
      runTest "the questions, the warning and the notice read as upstream's" $
        assertEqual
          "said"
          [ "do you want to allow configuration setting 'sandbox' to be set to 'false' (y/N)?",
            "do you want to permanently mark this value as trusted (y/N)?",
            "do you want to permanently mark this value as untrusted (y/N)?",
            "ignoring untrusted flake configuration setting 'sandbox'.\nPass '--accept-flake-config' to trust it",
            "Using saved setting for 'sandbox = false' from ~/.local/share/nix/trusted-settings.json."
          ]
          [ allowQuestion (AskedSetting "sandbox" "false"),
            rememberQuestion True,
            rememberQuestion False,
            ignoredWarning (AskedSetting "sandbox" "false"),
            savedNotice "~/.local/share/nix/trusted-settings.json" (AskedSetting "sandbox" "false")
          ],
      runTest "what a terminal acts on is written out in what is asked" $
        assertEqual
          "question"
          "do you want to allow configuration setting 'post\\x{1b}[2K' to be set to '/bin/evil\\r\\x{1b}[8mhidden\\x{202e}\\n' (y/N)?"
          (allowQuestion (AskedSetting "post\ESC[2K" (TE.encodeUtf8 "/bin/evil\r\ESC[8mhidden\x202E\n"))),
      runTest "no question shows a character that does not print" showsNothingHidden,
      runTest "only a y alone is yes" $
        assertEqual "answers" [True, True, True, False, False, False, False] (map saysYes ["y", "Y", " y \r", "", "n", "yes", "yy"]),
      runTest "the file of answers reads back as what was kept, a later answer over an earlier one" keepsAnswers,
      runTest "the file of answers is upstream's" $
        assertEqual "file" "{\"sandbox\":{\"false\":false},\"substituters\":{\"https://a.invalid\":true}}" (renderTrustedSettings (answers [(AskedSetting "substituters" "https://a.invalid", True), (AskedSetting "sandbox" "false", False)])),
      runTest "a file that holds something else is refused" $
        assertEqual "refused" (replicate 6 True) (map (isLeft . readTrustedSettings) ["", "[]", "{\"a\":true}", "{\"a\":{\"b\":\"true\"}}", "{\"a\":{\"b\":true}", "{\"a\\\xff\":{}}"]),
      runTest "a value that is not UTF-8 is not kept" $
        assertEqual "kept" Nothing (renderTrustedSettings <$> rememberAnswer (AskedSetting "a" "\xff") True noTrustedSettings)
    ]
  where
    written =
      Map.fromList
        [ ("yes", ConfigBool True),
          ("no", ConfigBool False),
          ("a-string", ConfigString "as it is"),
          ("a-number", ConfigInt (-3)),
          ("a-list", ConfigStrings ["", "one", "two"])
        ]
    answered name value allowed = answers [(AskedSetting name value, allowed)]
    answers = foldl' (\kept (setting, allowed) -> fromMaybe kept (rememberAnswer setting allowed kept)) noTrustedSettings
    answersAreKept given =
      let kept = answers given
          lastAnswers = Map.fromList [((asName setting, asValue setting), allowed) | (setting, allowed) <- given]
       in readTrustedSettings (renderTrustedSettings kept) QC.=== Right kept
            QC..&&. [settingConsent AcceptTrusted kept (AskedSetting name value) | (name, value) <- Map.keys lastAnswers] QC.=== map Remembered (Map.elems lastAnswers)
    questionShowsAll value = QC.property (T.all isPrint (allowQuestion (AskedSetting (TE.decodeUtf8Lenient value) value)))

property :: (QC.Testable prop) => prop -> IO TestResult
property prop = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
  pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | An answer about one of a few settings, so that some are about one twice,
-- none of which is used without asking.
genAnswer :: QC.Gen (AskedSetting, Bool)
genAnswer = (,) <$> (AskedSetting <$> QC.elements ["substituters", "sandbox", "x"] <*> (TE.encodeUtf8 <$> genText)) <*> QC.arbitrary

genText :: QC.Gen Text
genText = T.pack <$> QC.listOf (QC.frequency [(4, QC.elements "ab \"\\"), (1, QC.elements "\n\ESC\x00E9\x202E")])

-- | Bytes, of which some are no UTF-8.
genValue :: QC.Gen ByteString
genValue = QC.oneof [TE.encodeUtf8 . T.pack <$> QC.arbitrary, BS.pack <$> QC.arbitrary]
