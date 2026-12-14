module Sauron.UI.Modals.MergeModal (
  renderMergeModal
  ) where

import Brick
import Brick.Widgets.Border
import Brick.Widgets.Center
import Brick.Widgets.Edit (renderEditor)
import Data.String.Interpolate
import qualified Data.Text as T
import GitHub
import Relude
import Sauron.Types
import Sauron.UI.AttrMap
import Sauron.UI.Modals.Common (modalWidth)


renderMergeModal :: AppState -> ModalState Fixed -> Widget ClickableName
renderMergeModal app (MergeModalState {_mergeIssue=(Issue {issueNumber=(IssueNumber number), issueTitle}), ..}) =
  vBox [
    hCenter $ withAttr boldText $ str headerText
    , hCenter $ withAttr italicText $ txt issueTitle

    , hBorder

    , padAll 1 $ vBox $ fmap methodRow (zip [1 :: Int ..] [minBound .. maxBound]) <> titleSection

    , hBorder

    , hCenter $ case _mergeSubmissionState of
        SubmittingMerge -> withAttr hotkeyMessageAttr $ str "Merging..."
        _ -> hBox $ intersperse (str "  ") $ [
          keyHint "↑/↓" "Select"
          ]
          <> [keyHint "Tab" "Commit title/message" | _mergeMethod /= MergeMethodRebase]
          <> [
          keyHint "Alt+Enter" "Merge"
          , keyHint "Esc/q" "Cancel"
          ]
  ]
  & border
  & withDefAttr normalAttr
  & hLimit (modalWidth app)
  & centerLayer
  where
    headerText = [i|Merge pull request #{untagName _mergeRepoOwner}/#{untagName _mergeRepoName}\##{number}|]

    methodRow (index, method) = hBox [
      withAttr selectedPageAttr $ str (if isSelected then " > " else "   ")
      , withAttr hotkeyAttr $ str (show index)
      , str ". "
      , vBox [
          withAttr (if isSelected then boldText else normalAttr) $ str (methodName method)
          , withAttr italicText $ txtWrap (methodDescription _mergeCommitCount method)
          ]
      ]
      where
        isSelected = method == _mergeMethod

    titleSection = case _mergeMethod of
      MergeMethodRebase -> []
      _ -> [
        str " "
        , editorLabel MergeFocusTitle "Commit title"
        , border $ vLimit 1 $ withAttr normalAttr $
            renderEditor (str . toString . T.intercalate "\n") (_mergeFocus == MergeFocusTitle) _mergeCommitTitleEditor
        , str " "
        , editorLabel MergeFocusBody "Commit message"
        , border $ vLimit 6 $ withAttr normalAttr $
            renderEditor (txt . T.unlines) (_mergeFocus == MergeFocusBody) _mergeCommitMessageEditor
        ]

    editorLabel focus label = hBox [
      withAttr (if _mergeFocus == focus then boldText else italicText) $ str label
      , withAttr italicText $ str "  (empty uses GitHub's default)"
      ]
renderMergeModal _ _ = str "Invalid modal state for MergeModal"

methodName :: MergeMethod -> String
methodName MergeMethodMerge = "Create a merge commit"
methodName MergeMethodSquash = "Squash and merge"
methodName MergeMethodRebase = "Rebase and merge"

-- | What the method does, mentioning the number of commits when it's known.
methodDescription :: Maybe Int -> MergeMethod -> Text
methodDescription commitCount = \case
  MergeMethodMerge -> [i|#{allCommits} from this branch will be added to the base branch via a merge commit.|]
  MergeMethodSquash
    | commitCount == Just 1 -> "The 1 commit from this branch will be added to the base branch."
    | otherwise -> [i|#{theCommits} from this branch will be combined into one commit on the base branch.|]
  MergeMethodRebase -> [i|#{theCommits} from this branch will be rebased and added to the base branch.|]
  where
    allCommits :: Text
    allCommits = case commitCount of
      Nothing -> "All commits"
      Just 1 -> "The 1 commit"
      Just n -> [i|All #{n} commits|]

    theCommits :: Text
    theCommits = case commitCount of
      Nothing -> "The commits"
      Just 1 -> "The 1 commit"
      Just n -> [i|The #{n} commits|]

keyHint :: String -> String -> Widget ClickableName
keyHint keys desc = hBox [
  str "["
  , withAttr hotkeyAttr $ str keys
  , str "] "
  , withAttr hotkeyMessageAttr $ str desc
  ]
