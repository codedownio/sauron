module Sauron.UI.SearchCompletion (
  searchCompletionPopup
  ) where

import Brick
import Brick.Forms (formState)
import Brick.Widgets.Border (border, borderAttr)
import qualified Data.Text as T
import Graphics.Text.Width (safeWctwidth)
import Lens.Micro
import Relude
import Sauron.Search.Completion
import Sauron.Types
import Sauron.UI.AttrMap


-- | The completion popup shown under the search box while it's being edited, drawn as its own
-- layer so it can overlap the list below.
searchCompletionPopup :: AppState -> Maybe (Widget ClickableName)
searchCompletionPopup s = do
  (form, _) <- s ^. appForm
  SearchCompletionState {..} <- s ^. appSearchCompletion
  guard (not searchCompletionStateHidden)
  let text = formState form
  let SearchCompletions {..} = searchCompletions searchCompletionStateSyntax text
  let selected = selectedSuggestion text searchCompletionsSuggestions searchCompletionStatePicked
  let shownSuggestions = take maxVisibleSuggestions (drop (max 0 (fromMaybe 0 selected - maxVisibleSuggestions + 1)) (zip [0..] searchCompletionsSuggestions))
  let tokenWidth = foldl' max 0 (safeWctwidth . searchSuggestionToken . snd <$> shownSuggestions)

  -- Leave out the token being typed while it could still become something valid: while it
  -- matches suggestions, or is a filter whose value hasn't been started
  let check = searchSyntaxCheck searchCompletionStateSyntax
  let stillTyping = not (null searchCompletionsSuggestions) || ":" `T.isSuffixOf` text
  let mProblem = check (if stillTyping then finishedText text else text)

  return $ relativeTo SearchFormAnchor (Location (0, 1))
         $ hLimit popupWidth
         $ overrideAttr borderAttr searchCompletionBorderAttr
         $ border
         $ vBox $ catMaybes [
             drawProblem <$> mProblem
             , withAttr searchCompletionDescriptionAttr . txtWrap <$> searchCompletionsHint
             , if null shownSuggestions then Nothing else Just $ vBox [
                 drawSuggestion tokenWidth (Just ix' == selected) suggestion
                 | (ix', suggestion) <- shownSuggestions
                 ]
             , Just (footer (not (null searchCompletionsSuggestions)) (isJust selected))
             ]
  where
    drawProblem (SearchError err) = withAttr erroredAttr (txtWrap err)
    drawProblem (SearchWarning warning) = withAttr searchCompletionWarningAttr (txtWrap warning)

    drawSuggestion tokenWidth isSelected (SearchSuggestion {..}) =
      (if isSelected then withAttr searchCompletionSelectedAttr else id) $ hBox [
        hLimit (tokenWidth + 2) $ padRight Max (txt searchSuggestionToken)
        , padRight Max ((if isSelected then id else withAttr searchCompletionDescriptionAttr) (txt searchSuggestionDescription))
        ]

    footer hasSuggestions hasSelection = hBox $
      [hotkey "Enter" (if hasSelection then "complete" else "search")]
      <> [hotkey "↑↓" "select" | hasSuggestions]
      <> [hotkey "Ctrl+G" "hide"]
    hotkey k msg = padRight (Pad 2) $ hBox [str "[", withAttr hotkeyAttr (str k), str "] ", withAttr hotkeyMessageAttr (str msg)]

popupWidth :: Int
popupWidth = 70

maxVisibleSuggestions :: Int
maxVisibleSuggestions = 8
