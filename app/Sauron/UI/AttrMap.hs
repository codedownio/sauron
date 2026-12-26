{-# OPTIONS_GHC -fno-warn-missing-export-lists #-}
{-# OPTIONS_GHC -fno-warn-missing-signatures #-}
{-# OPTIONS_GHC -fno-warn-type-defaults #-}

module Sauron.UI.AttrMap where

import Brick
import qualified Brick.Widgets.Edit as E
import Brick.Widgets.ProgressBar
import Brick.Widgets.Skylighting (attrMappingsForStyle)
import qualified Graphics.Vty as V
import Relude hiding (on)
import Sauron.Types (SubjectState(..), ToastLevel(..))
import Sauron.UI.AttrMap.Dim
import qualified Skylighting.Styles as Sky
import qualified Skylighting.Types as SkyTypes


mkAttrName :: String -> AttrName
mkAttrName = attrName

buildAdaptiveAttrMap :: V.ColorMode -> AttrMap
buildAdaptiveAttrMap colorMode = attrMap V.defAttr (attrToColor colorMode)

buildAdaptiveDimmedAttrMap :: V.ColorMode -> DimAmount -> AttrMap
buildAdaptiveDimmedAttrMap colorMode amount = attrMap dimmedDefault (dimAttrMappings amount (attrToColor colorMode))
  where
    dimmedDefault = V.defAttr `V.withForeColor` dimColor amount (V.RGBColor 229 229 229)


attrToColor :: V.ColorMode -> [(AttrName, V.Attr)]
attrToColor colorMode = ([
  -- Statuses
  (iconAttr, fg V.white)
  , (normalAttr, fg V.white)
  , (notFetchedAttr, fg (select midGray))
  , (fetchingAttr, fg V.blue)
  , (erroredAttr, fg V.red)

  -- Pagination
  , (searchAttr, fg (select midGray))
  , (selectedPageAttr, fg (select solarizedGreen) & flip V.withStyle V.bold)
  , (notSelectedPageAttr, fg (select midGray) & flip V.withStyle V.dim)
  , (pageEllipsesAttr, fg (select midGray))

  -- Stats box
  , (starsAttr, fg V.yellow)

  -- Workflow icons
  , (cancelledAttr, fg (select midGray))
  , (skippedAttr, fg (select midGray) & flip V.withStyle V.dim)
  , (greenCheckAttr, fg V.green)
  , (redXAttr, fg V.red)
  , (ellipsesAttr, fg (select midGray))
  , (neutralAttr, fg (select midGray))
  , (unknownAttr, fg V.white)
  , (queuedAttr, fg (select githubOrange))

  -- Notification styles
  , (unreadNotificationAttr, bg (select unreadNotificationBg))
  , (blueDotAttr, fg V.blue)
  , (highlightedCommentAttr, fg V.yellow)

  -- Focus styles
  , (focusedPaneBorderAttr, fg V.cyan & flip V.withStyle V.bold)
  , (normalPaneBorderAttr, fg V.white)

  -- Progress bar
  , (progressCompleteAttr, bg (select (V.Color240 235, V.Color240 235, V.brightBlack, V.black, V.black)))
  , (progressIncompleteAttr, bg (select (V.Color240 225, V.Color240 225, V.black, V.black, V.black)))

  -- Main list
  , (headingTextAttr, fg V.cyan & flip V.withStyle V.bold)
  , (toggleMarkerAttr, fg (select midGray))
  , (openMarkerAttr, fg (select midGray))
  , (openStateMarkerAttr, fg (select solarizedGreen))
  , (closedStateMarkerAttr, fg (select solarizedViolet))
  , (closedPrMarkerAttr, fg (select prClosedRed))
  , (draftMarkerAttr, fg (select brightGray))

  -- Bottom action buttons (GitHub style: white on gray/green)
  , (buttonGrayAttr, select brightWhite `on` select buttonGrayBg)
  , (buttonGreenAttr, select brightWhite `on` select buttonGreenBg)
  , (buttonGreenDisabledAttr, select brightGray `on` select buttonGreenDisabledBg)
  , (buttonGrayRedIconAttr, select prClosedRed `on` select buttonGrayBg)

  -- The pull request modal's selected tab
  , (selectedTabAttr, (select brightWhite `on` select buttonGrayBg)
                        & flip V.withStyle V.bold & flip V.withStyle V.underline)
  , (releaseMarkerAttr, fg (select solarizedBlue))


  -- Hotkey stuff
  , (hotkeyAttr, fg V.blue)
  , (disabledHotkeyAttr, fg (select midGray))
  , (hotkeyMessageAttr, fg (select brightWhite))
  , (disabledHotkeyMessageAttr, fg (select brightGray))

  -- Spinner
  , (circleSpinnerAttr, fg (select brightGray))
  , (idleCircleSpinnerAttr, fg (select midGray) & flip V.withStyle V.dim)

  -- General UI
  , (branchAttr, fg (select solarizedBlue))
  , (hashAttr, fg (select midGray))
  , (hashNumberAttr, fg (select solarizedViolet))
  , (usernameAttr, fg (select solarizedBlue))

  -- Markdown
  , (italicText, style V.italic)
  , (underlineText, style V.underline)
  , (boldText, style V.bold)
  , (boldUnderlineText, V.defAttr `V.withStyle` V.bold `V.withStyle` V.underline)
  , (strikeoutText, style V.strikethrough)
  , (codeText, select brightWhite `on` select dimGray)
  , (codeBlockText, fg (select midGray))
  , (horizontalRuleAttr, fg (select midGray))

  -- Command lines inside job logs
  , (commandAttr, fg (select solarizedBlue) & flip V.withStyle V.bold)

  -- Diff backgrounds: a faint tint behind a whole added/removed line, and a stronger
  -- shade of the same hue behind the words that changed within it
  , (diffAddedLineBgAttr, bg (select diffAddedLineBg))
  , (diffRemovedLineBgAttr, bg (select diffRemovedLineBg))
  , (diffAddedBgAttr, bg (select diffAddedBg))
  , (diffRemovedBgAttr, bg (select diffRemovedBg))

  -- The +/- gutter of a changed line. These set a background of their own rather than
  -- just a foreground, because an attribute whose background is Default would clear the
  -- line's faint tint where the gutter sits.
  , (diffAddedGutterAttr, V.green `on` select diffAddedLineBg)
  , (diffRemovedGutterAttr, V.red `on` select diffRemovedLineBg)

  -- Toast borders (solarized, by level)
  , (toastBorderAttr ToastDefault, fg (select solarizedBlue))
  , (toastBorderAttr ToastSuccess, fg (select solarizedGreen))
  , (toastBorderAttr ToastWarn, fg (select solarizedYellow))
  , (toastBorderAttr ToastError, fg (select solarizedRed))

  -- Forms
  , (E.editFocusedAttr, V.black `on` V.yellow)

  -- Search completion popup
  , (searchCompletionBorderAttr, fg (select solarizedBlue))
  , (searchCompletionSelectedAttr, select brightWhite `on` select buttonGrayBg)
  , (searchCompletionDescriptionAttr, fg (select midGray))
  , (searchCompletionWarningAttr, fg (select solarizedYellow))

  -- Event colors (GitHub-style)
  , (eventClosedColor, fg (select solarizedViolet))
  , (eventReopenedColor, fg (select solarizedGreen))
  , (eventAssignedColor, fg (select solarizedBlue))
  , (eventUnassignedColor, fg (select midGray))
  , (eventLabeledColor, fg (select solarizedBlue))
  , (eventUnlabeledColor, fg (select midGray))
  , (eventMilestoneColor, fg (select solarizedGreen))
  , (eventRenamedColor, fg (select solarizedOrange))
  , (eventLockedColor, fg (select solarizedYellow))
  , (eventUnlockedColor, fg (select midGray))
  , (eventReferencedColor, fg (select midGray))
  , (eventMergedColor, fg (select solarizedViolet))
  , (eventMentionedColor, fg (select solarizedBlue))
  , (eventSubscribedColor, fg (select solarizedGreen))
  , (eventUnsubscribedColor, fg (select midGray))
  , (eventReviewColor, fg (select solarizedYellow))
  , (eventDuplicateColor, fg (select midGray))
  , (eventProjectColor, fg (select solarizedGreen))
  , (eventConvertedColor, fg (select solarizedBlue))
  , (eventRefDeletedColor, fg V.red)
  , (eventRefRestoredColor, fg (select solarizedGreen))
  , (eventRefUnknownColor, fg V.red)

  -- Timeline colors
  , (timelineBorderAttr, fg (select solarizedBlue))

  -- Log levels
  , (errorLogAttr, fg V.red)
  , (warningLogAttr, fg V.yellow)
  , (infoLogAttr, fg V.white)
  , (debugLogAttr, fg (select midGray))
  ]
  <> attrMappingsForStyleNoBg Sky.breezeDark
  )
  where
    select = selectColor colorMode

iconAttr = mkAttrName "icon"
normalAttr = mkAttrName "normal"
notFetchedAttr = mkAttrName "not_fetched"
fetchingAttr = mkAttrName "fetching"
erroredAttr = mkAttrName "errored"

hotkeyAttr = mkAttrName "hotkey"
disabledHotkeyAttr = mkAttrName "disableHotkey"
hotkeyMessageAttr = mkAttrName "hotkeyMessage"
disabledHotkeyMessageAttr = mkAttrName "disabledHotkeyMessage"

circleSpinnerAttr = mkAttrName "circleSpinner"
idleCircleSpinnerAttr = mkAttrName "idleCircleSpinner"

-- | The solarized colour used for a toast's border, by level.
toastBorderAttr :: ToastLevel -> AttrName
toastBorderAttr ToastDefault = mkAttrName "toastBorderDefault"
toastBorderAttr ToastSuccess = mkAttrName "toastBorderSuccess"
toastBorderAttr ToastWarn    = mkAttrName "toastBorderWarn"
toastBorderAttr ToastError   = mkAttrName "toastBorderError"

-- * Search and pagination

searchAttr = mkAttrName "search"
selectedPageAttr = mkAttrName "selectedPage"
notSelectedPageAttr = mkAttrName "notSelectedPage"
pageEllipsesAttr = mkAttrName "pageEllipses"
searchCompletionBorderAttr = mkAttrName "searchCompletionBorder"
searchCompletionSelectedAttr = mkAttrName "searchCompletionSelected"
searchCompletionDescriptionAttr = mkAttrName "searchCompletionDescription"
searchCompletionWarningAttr = mkAttrName "searchCompletionWarning"

-- * Stats box

starsAttr = mkAttrName "stars"

-- * Workflow icons

cancelledAttr = mkAttrName "cancelled"
skippedAttr = mkAttrName "skipped"
greenCheckAttr = mkAttrName "greenCheck"
redXAttr = mkAttrName "redX"
ellipsesAttr = mkAttrName "ellipses"
neutralAttr = mkAttrName "neutral"
unknownAttr = mkAttrName "neutral"
queuedAttr = mkAttrName "queued"

-- * General UI

branchAttr = mkAttrName "branch"
hashAttr = mkAttrName "hash"
hashNumberAttr = mkAttrName "hashNumber"
usernameAttr = mkAttrName "username"

-- * Notification styles

unreadNotificationAttr = mkAttrName "unreadNotification"
blueDotAttr = mkAttrName "blueDot"
highlightedCommentAttr = mkAttrName "highlightedComment"

-- * Focus styles

focusedPaneBorderAttr = mkAttrName "focusedPaneBorder"
normalPaneBorderAttr = mkAttrName "normalPaneBorder"

-- * Main list

headingTextAttr = mkAttrName "headingText"
toggleMarkerAttr = mkAttrName "toggleMarker"
openMarkerAttr = mkAttrName "openMarker"
openStateMarkerAttr = mkAttrName "openStateMarker"
closedStateMarkerAttr = mkAttrName "closedStateMarker"
closedPrMarkerAttr = mkAttrName "closedPrMarker"
draftMarkerAttr = mkAttrName "draftMarker"
buttonGrayAttr = mkAttrName "buttonGray"
buttonGreenAttr = mkAttrName "buttonGreen"
buttonGreenDisabledAttr = mkAttrName "buttonGreenDisabled"
buttonGrayRedIconAttr = mkAttrName "buttonGrayRedIcon"
selectedTabAttr = mkAttrName "selectedTab"
releaseMarkerAttr = mkAttrName "releaseMarker"

subjectStateIcon :: SubjectState -> (String, AttrName)
subjectStateIcon IssueOpen = ("⊙", openStateMarkerAttr)
subjectStateIcon IssueClosed = ("☑", closedStateMarkerAttr)
subjectStateIcon PullOpen = ("⎇", openStateMarkerAttr)
subjectStateIcon PullClosed = ("⊘", closedPrMarkerAttr)
subjectStateIcon PullMerged = ("⎇", closedStateMarkerAttr)
subjectStateIcon PullDraft = ("◌", draftMarkerAttr)

-- | Releases have no open/closed state, so they get a standalone tag icon
-- (keyed off the notification subject type rather than a 'SubjectState').
-- U+1F3F7 (🏷) falls inside the EmojiOnly width-table ranges (Misc Symbols and
-- Pictographs), so its display width is measured against the terminal at startup.
-- Use the bare codepoint (no U+FE0F) so the rendered glyph matches what was measured.
releaseIcon :: (String, AttrName)
releaseIcon = ("\x1F3F7", releaseMarkerAttr)


-- * Text

italicText = mkAttrName "italic-text"
underlineText = mkAttrName "underline-text"
boldText = mkAttrName "bold-text"
boldUnderlineText = mkAttrName "bold-underline-text"
strikeoutText = mkAttrName "strikeout-text"
codeText = mkAttrName "code-text"
codeBlockText = mkAttrName "code-block-text"
horizontalRuleAttr = mkAttrName "horizontal-rule"
commandAttr = mkAttrName "command"

-- * Diff backgrounds

diffAddedLineBgAttr = mkAttrName "diff-added-line-bg"
diffRemovedLineBgAttr = mkAttrName "diff-removed-line-bg"
diffAddedBgAttr = mkAttrName "diff-added-bg"
diffRemovedBgAttr = mkAttrName "diff-removed-bg"
diffAddedGutterAttr = mkAttrName "diff-added-gutter"
diffRemovedGutterAttr = mkAttrName "diff-removed-gutter"

-- * Event colors

eventClosedColor = mkAttrName "eventClosedColor"
eventReopenedColor = mkAttrName "eventReopenedColor"
eventAssignedColor = mkAttrName "eventAssignedColor"
eventUnassignedColor = mkAttrName "eventUnassignedColor"
eventLabeledColor = mkAttrName "eventLabeledColor"
eventUnlabeledColor = mkAttrName "eventUnlabeledColor"
eventMilestoneColor = mkAttrName "eventMilestoneColor"
eventRenamedColor = mkAttrName "eventRenamedColor"
eventLockedColor = mkAttrName "eventLockedColor"
eventUnlockedColor = mkAttrName "eventUnlockedColor"
eventReferencedColor = mkAttrName "eventReferencedColor"
eventMergedColor = mkAttrName "eventMergedColor"
eventMentionedColor = mkAttrName "eventMentionedColor"
eventSubscribedColor = mkAttrName "eventSubscribedColor"
eventUnsubscribedColor = mkAttrName "eventUnsubscribedColor"
eventReviewColor = mkAttrName "eventReviewColor"
eventDuplicateColor = mkAttrName "eventDuplicateColor"
eventProjectColor = mkAttrName "eventProjectColor"
eventConvertedColor = mkAttrName "eventConvertedColor"
eventRefDeletedColor = mkAttrName "eventRefDeletedColor"
eventRefRestoredColor = mkAttrName "eventRefRestoredColor"
eventRefUnknownColor = mkAttrName "eventRefUnknownColor"

-- * Timeline colors

timelineBorderAttr = mkAttrName "timelineBorder"

-- * Log levels

errorLogAttr = mkAttrName "error"
warningLogAttr = mkAttrName "warning"
infoLogAttr = mkAttrName "info"
debugLogAttr = mkAttrName "debug"

-- * Color Fallback System

-- Type alias for color fallbacks: (FullColor, ColorMode240, ColorMode16, ColorMode8, NoColor)
type ColorFallback = (V.Color, V.Color, V.Color, V.Color, V.Color)

-- Color selection function based on detected terminal capabilities
selectColor :: V.ColorMode -> ColorFallback -> V.Color
selectColor colorMode (fullColor, color240, color16, color8, noColor) = case colorMode of
  V.FullColor      -> fullColor
  V.ColorMode240 _ -> color240
  V.ColorMode16    -> color16
  V.ColorMode8     -> color8
  V.NoColor        -> noColor

-- * Color Definitions with Fallbacks

solarizedBase03 :: ColorFallback
solarizedBase03 = (V.rgbColor 0x00 0x2b 0x36, V.Color240 234, V.black, V.black, V.black)

solarizedBase02 :: ColorFallback
solarizedBase02 = (V.rgbColor 0x07 0x36 0x42, V.Color240 235, V.black, V.black, V.black)

solarizedBase01 :: ColorFallback
solarizedBase01 = (V.rgbColor 0x58 0x6e 0x75, V.Color240 240, V.brightBlack, V.black, V.black)

solarizedbase00 :: ColorFallback
solarizedbase00 = (V.rgbColor 0x65 0x7b 0x83, V.Color240 241, V.brightBlack, V.black, V.black)

solarizedBase0 :: ColorFallback
solarizedBase0 = (V.rgbColor 0x83 0x94 0x96, V.Color240 244, V.brightBlack, V.white, V.white)

solarizedBase1 :: ColorFallback
solarizedBase1 = (V.rgbColor 0x93 0xa1 0xa1, V.Color240 245, V.brightWhite, V.white, V.white)

solarizedBase2 :: ColorFallback
solarizedBase2 = (V.rgbColor 0xee 0xe8 0xd5, V.Color240 254, V.brightWhite, V.white, V.white)

solarizedBase3 :: ColorFallback
solarizedBase3 = (V.rgbColor 0xfd 0xf6 0xe3, V.Color240 230, V.brightWhite, V.white, V.white)

solarizedYellow :: ColorFallback
solarizedYellow = (V.rgbColor 0xb5 0x89 0x00, V.Color240 136, V.brightYellow, V.yellow, V.white)

solarizedOrange :: ColorFallback
solarizedOrange = (V.rgbColor 0xcb 0x4b 0x16, V.Color240 166, V.brightRed, V.red, V.white)

solarizedRed :: ColorFallback
solarizedRed = (V.rgbColor 0xdc 0x32 0x2f, V.Color240 160, V.brightRed, V.red, V.white)

solarizedMagenta :: ColorFallback
solarizedMagenta = (V.rgbColor 0xd3 0x36 0x82, V.Color240 125, V.brightMagenta, V.magenta, V.white)

solarizedViolet :: ColorFallback
solarizedViolet = (V.rgbColor 0x6c 0x71 0xc4, V.Color240 61, V.brightBlue, V.blue, V.white)

-- | GitHub's closed-PR red (linearColor so it isn't quantized to the 240 palette)
prClosedRed :: ColorFallback
prClosedRed = (V.linearColor (0xf8 :: Int) 0x51 0x49, V.Color240 187, V.brightRed, V.red, V.white)

-- | GitHub-style button backgrounds
buttonGrayBg :: ColorFallback
buttonGrayBg = (V.linearColor (0x30 :: Int) 0x36 0x3d, V.Color240 221, V.brightBlack, V.black, V.black)

-- | GitHub's primary button green (Primer btn-primary, #2da44e)
buttonGreenBg :: ColorFallback
buttonGreenBg = (V.linearColor (0x2d :: Int) 0xa4 0x4e, V.Color240 55, V.green, V.green, V.black)

-- | The same green muted, for a primary button with nothing to submit
buttonGreenDisabledBg :: ColorFallback
buttonGreenDisabledBg = (V.linearColor (0x1a :: Int) 0x4d 0x2c, V.Color240 22, V.green, V.green, V.black)

solarizedBlue :: ColorFallback
solarizedBlue = (V.rgbColor 0x26 0x8b 0xd2, V.Color240 33, V.brightBlue, V.blue, V.white)

solarizedCyan :: ColorFallback
solarizedCyan = (V.rgbColor 0x2a 0xa1 0x98, V.Color240 37, V.brightCyan, V.cyan, V.white)

solarizedGreen :: ColorFallback
solarizedGreen = (V.rgbColor 0x85 0x99 0x00, V.Color240 106, V.brightGreen, V.green, V.white)

githubOrange :: ColorFallback
githubOrange = (V.rgbColor 0xd2 0x99 0x22, V.Color240 178, V.brightYellow, V.yellow, V.white)

dimGray :: ColorFallback
dimGray = (grayAtRGB 25, V.Color240 236, V.brightWhite, V.white, V.white)

midGray :: ColorFallback
midGray = (grayAtRGB 50, V.Color240 238, V.brightWhite, V.white, V.white)

brightGray :: ColorFallback
brightGray = (grayAtRGB 80, V.Color240 244, V.brightWhite, V.white, V.white)

midWhite :: ColorFallback
midWhite = (grayAtRGB 140, V.Color240 249, V.brightWhite, V.white, V.white)

brightWhite :: ColorFallback
brightWhite = (grayAtRGB 200, V.Color240 253, V.brightWhite, V.white, V.white)

unreadNotificationBg :: ColorFallback
unreadNotificationBg = (V.rgbColor 0x1a 0x2f 0x3a, V.Color240 236, V.brightBlack, V.black, V.black)

-- A faint tint behind a whole added/removed line. Faint enough to read as a wash over
-- the terminal's background rather than as a block of colour, and well below the
-- word-level shades below so the two are easy to tell apart.
-- (linearColor so they aren't quantized to the 240 palette; Color240 n is palette entry
-- 16 + n, so the fallbacks are 22 and 52, the colour cube's darkest green and red. The
-- 16- and 8-color palettes have nothing dim enough, so there they fall back to black.)
diffAddedLineBg :: ColorFallback
diffAddedLineBg = (V.linearColor (0x16 :: Int) 0x2f 0x1f, V.Color240 6, V.black, V.black, V.black)

diffRemovedLineBg :: ColorFallback
diffRemovedLineBg = (V.linearColor (0x36 :: Int) 0x1c 0x1e, V.Color240 36, V.black, V.black, V.black)

-- Backgrounds for the changed words within a diff line: the same hues at roughly twice
-- the strength, still dark enough that the syntax colors on top stay readable, like
-- GitHub's boxes around changed words. (28 and 88 in the 240 palette.)
diffAddedBg :: ColorFallback
diffAddedBg = (V.linearColor (0x1d :: Int) 0x4f 0x2b, V.Color240 12, V.green, V.green, V.black)

diffRemovedBg :: ColorFallback
diffRemovedBg = (V.linearColor (0x60 :: Int) 0x29 0x2b, V.Color240 72, V.red, V.red, V.black)

grayAtRGB :: Word8 -> V.Color
grayAtRGB level = V.rgbColor level level level

-- | Create attribute mappings from a skylighting style, but have them contribute no
-- background color of their own, so that a background painted underneath (like the
-- word-diff highlight) shows through the syntax colors.
attrMappingsForStyleNoBg :: SkyTypes.Style -> [(AttrName, V.Attr)]
attrMappingsForStyleNoBg colorStyle =
  map keepBackground (attrMappingsForStyle colorStyle)
  where
    keepBackground :: (AttrName, V.Attr) -> (AttrName, V.Attr)
    keepBackground (name, attr) = (name, attr { V.attrBackColor = V.KeepCurrent })
