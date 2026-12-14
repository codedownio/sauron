
module Sauron.UI.Search (
  searchInfo
  ) where

import Brick
import Brick.Forms
import Relude
import Sauron.Types
import Sauron.UI.AttrMap


searchInfo :: AppState -> Int -> Search -> Widget ClickableName
searchInfo appState identifier search = case (_appForm appState, search) of
  (Just (form, formIdentifier), _) | formIdentifier == identifier -> reportExtent SearchFormAnchor $ hLimit 30 $ renderForm form
  (_, SearchText t) -> withAttr searchAttr $ str (toString t)
  (_, SearchNone) -> withAttr searchAttr $ str "(no search)"
