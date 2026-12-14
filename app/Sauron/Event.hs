{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ViewPatterns #-}

module Sauron.Event (appEvent) where

import Brick as B
import Brick.Forms
import Brick.Widgets.Edit (handleEditorEvent)
import Brick.Widgets.List
import Control.Monad
import Control.Monad.IO.Unlift
import Data.Function
import qualified Data.Sequence as Seq
import qualified Data.Vector as Vec
import GitHub
import qualified Graphics.Vty as V
import Lens.Micro
import Relude hiding (Down, pi)
import Sauron.Actions
import Sauron.Actions.Util (findRepoParent)
import Sauron.Event.CommentModal
import Sauron.Event.Helpers
import Sauron.Event.MergeModal
import Sauron.Event.NewIssueModal
import Sauron.Event.Open (openNode)
import Sauron.Event.PullModal
import Sauron.Event.Paging
import Sauron.Event.Refresh (refreshModal)
import Sauron.Event.Search
import Sauron.Event.SearchCompletion
import Sauron.Event.Util
import Sauron.HealthCheck.Stop (stopHealthCheckThreadsForChildren)
import Sauron.Logging
import Sauron.Types
import Sauron.UI ()
import Sauron.UI.Keys
import Sauron.UI.LogPane (autoScrollLogsToBottom)
import Sauron.UI.Notification () -- Import for ListDrawable instance
import Sauron.UI.Toast (showToast, showToastWidget)
import qualified WEditorBrick.WrappingEditor as WEditorBrick


appEvent :: AppState -> BrickEvent ClickableName AppEvent -> EventM ClickableName AppState ()
appEvent s (AppEvent (ListUpdate sortNow l')) = do
  modify (appMainList %~ listReplace l' (listSelected $ s ^. appMainList))
  modify (appSortNow .~ sortNow)

-- A modal update is a snapshot the fixer took at some earlier point, so it can be
-- stale by the time it arrives: it may predate the modal being opened, closed, or
-- having its own UI state changed by a keypress. The modal variable is the source of
-- truth for whether a fixer-managed modal is open, and the visible state is the
-- source of truth for the modal's own UI fields, so reconcile against both.
appEvent s (AppEvent (ModalUpdate newModal)) = do
  variableIsOpen <- liftIO $ isJust <$> readTVarIO (_appModalVariable s)
  case newModal of
    Just projected | variableIsOpen ->
      modify (appModal %~ \current -> Just (maybe projected (`preserveModalUi` projected) current))
    Nothing | not variableIsOpen ->
      -- A cleared variable must not close a directly-managed modal (merge, new
      -- issue, ...) that has opened since
      unless (maybe False (not . isFixerManaged) (_appModal s)) $ modify (appModal .~ Nothing)
    -- Anything else is a snapshot from before the modal was opened or closed
    _ -> return ()
  where
    isFixerManaged (ZoomModalState {}) = True
    isFixerManaged (PullRequestModalState {}) = True
    isFixerManaged _ = False

appEvent _ (AppEvent ModalRefreshFinished) = modify (appModalRefreshing .~ False)

appEvent _ (AppEvent AnimationTick) = do
  -- Use strict evaluation to avoid thunk buildup
  counter <- gets _appAnimationCounter
  let !counter' = counter + 1
  modify (appAnimationCounter .~ counter')

  mainUiExtent <- lookupExtent MainUI
  modify (appMainUiExtent .~ mainUiExtent)

  -- Expire any toasts whose deadline has passed
  modify (appToasts %~ filter (\(_, _, deadline) -> counter' < deadline))

appEvent s (AppEvent (CommentModalEvent commentModalEvent)) = handleCommentModalEvent s commentModalEvent

appEvent s (AppEvent (NewIssueModalEvent newIssueEvent)) = handleNewIssueModalEvent s newIssueEvent

appEvent s (AppEvent (MergeModalEvent mergeEvent)) = handleMergeModalEvent s mergeEvent

appEvent _s (AppEvent (TimeUpdated newTime)) = do
  -- Update the current time for accurate timestamps
  modify (appNow .~ newTime)

appEvent _s (AppEvent (ToastFired level msg)) = showToast level msg

appEvent _s (AppEvent (ToastWidgetFired level content)) = showToastWidget level content

appEvent _s (AppEvent (LogEntryAdded logEntry)) = do
  -- Add log entry to the logs sequence, limiting to maxLogEntries to prevent unbounded growth
  let maxLogEntries = 1000
  modify (appLogs %~ \logs ->
    let logs' = logs Seq.|> logEntry
    in if Seq.length logs' > maxLogEntries
       then Seq.drop (Seq.length logs' - maxLogEntries) logs'
       else logs')
  autoScrollLogsToBottom

-- Modal events
appEvent s@(_appModal -> Just modalState) e = case e of
  VtyEvent ev -> case modalState of
    NewIssueModalState {} -> case ev of
      (V.EvKey V.KEsc []) -> closeModal s
      (V.EvKey (V.KChar 'q') [V.MCtrl]) -> closeModal s
      (V.EvKey V.KEnter [V.MMeta]) -> do
        modify (appModal . _Just . newIssueSubmissionState .~ SubmittingNewIssue)
        liftIO $ submitNewIssue s modalState
      (V.EvKey (V.KChar '\t') []) ->
        modify (appModal . _Just . newIssueFocusTitle %~ not)
      (V.EvKey V.KBackTab []) ->
        modify (appModal . _Just . newIssueFocusTitle %~ not)
      _ -> case modalState of
        NewIssueModalState {_newIssueFocusTitle=True} ->
          zoom (appModal . _Just . newIssueTitleEditor) $ handleEditorEvent (VtyEvent ev)
        _ -> do
          let bodyEd = _newIssueBodyEditor modalState
          bodyEd' <- WEditorBrick.handleEditor bodyEd ev
          modify (appModal . _Just . newIssueBodyEditor .~ bodyEd')
    MergeModalState {} -> case ev of
      -- Match Esc with any modifiers: some terminals tag it (and a modifier-tagged
      -- Esc falling through to the title editor would type stray characters)
      (V.EvKey V.KEsc _) -> closeModal s
      (V.EvKey (V.KChar 'q') []) | _mergeFocus modalState == MergeFocusMethods -> closeModal s
      (V.EvKey (V.KChar 'q') [V.MCtrl]) -> closeModal s
      _ -> handleMergeModalVtyEvent s modalState ev
    ZoomModalState {_zoomModalCommentMode} -> case _zoomModalCommentMode of
      -- Comment mode owns the keyboard while it's on, apart from closing the modal
      Just commentMode -> case ev of
        (V.EvKey (V.KChar 'q') [V.MCtrl]) -> closeModal s
        _ -> unlessM (handleModalScrolling ZoomModalContent ev) $
               void $ handleCommentModeEvent s commentMode ev
      Nothing -> case ev of
        (V.EvKey V.KEsc []) -> closeModal s
        (V.EvKey (V.KChar 'q') []) -> closeModal s
        (V.EvKey (V.KChar 'q') [V.MCtrl]) -> closeModal s
        (V.EvKey (V.KChar 'c') []) -> handleZoomModalComment s
        (V.EvKey c []) | c == openSelectedKey ->
          withFixedElemAndParents s $ \(SomeNode el) variableEl elems ->
            openNode (s ^. appBaseContext) variableEl elems el
        (V.EvKey c []) | c == refreshSelectedKey -> refreshModal s
        _ -> whenM (handleModalScrollingFull ZoomModalContent ev) $ clearAutoScrollTarget s
    PullRequestModalState {_pullModalCommentMode, _pullModalNode=SinglePullNode (EntityData {_static=pullIssue, _state=pullState})} ->
      case _pullModalCommentMode of
        Just commentMode -> case ev of
          (V.EvKey (V.KChar 'q') [V.MCtrl]) -> closeModal s
          _ -> unlessM (handleModalScrolling ZoomModalContent ev) $
                 void $ handleCommentModeEvent s commentMode ev
        Nothing -> case ev of
          (V.EvKey V.KEsc []) -> closeModal s
          (V.EvKey (V.KChar 'q') []) -> closeModal s
          (V.EvKey (V.KChar 'q') [V.MCtrl]) -> closeModal s
          (V.EvKey c []) | c == openSelectedKey ->
            withFixedElemAndParents s $ \(SomeNode el) variableEl elems ->
              openNode (s ^. appBaseContext) variableEl elems el
          -- Refresh ahead of the tab keys, so it works the same on every tab
          (V.EvKey c []) | c == refreshSelectedKey -> refreshModal s
          (V.EvKey key []) -> unlessM (handlePullModalKey s modalState key) $ case key of
            (V.KChar 'c') -> withRepoOfPull s $ \owner name -> enterCommentMode s pullIssue True owner name
            (V.KChar 'm') | issueState pullIssue == StateOpen ->
              withRepoOfPull s $ \owner name -> do
                leaveZoomModalForDirectModal s
                openMergeModal pullIssue pullState owner name
            _ -> whenM (handleModalScrollingFull ZoomModalContent ev) $ clearAutoScrollTarget s
          _ -> whenM (handleModalScrollingFull ZoomModalContent ev) $ clearAutoScrollTarget s
    HelpModalState -> case ev of
      (V.EvKey V.KEsc []) -> closeModal s
      (V.EvKey (V.KChar 'q') []) -> closeModal s
      (V.EvKey (V.KChar 'q') [V.MCtrl]) -> closeModal s
      (V.EvKey (V.KChar '?') []) -> closeModal s
      _ -> return ()
  _ -> return ()

-- Form events
appEvent s@(_appForm -> Just (form, formIdentifier)) e = case e of
  -- Ctrl+G (or Esc) hides the completion popup first, then closes the search. Ctrl+G is the one
  -- advertised, since Esc waits on the terminal's escape timeout. Esc is matched with any
  -- modifiers: one that arrives together with a mouse report is read as Meta+Esc.
  VtyEvent (V.EvKey (V.KChar 'g') [V.MCtrl]) -> unlessM hideSearchCompletion closeSearchForm
  VtyEvent (V.EvKey V.KEsc _) -> unlessM hideSearchCompletion closeSearchForm
  VtyEvent (V.EvKey V.KEnter []) -> unlessM (handleSearchCompletionKey V.KEnter) $ case searchFormError s of
    Just err -> showToast ToastError err
    Nothing -> submitSearch
  VtyEvent (V.EvKey key []) -> unlessM (handleSearchCompletionKey key) handleInForm
  AppEvent (SearchSyntaxLoaded loadedIdent syntax) | loadedIdent == formIdentifier ->
    modify (appSearchCompletion . _Just %~ \c -> c { searchCompletionStateSyntax = syntax })
  _ -> handleInForm
  where
    closeSearchForm = modify ((appForm .~ Nothing) . (appSearchCompletion .~ Nothing))

    submitSearch = do
      withFixedElemAndParents s $ \_fixedEl (SomeNode el) parents -> do
        -- Find the node that the form was opened for (by ident), which may
        -- differ from the currently selected node (e.g. search opened from a
        -- child single issue/PR targets the parent paginated node).
        let targetNode = fromMaybe (SomeNode el) $
              find (\(SomeNode n) -> _ident (getEntityData n) == formIdentifier) (toList parents)
        case targetNode of
          SomeNode targetEl -> do
            atomically $ updateSearchForNode targetEl $ case formState form of
              "" -> SearchNone
              t -> SearchText t
            -- Move selection to the target node (relevant when search was
            -- opened from a child node like a single issue/PR)
            do
              expandedList <- gets (^. appMainList)
              forM_ (Vec.findIndex (\(SomeNode n) -> _ident (getEntityData n) == formIdentifier) (listElements expandedList)) $ \idx ->
                modify (appMainList %~ listMoveTo idx)
            void $ refreshLine (s ^. appBaseContext) targetEl parents
      closeSearchForm

    -- Typing changes the suggestions, so drop the one picked with the arrow keys
    handleInForm = do
      zoom (appForm . _Just . _1) $ handleFormEvent e
      whenM (gets ((/= Just (formState form)) . fmap (formState . fst) . _appForm)) $
        modify (appSearchCompletion . _Just %~ \c -> c { searchCompletionStatePicked = Nothing })

appEvent s (VtyEvent e) = case e of
  -- Ctrl+L toggles the split-screen log view
  V.EvKey (V.KChar c) [V.MCtrl] | c `elem` ['l', 'L'] -> toggleSplitLogs

  -- Dummy toast-preview hotkeys (F1..F4), remove once the styling is settled.
  -- (Ctrl+digit can't be used: terminals map them to control codes, e.g. Ctrl+3 = Esc.)
  V.EvKey (V.KFun 1) [] -> showToast ToastDefault "Sample toast: Default"
  V.EvKey (V.KFun 2) [] -> showToast ToastSuccess "Sample toast: Success"
  V.EvKey (V.KFun 3) [] -> showToast ToastWarn "Sample toast: Warning"
  V.EvKey (V.KFun 4) [] -> showToast ToastError "Sample toast: Error"

  -- When the split log view is open its hotkeys are live alongside the main pane's;
  -- they use distinct keys (Ctrl+C, Meta+scroll) so the two sets don't collide.
  _ -> do
    handled <- if _appSplitLogs s then handleLogHotkeys e else return False
    unless handled $ handleMainPaneEvents s e

-- Mouse events for main pane
appEvent _ (MouseDown (ListRow _i) V.BScrollUp _ _) =
  vScrollBy (viewportScroll MainList) (-1)
appEvent _ (MouseDown (ListRow _i) V.BScrollDown _ _) =
  vScrollBy (viewportScroll MainList) 1
appEvent _ (MouseDown (ListRow n) V.BLeft _ _) =
  modify (appMainList %~ listMoveTo n)

-- Log pane viewport events
appEvent _ (MouseDown LogSplitContent V.BScrollUp _ _) =
  vScrollBy (viewportScroll LogSplitContent) (-1)
appEvent _ (MouseDown LogSplitContent V.BScrollDown _ _) =
  vScrollBy (viewportScroll LogSplitContent) 1

-- Clickable scrollbar events
appEvent _ (MouseDown (ScrollbarClick SBHandleBefore vpName) V.BLeft _ _) =
  vScrollBy (viewportScroll vpName) (-1)
appEvent _ (MouseDown (ScrollbarClick SBHandleAfter vpName) V.BLeft _ _) =
  vScrollBy (viewportScroll vpName) 1
appEvent _ (MouseDown (ScrollbarClick SBTroughBefore vpName) V.BLeft _ _) =
  vScrollPage (viewportScroll vpName) Up
appEvent _ (MouseDown (ScrollbarClick SBTroughAfter vpName) V.BLeft _ _) =
  vScrollPage (viewportScroll vpName) Down
appEvent _ (MouseDown (ScrollbarClick _ _) _ _ _) = return ()

-- Catch-all
appEvent _ _ = return ()

-- | Carry the modal's own UI state (comment editor, tab, cursors) across a fixer
-- projection, which only owns the node data.
preserveModalUi :: ModalState Fixed -> ModalState Fixed -> ModalState Fixed
preserveModalUi (ZoomModalState {_zoomModalCommentMode=commentMode}) projected@(ZoomModalState {}) =
  projected { _zoomModalCommentMode = commentMode }
preserveModalUi current@(PullRequestModalState {}) projected@(PullRequestModalState {}) =
  projected {
    _pullModalCommentMode = _pullModalCommentMode current
    , _pullModalTab = _pullModalTab current
    , _pullModalCurrentFile = _pullModalCurrentFile current
    , _pullModalSelectedCommit = _pullModalSelectedCommit current
    , _pullModalExpandedCommits = _pullModalExpandedCommits current
    }
preserveModalUi _ projected = projected

-- Try to handle a hotkey with the selected node's custom handler
tryHandleHotkeyWithSelected :: AppState -> V.Key -> EventM ClickableName AppState Bool
tryHandleHotkeyWithSelected s key = case snd <$> listSelectedElement (s ^. appMainList) of
  Nothing -> return False
  Just (SomeNode node@(HeadingNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(RepoNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(PaginatedIssuesNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(PaginatedPullsNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(PaginatedWorkflowsNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(PaginatedReposNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(PaginatedBranchesNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(PaginatedYourBranchesNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(PaginatedActiveBranchesNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(PaginatedStaleBranchesNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(PaginatedNotificationsNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(SingleIssueNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(SinglePullNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(SingleWorkflowNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(SingleJobNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(SingleBranchNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(SingleBranchWithInfoNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(SingleCommitNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(SingleNotificationNode {})) -> handleHotkey s key (getEntityData node)
  Just (SomeNode node@(JobLogGroupNode {})) -> handleHotkey s key (getEntityData node)

handleMainPaneEvents :: AppState -> V.Event -> EventM ClickableName AppState ()
handleMainPaneEvents s e = do
  -- First, try to handle the hotkey with the selected node's custom handler
  handled <- case e of
    V.EvKey key [] -> tryHandleHotkeyWithSelected s key
    _ -> return False
  unless handled $
    handleMainPaneEvents' s e

handleMainPaneEvents' :: AppState -> V.Event -> EventM ClickableName AppState ()
handleMainPaneEvents' s e = case e of
  -- Column 1
  V.EvKey c [] | c == nextKey -> modify (appMainList %~ (listMoveBy 1))
  V.EvKey c [] | c == previousKey -> modify (appMainList %~ (listMoveBy (-1)))

  V.EvKey c [] | c `elem` toggleKeys -> modifyToggled s not
  V.EvKey V.KLeft [] -> handleLeftArrow s
  V.EvKey V.KRight [] -> modifyToggled s (const True)

  -- Scrolling in toggled items
  -- Wanted to make these uniformly Ctrl+whatever, but Ctrl+PageUp/PageDown was causing it to get KEsc and exit (?)
  V.EvKey V.KUp [V.MCtrl] -> clearAutoScrollTarget s >> withScroll s (\vp -> vScrollBy vp (-1))
  V.EvKey (V.KChar 'p') [V.MCtrl] -> clearAutoScrollTarget s >> withScroll s (\vp -> vScrollBy vp (-1))
  V.EvKey V.KDown [V.MCtrl] -> clearAutoScrollTarget s >> withScroll s (\vp -> vScrollBy vp 1)
  V.EvKey (V.KChar 'n') [V.MCtrl] -> clearAutoScrollTarget s >> withScroll s (\vp -> vScrollBy vp 1)
  V.EvKey (V.KChar 'v') [V.MMeta] -> clearAutoScrollTarget s >> withScroll s (\vp -> vScrollPage vp Up)
  V.EvKey (V.KChar 'v') [V.MCtrl] -> clearAutoScrollTarget s >> withScroll s (\vp -> vScrollPage vp Down)
  V.EvKey V.KPageUp [] -> clearAutoScrollTarget s >> withScroll s (\vp -> vScrollPage vp Up)
  V.EvKey V.KPageDown [] -> clearAutoScrollTarget s >> withScroll s (\vp -> vScrollPage vp Down)
  V.EvKey V.KHome [V.MCtrl] -> clearAutoScrollTarget s >> withScroll s (\vp -> vScrollToBeginning vp)
  V.EvKey V.KEnd [V.MCtrl] -> clearAutoScrollTarget s >> withScroll s (\vp -> vScrollToEnd vp)

  -- Column 2 (browser open keys)
  V.EvKey c [] | c == browserToHomeKey ->
    withRepoParent s $ \(Repo {repoHtmlUrl=(URL url)}) -> openBrowserToUrl (toString url)
  V.EvKey c [] | c == browserToIssuesKey ->
    withRepoParent s $ \(Repo {repoHtmlUrl=(URL url)}) -> openBrowserToUrl (toString url <> "/issues")
  V.EvKey c [] | c == browserToPullsKey ->
    withRepoParent s $ \(Repo {repoHtmlUrl=(URL url)}) -> openBrowserToUrl (toString url <> "/pulls")
  V.EvKey c [] | c == browserToActionsKey ->
    withRepoParent s $ \(Repo {repoHtmlUrl=(URL url)}) -> openBrowserToUrl (toString url <> "/actions")

  -- Jump-to keys
  V.EvKey c [] | c == jumpToIssuesKey -> jumpToNextNode s isJumpToIssuesNode
  V.EvKey c [] | c == jumpToPullsKey -> jumpToNextNode s isJumpToPullsNode
  V.EvKey c [] | c == jumpToActionsKey -> jumpToNextNode s isJumpToActionsNode
  V.EvKey c [] | c == jumpToBranchesKey -> jumpToNextNode s isJumpToBranchesNode

  V.EvKey c [] | c == refreshSelectedKey -> do
    withFixedElemAndParents s $ \_fixedEl (SomeNode el) parents ->
      void $ refreshSelected (s ^. appBaseContext) el parents
  V.EvKey c [V.MCtrl] | c == refreshAllKey -> do
    liftIO $ runReaderT (refreshVisibleLines (s ^. appMainListVariable)) (s ^. appBaseContext)

  V.EvKey c [] | c == openSelectedKey -> do
    withFixedElemAndParents s $ \(SomeNode el) variableEl elems -> do
      openNode (s ^. appBaseContext) variableEl elems el

  -- Column 3
  V.EvKey c [] | c == nextPageKey -> tryNavigatePage s goNextPage
  V.EvKey c [] | c == prevPageKey -> tryNavigatePage s goPrevPage
  V.EvKey c [] | c == firstPageKey -> tryNavigatePage s goFirstPage
  V.EvKey c [] | c == lastPageKey -> tryNavigatePage s goLastPage

  V.EvKey c [] | c == detailsToggleKey -> modify (appDetailsExpanded %~ toggleDetails)
    where
      toggleDetails DetailsCollapsed = DetailsExpanded
      toggleDetails DetailsExpanded = DetailsCollapsed

  V.EvKey c [] | c == helpKey -> modify (appModal ?~ HelpModalState)

  V.EvKey c args | (c, args) `elem` [(V.KEsc, []), (exitKey, []), (exitKey, [V.MCtrl])] -> do
    -- Cancel everything and wait for cleanups
    -- liftIO $ mapM_ cancelNode (s ^. appRunTreeBase)
    -- forM_ (s ^. appRunTreeBase) (liftIO . waitForTree)
    halt

  ev -> zoom appMainList $ handleListEvent ev

-- | Handle the split log view's hotkeys. Returns True if the event was a log hotkey
-- (so the main pane shouldn't also act on it). These keys are chosen to be orthogonal
-- to the main pane's: clear is Ctrl+C and scrolling is on Meta so they don't collide
-- with the main pane's own 'c' and Ctrl-based scrolling. The level filters (d/i/w/e)
-- and stack-trace toggle (s) stay as single letters and take precedence while open.
handleLogHotkeys :: V.Event -> EventM ClickableName AppState Bool
handleLogHotkeys e = case e of
  V.EvKey (V.KChar 'c') [V.MCtrl] -> True <$ modify (appLogs .~ Seq.empty)
  V.EvKey (V.KChar 's') [] -> True <$ modify (appShowStackTraces %~ not)

  -- Scrolling: Ctrl+E/Ctrl+Y by line, Ctrl+F/Ctrl+B by page. PageUp/PageDown and Meta+key
  -- chords get eaten by the terminal, so we use the less/vim-style control keys instead.
  V.EvKey (V.KChar 'y') [V.MCtrl] -> True <$ vScrollBy (viewportScroll LogSplitContent) (-1)
  V.EvKey (V.KChar 'e') [V.MCtrl] -> True <$ vScrollBy (viewportScroll LogSplitContent) 1
  V.EvKey (V.KChar 'b') [V.MCtrl] -> True <$ vScrollPage (viewportScroll LogSplitContent) Up
  V.EvKey (V.KChar 'f') [V.MCtrl] -> True <$ vScrollPage (viewportScroll LogSplitContent) Down

  V.EvKey (V.KChar c) [] | c `elem` ['d', 'i', 'w', 'e'] ->
    True <$ handleLogLevelFilteringForSplit e LogSplitContent
  _ -> return False

handleLeftArrow :: AppState -> EventM ClickableName AppState ()
handleLeftArrow s = withFixedElemAndParents s $ \_ (SomeNode mle) parents -> do
  liftIO (readTVarIO (_toggled (getEntityData mle))) >>= \case
    True -> modifyToggled s (const False)
    False -> case toList parents of
      _:(SomeNode parent):_ -> do
        expandedList <- gets (^. appMainList)
        forM_ (Vec.findIndex (\(SomeNode el) -> _ident (getEntityData parent) == _ident (getEntityData el)) (listElements expandedList)) $ \index ->
          modify (appMainList %~ listMoveTo index)
      _ -> return ()

modifyToggled :: MonadIO m => AppState -> (Bool -> Bool) -> m ()
modifyToggled s cb = withFixedElemAndParents s $ \_fixedEl someNode@(SomeNode item@(getEntityData -> mle)) parents -> do
  wasOpen <- liftIO $ readTVarIO (_toggled mle)
  (isOpen, maybeTarget) <- liftIO $ atomically $ do
    modifyTVar' (_toggled mle) cb
    isOpen' <- readTVar (_toggled mle)
    -- Set auto-scroll target atomically with the toggle so the fixer
    -- thread always sees both changes together.
    target <- if not wasOpen && isOpen'
      then autoScrollSTM item
      else return Nothing
    return (isOpen', target)

  whenJust maybeTarget $ \target -> do
    let targetStr = show target :: String
    liftIO $ info' (_appBaseContext s) [i|autoScrollSTM: set target=#{targetStr}|]

  -- Node opened
  when (not wasOpen && isOpen) $
    void $ fetchOnOpenIfNecessary (_appBaseContext s) item (someNode :| toList parents)

  -- Node closed: stop healthcheck threads for children only
  when (wasOpen && not isOpen) $
    liftIO $ stopHealthCheckThreadsForChildren (_appBaseContext s) someNode

closeModal :: AppState -> EventM ClickableName AppState ()
closeModal s = do
  modify (appModal .~ Nothing)
  -- Don't let a refresh that's still in flight spin the title of the next modal opened
  modify (appModalRefreshing .~ False)

  liftIO $ atomically $ writeTVar (_appModalVariable s) Nothing

-- | Handle 'c' key press in zoom modal to switch to comment mode for issues/notifications
handleZoomModalComment :: AppState -> EventM ClickableName AppState ()
handleZoomModalComment s = do
  maybeVarModal <- liftIO $ readTVarIO (_appModalVariable s)
  case maybeVarModal of
    Just (ZoomModalState {_zoomModalSomeNode=SomeNode (SingleIssueNode (EntityData {_static=issue})), _zoomModalParents=parents}) ->
      whenJust (nonEmpty parents >>= findRepoParent) $ \(RepoNode (EntityData {_static=(owner, name)})) ->
        enterCommentMode s issue False owner name
    Just (ZoomModalState {_zoomModalSomeNode=SomeNode (SingleNotificationNode (EntityData {_static=notification, _state=notifStateVar}))}) -> do
      notifState <- liftIO $ readTVarIO notifStateVar
      openCommentForNotification s notification notifState
    _ -> return ()

-- | Clear the modal variable when switching from a fixer-managed modal to a directly
-- managed one. A stale state left in the variable would get re-projected by the modal
-- fixer whenever the node's state changes, clobbering the new modal.
leaveZoomModalForDirectModal :: AppState -> EventM ClickableName AppState ()
leaveZoomModalForDirectModal s = liftIO $ atomically $ writeTVar (_appModalVariable s) Nothing

-- | Run an action with the repo the zoomed pull request belongs to
withRepoOfPull :: AppState -> (Name Owner -> Name Repo -> EventM ClickableName AppState ()) -> EventM ClickableName AppState ()
withRepoOfPull s cb = do
  maybeVarModal <- liftIO $ readTVarIO (_appModalVariable s)
  case maybeVarModal of
    Just (PullRequestModalState {_pullModalParents=parents}) ->
      whenJust (nonEmpty parents >>= findRepoParent) $ \(RepoNode (EntityData {_static=(owner, name)})) ->
        cb owner name
    _ -> return ()

handleModalScrollingFull :: ClickableName -> V.Event -> EventM ClickableName AppState Bool
handleModalScrollingFull viewportName ev = case ev of
  (V.EvKey V.KUp []) -> vScrollBy vp (-1) >> return True
  (V.EvKey V.KDown []) -> vScrollBy vp 1 >> return True
  (V.EvKey V.KPageUp []) -> vScrollPage vp Up >> return True
  (V.EvKey V.KPageDown []) -> vScrollPage vp Down >> return True
  (V.EvKey V.KHome []) -> vScrollToBeginning vp >> return True
  (V.EvKey V.KEnd []) -> vScrollToEnd vp >> return True
  _ -> handleModalScrolling viewportName ev
  where
    vp = viewportScroll viewportName

handleModalScrolling :: ClickableName -> V.Event -> EventM ClickableName AppState Bool
handleModalScrolling viewportName ev = case ev of
  (V.EvKey (V.KChar 'v') [V.MCtrl]) -> vScrollPage (viewportScroll viewportName) Down >> return True
  (V.EvKey (V.KChar 'v') [V.MMeta]) -> vScrollPage (viewportScroll viewportName) Up >> return True
  (V.EvKey (V.KChar 'n') [V.MCtrl]) -> vScrollBy (viewportScroll viewportName) 1 >> return True
  (V.EvKey (V.KChar 'p') [V.MCtrl]) -> vScrollBy (viewportScroll viewportName) (-1) >> return True
  _ -> return False

handleLogLevelFilteringForSplit :: V.Event -> ClickableName -> EventM ClickableName AppState ()
handleLogLevelFilteringForSplit ev viewportName = case ev of
  (V.EvKey (V.KChar 'd') []) -> do
    modify (appLogLevelFilter .~ LevelDebug)
    vScrollToEnd (viewportScroll viewportName)
  (V.EvKey (V.KChar 'i') []) -> do
    modify (appLogLevelFilter .~ LevelInfo)
    vScrollToEnd (viewportScroll viewportName)
  (V.EvKey (V.KChar 'w') []) -> do
    modify (appLogLevelFilter .~ LevelWarn)
    vScrollToEnd (viewportScroll viewportName)
  (V.EvKey (V.KChar 'e') []) -> do
    modify (appLogLevelFilter .~ LevelError)
    vScrollToEnd (viewportScroll viewportName)
  _ -> return ()

toggleSplitLogs :: EventM ClickableName AppState ()
toggleSplitLogs = modify (appSplitLogs %~ not)

-- * Jump-to-node functionality

jumpToNextNode :: AppState -> (SomeNode Fixed -> Bool) -> EventM ClickableName AppState ()
jumpToNextNode s predicate = do
  let elems = listElements (s ^. appMainList)
      currentIdx = fromMaybe 0 (listSelected (s ^. appMainList))
      -- Search forward from the element after the current one, wrapping around
      remaining = Vec.drop (currentIdx + 1) elems <> Vec.take (currentIdx + 1) elems
  case Vec.findIndex predicate remaining of
    Just offset -> modify (appMainList %~ listMoveTo ((currentIdx + 1 + offset) `mod` Vec.length elems))
    Nothing -> return ()

isJumpToIssuesNode :: SomeNode Fixed -> Bool
isJumpToIssuesNode (SomeNode (PaginatedIssuesNode {})) = True
isJumpToIssuesNode _ = False

isJumpToPullsNode :: SomeNode Fixed -> Bool
isJumpToPullsNode (SomeNode (PaginatedPullsNode {})) = True
isJumpToPullsNode _ = False

isJumpToActionsNode :: SomeNode Fixed -> Bool
isJumpToActionsNode (SomeNode (PaginatedWorkflowsNode {})) = True
isJumpToActionsNode _ = False

isJumpToBranchesNode :: SomeNode Fixed -> Bool
isJumpToBranchesNode (SomeNode (PaginatedBranchesNode {})) = True
isJumpToBranchesNode (SomeNode (PaginatedYourBranchesNode {})) = True
isJumpToBranchesNode (SomeNode (PaginatedActiveBranchesNode {})) = True
isJumpToBranchesNode (SomeNode (PaginatedStaleBranchesNode {})) = True
isJumpToBranchesNode _ = False
