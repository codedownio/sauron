{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

module Sauron.Event.SearchCompletion (
  openSearchForm
  , handleSearchCompletionKey
  , hideSearchCompletion
  , searchFormError
  ) where

import Brick
import Brick.BChan (writeBChan)
import Brick.Forms (editTextField, formState, newForm, updateFormState)
import qualified Data.Vector as V
import GitHub
import qualified Graphics.Vty as V
import Lens.Micro
import Relude
import Sauron.Actions.Util (findRepoParent, githubWithLogging, withGithubApiSemaphore)
import Sauron.Event.Search (getCurrentSearch)
import Sauron.Search.Branch
import Sauron.Search.Completion
import Sauron.Search.Issue
import Sauron.Search.Notification
import Sauron.Search.Repo
import Sauron.Search.Workflow
import Sauron.Types
import UnliftIO.Async (async, concurrently)


-- | Open the search form for a paginated node, with a completion popup if its kind of search has
-- one. Suggestions that need fetching (a repo's labels, say) are filled in when they arrive.
openSearchForm :: BaseContext -> Node Variable a -> NonEmpty (SomeNode Variable) -> EventM ClickableName AppState ()
openSearchForm bc node parents = do
  searchText <- searchQueryText <$> liftIO (atomically (getCurrentSearch node))
  mSyntax <- liftIO $ initialSearchSyntax node
  modify $ (appForm ?~ (newForm [editTextField id TextForm (Just 1)] searchText, formIdent))
         . (appSearchCompletion .~ ((\syntax -> SearchCompletionState syntax Nothing False) <$> mSyntax))

  case (node, findRepoParent parents) of
    (PaginatedIssuesNode (EntityData {_children}), Just repo) -> liftIO $ fetchRepoSuggestions IssueSearchIssues (loadedStatics _children) repo
    (PaginatedPullsNode (EntityData {_children}), Just repo) -> liftIO $ fetchRepoSuggestions IssueSearchPulls (loadedStatics _children) repo
    _ -> return ()
  where
    formIdent = _ident (getEntityData node)

    fetchRepoSuggestions :: IssueSearchKind -> IO [Issue] -> Node Variable 'RepoT -> IO ()
    fetchRepoSuggestions kind getLoaded (RepoNode (EntityData {_static=(owner, name)})) = void $ async $ do
      (labels, milestones) <- flip runReaderT bc $ concurrently
        (withGithubApiSemaphore (githubWithLogging (labelsOnRepoR owner name FetchAll)))
        (withGithubApiSemaphore (githubWithLogging (milestonesR owner name FetchAll)))
      loaded <- issueSearchValuesFromIssues <$> getLoaded
      writeBChan (eventChan bc) $ SearchSyntaxLoaded formIdent $ issueSearchSyntax kind $
        loaded <> issueSearchValuesFromRepo (either (const []) V.toList labels) (either (const []) V.toList milestones)

-- | The syntax for a node's search, from what's already loaded.
initialSearchSyntax :: Node Variable a -> IO (Maybe SearchSyntax)
initialSearchSyntax = \case
  PaginatedWorkflowsNode (EntityData {_children}) -> do
    runs <- loadedStatics _children
    return $ Just $ workflowSearchSyntax
      (ordNub (workflowRunHeadBranch <$> runs))
      (ordNub (untagName . simpleUserLogin . workflowRunActor <$> runs))
  PaginatedIssuesNode (EntityData {_children}) ->
    Just . issueSearchSyntax IssueSearchIssues . issueSearchValuesFromIssues <$> loadedStatics _children
  PaginatedPullsNode (EntityData {_children}) ->
    Just . issueSearchSyntax IssueSearchPulls . issueSearchValuesFromIssues <$> loadedStatics _children
  PaginatedReposNode (EntityData {_children}) -> do
    repoNodes <- readTVarIO _children
    repos <- catMaybes <$> forM repoNodes (\(RepoNode (EntityData {_state})) -> fetchableCurrent <$> readTVarIO _state)
    return $ Just $ repoSearchSyntax
      (ordNub [untagName owner | RepoNode (EntityData {_static=(owner, _)}) <- repoNodes])
      (ordNub (getLanguage <$> mapMaybe repoLanguage repos))
  PaginatedNotificationsNode (EntityData {_children}) ->
    Just . notificationSearchSyntax <$> loadedStatics _children
  PaginatedYourBranchesNode _ -> return (Just branchSearchSyntax)
  PaginatedActiveBranchesNode _ -> return (Just branchSearchSyntax)
  PaginatedStaleBranchesNode _ -> return (Just branchSearchSyntax)
  _ -> return Nothing

loadedStatics :: TVar [Node Variable a] -> IO [NodeStatic a]
loadedStatics = fmap (fmap (_static . getEntityData)) . readTVarIO

-- | Handle the keys the search completion popup uses, returning False for any other key (or when
-- there's no popup) so the form gets it. Enter and Tab complete the selected suggestion; Enter with
-- nothing selected is left to submit the search.
handleSearchCompletionKey :: V.Key -> EventM ClickableName AppState Bool
handleSearchCompletionKey key = gets (\s -> (,) <$> (s ^. appForm) <*> (s ^. appSearchCompletion)) >>= \case
  Nothing -> return False
  Just (_, completion@(SearchCompletionState {searchCompletionStateHidden=True}))
    | key == V.KChar '\t' -> True <$ modify (appSearchCompletion ?~ completion { searchCompletionStateHidden = False })
    | otherwise -> return False
  Just ((form, _), completion@(SearchCompletionState {..})) -> case key of
    V.KEnter -> maybe (return False) (\n -> True <$ complete n) selected
    V.KChar '\t' -> True <$ maybe (select 0) complete selected
    V.KBackTab -> True <$ select (maybe 0 (subtract 1) selected)
    V.KUp -> True <$ select (maybe 0 (subtract 1) selected)
    V.KDown -> True <$ select (maybe 0 (+ 1) selected)
    _ -> return False
    where
      text = formState form
      suggestions = searchCompletionsSuggestions (searchCompletions searchCompletionStateSyntax text)
      selected = selectedSuggestion text suggestions searchCompletionStatePicked

      complete n = whenJust (suggestions !!? n) (\suggestion -> modify $
        (appForm . _Just . _1 %~ updateFormState (applySearchSuggestion text suggestion))
        . (appSearchCompletion ?~ completion { searchCompletionStatePicked = Nothing }))

      select n = unless (null suggestions) $
        modify (appSearchCompletion ?~ completion { searchCompletionStatePicked = Just (clampSelection suggestions n) })

-- | Hide the completion popup if it's showing, returning whether it was.
hideSearchCompletion :: EventM ClickableName AppState Bool
hideSearchCompletion = gets (^. appSearchCompletion) >>= \case
  Just completion@(SearchCompletionState {searchCompletionStateHidden=False}) ->
    True <$ modify (appSearchCompletion ?~ completion { searchCompletionStateHidden = True })
  _ -> return False

-- | Why the search being edited can't be submitted, if its syntax rejects it.
searchFormError :: AppState -> Maybe Text
searchFormError s = do
  (form, _) <- s ^. appForm
  SearchCompletionState {searchCompletionStateSyntax} <- s ^. appSearchCompletion
  searchSyntaxCheck searchCompletionStateSyntax (formState form) >>= \case
    SearchError err -> Just err
    SearchWarning _ -> Nothing
