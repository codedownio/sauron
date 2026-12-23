{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

module Sauron.Fetch.Workflow (
  fetchWorkflows
  ) where

import Control.Exception.Safe (bracketOnError_)
import Control.Monad (foldM)
import Control.Monad.Catch (MonadMask)
import Control.Monad.IO.Class
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import GitHub
import Relude
import Sauron.Actions.Util
import Sauron.Fetch.Core
import Sauron.HealthCheck.Stop (cancelGatheredHealthCheckThreads, swapChildrenClearingRemoved)
import Sauron.HealthCheck.Workflow (ensureWorkflowRunPoller)
import Sauron.Search.Workflow
import Sauron.Types

fetchWorkflows :: (
  HasCallStack, MonadReader BaseContext m, MonadIO m, MonadMask m
  ) => Name Owner -> Name Repo -> IO () -> Node Variable PaginatedWorkflowsT -> m ()
fetchWorkflows owner name refreshRepoHealth (PaginatedWorkflowsNode (EntityData {..})) = do
  bc <- ask

  (search, _, _) <- readTVarIO _state

  -- Swap in the new page of workflows, stopping the health checks of any that dropped out of the
  -- list (e.g. after paging). Reused workflows keep their threads; only removed ones are stopped,
  -- so paging back won't spawn a second thread for the same workflow.
  removedThreads <- case parseWorkflowSearch (searchQueryText search) of
    Left err -> atomically $ do
      setFetchable (Errored err)
      swapChildrenClearingRemoved _children []
    Right (WorkflowSearch {workflowSearchStatuses, workflowSearchExcluded, workflowSearchMod})
      | length workflowSearchStatuses > 1 || not (null workflowSearchExcluded) ->
          fetchLocallyPaged bc workflowSearchStatuses workflowSearchExcluded workflowSearchMod
    Right (WorkflowSearch {workflowSearchStatuses, workflowSearchMod}) ->
      fetchPaginatedWithState (workflowRunsR owner name (workflowSearchMod <> foldMap optionsWorkflowRunStatus workflowSearchStatuses)) _state $ \case
        Left err -> do
          setFetchable (Errored err)
          swapChildrenClearingRemoved _children []
        Right (WithTotalCount results totalCount, newPageInfo) -> do
          (s, _, _) <- readTVar _state
          writeTVar _state (s, newPageInfo, Fetched totalCount)
          setRuns bc (V.toList results)

  cancelGatheredHealthCheckThreads bc removedThreads

  -- Make sure the repo's run poller is going if anything in the list is running or queued, whether
  -- or not its node is expanded. This runs on every fetch (initial open and periodic refresh), so a
  -- newly-appeared or newly-running workflow gets picked up too.
  liftIO $ ensureWorkflowRunPoller bc owner name _healthCheckThread _children refreshRepoHealth
  where
    setFetchable fetchable = do
      (s, p, _) <- readTVar _state
      writeTVar _state (s, p, fetchable)

    -- | For what the endpoint can't do in one request: several statuses (it takes one at a time) or
    -- excluded ones (it can't exclude). Fetch the latest 100 runs for each status (or for any status),
    -- merge them, drop the excluded ones, and page through the result locally.
    fetchLocallyPaged bc statuses excluded runMod =
      bracketOnError_ (atomically $ do
                        (s, p, f) <- readTVar _state
                        writeTVar _state (s, p, Fetching (fetchableCurrent f)))
                      (atomically $ setFetchable (Errored "Fetch failed with exception.")) $ do
        results <- forM (if null statuses then [mempty] else optionsWorkflowRunStatus <$> statuses) $ \statusMod ->
          withGithubApiSemaphore $ githubWithLogging $
            workflowRunsR owner name (runMod <> statusMod) (FetchPage (PageParams (Just 100) (Just 1)))
        atomically $ case sequence results of
          Left err -> do
            setFetchable (Errored (show err))
            swapChildrenClearingRemoved _children []
          Right pages -> do
            -- A run can change status between the requests and turn up twice
            let runs = concatMap (V.toList . withTotalCountItems) pages
                     & ordNubOn workflowRunWorkflowRunId
                     & filter (\run -> not (any (hasStatus run) excluded))
                     & sortOn (Down . workflowRunCreatedAt)
            (s, PageInfo {pageInfoCurrentPage=requestedPage}, _) <- readTVar _state
            let pageInfo = localPageInfo pageSize requestedPage (length runs)
            writeTVar _state (s, pageInfo, Fetched (length runs))
            setRuns bc (take pageSize (drop ((pageInfoCurrentPage pageInfo - 1) * pageSize) runs))

    hasStatus run status = workflowRunStatus run == status || workflowRunConclusion run == Just status

    -- | Preserve existing workflow nodes (and their health check threads, toggle state etc.)
    setRuns bc runs = do
      existingChildren <- readTVar _children
      existingWorkflowsMap <- (\cb -> foldM cb mempty existingChildren) $ \acc node -> case node of
        SingleWorkflowNode (EntityData {_static=existingWf}) ->
          return $ Map.insert (workflowRunWorkflowRunId existingWf) node acc

      newChildren <- forM runs $ \workflow@(WorkflowRun {workflowRunWorkflowRunId=wfId}) ->
        case Map.lookup wfId existingWorkflowsMap of
          Just (SingleWorkflowNode existingEd) ->
            return $ SingleWorkflowNode (existingEd { _static = workflow })
          Nothing ->
            SingleWorkflowNode <$> makeEmptyElemWithState bc workflow (WorkflowNodeState NotFetched 1 SortJobsByFailures False) "" (_depth + 1)

      swapChildrenClearingRemoved _children newChildren
