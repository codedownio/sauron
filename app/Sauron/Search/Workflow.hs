{-# LANGUAGE TupleSections #-}

module Sauron.Search.Workflow (
  WorkflowSearch(..)
  , parseWorkflowSearch
  , workflowSearchSyntax
  ) where

import Data.String.Interpolate
import qualified Data.Text as T
import GitHub
import Relude
import Sauron.Search.Completion


-- | A parsed Actions search, ready to turn into requests to the workflow runs endpoint.
data WorkflowSearch = WorkflowSearch {
  -- | The endpoint only takes one status per request, so a search for several (@is:active@) is one
  -- request per status. Empty means any status.
  workflowSearchStatuses :: [Text]
  -- | Statuses and conclusions to leave out (@-is:cancelled@). The endpoint can't exclude, so these
  -- are filtered out of the fetched runs.
  , workflowSearchExcluded :: [Text]
  , workflowSearchMod :: WorkflowRunMod
  }

-- | Parse filters like @is:active branch:main actor:octocat@, following the syntax of the
-- Actions page on github.com, plus @-is:@ to hide runs with a status.
parseWorkflowSearch :: Text -> Either Text WorkflowSearch
parseWorkflowSearch = fmap fst . foldlM addToken (WorkflowSearch [] [] mempty, []) . searchTokens
  where
    addToken :: (WorkflowSearch, [Text]) -> Text -> Either Text (WorkflowSearch, [Text])
    addToken (search, seen) token = case T.breakOn ":" token of
      (_, "") -> Left [i|"#{token}" isn't a filter; use filters like branch:main|]
      (T.toLower -> key, T.drop 1 -> value)
        | T.null value -> Left [i|#{key}: needs a value|]
        | key == "-is" -> (, seen) <$> excludeStatus search value
        | "-" `T.isPrefixOf` key -> Left [i|Only is: can be negated|]
        | key `elem` seen -> Left [i|#{key}: can only be used once|]
        | otherwise -> (, key : seen) <$> addFilter search key value

    excludeStatus search value = statusesFor value <&> \statuses ->
      search { workflowSearchExcluded = workflowSearchExcluded search <> statuses }

    addFilter search "is" value = statusesFor value <&> \statuses -> search { workflowSearchStatuses = statuses }
    addFilter search "branch" value = Right (addMod search (optionsWorkflowRunBranch value))
    addFilter search "actor" value = Right (addMod search (optionsWorkflowRunActor value))
    addFilter search "event" value = Right (addMod search (optionsWorkflowRunEvent value))
    addFilter search "created" value = Right (addMod search (optionsWorkflowRunCreated value))
    addFilter search "sha" value = Right (addMod search (optionsWorkflowRunHeadSha value))
    addFilter _ key _ = Left [i|Unknown filter "#{key}:"|]

    addMod search m = search { workflowSearchMod = workflowSearchMod search <> m }

    statusesFor "active" = Right activeStatuses
    statusesFor value
      | value `elem` fmap searchValueText statusValues = Right [value]
      | otherwise = Left [i|Unknown status "is:#{value}"|]

-- | The syntax for the completion popup, suggesting branches and actors from the runs already loaded.
workflowSearchSyntax :: [Text] -> [Text] -> SearchSyntax
workflowSearchSyntax branches actors = SearchSyntax {
  searchSyntaxFilters = [
    SearchFilter "is" "Run status or conclusion" statusValues True True
    , SearchFilter "branch" "Branch the run is for" [SearchValue b "" | b <- branches] False False
    , SearchFilter "actor" "User who triggered the run" [SearchValue a "" | a <- actors] False False
    , SearchFilter "event" "Event that triggered the run" [SearchValue e "" | e <- eventValues] False False
    , SearchFilter "created" ("Created: " <> dateFormatHint) [] False False
    , SearchFilter "sha" "Full SHA of the run's head commit" [] False False
    ]
  , searchSyntaxHint = Just "Put - before is: to hide runs with that status, e.g. -is:cancelled"
  , searchSyntaxCheck = either (Just . SearchError) (const Nothing) . parseWorkflowSearch
  , searchSyntaxNegatable = (== "is")
  }

-- | The statuses @is:active@ expands to.
activeStatuses :: [Text]
activeStatuses = ["in_progress", "queued", "waiting", "pending"]

statusValues :: [SearchValue]
statusValues = [
  SearchValue "active" "Any run that hasn't finished"
  , SearchValue "in_progress" "Running"
  , SearchValue "queued" "Waiting for a runner"
  , SearchValue "waiting" "Waiting for a deployment approval"
  , SearchValue "pending" "Waiting on a concurrency group"
  , SearchValue "requested" "Just created"
  , SearchValue "completed" "Finished, with any conclusion"
  , SearchValue "success" "Finished successfully"
  , SearchValue "failure" "Failed"
  , SearchValue "cancelled" "Cancelled"
  , SearchValue "skipped" "Skipped"
  , SearchValue "timed_out" "Timed out"
  , SearchValue "action_required" "Needs approval to run"
  , SearchValue "neutral" "Finished with a neutral result"
  , SearchValue "stale" "Marked stale by GitHub"
  ]

eventValues :: [Text]
eventValues = [
  "push", "pull_request", "pull_request_target", "workflow_dispatch", "schedule", "merge_group"
  , "release", "workflow_run", "repository_dispatch", "issue_comment", "issues", "create", "delete"
  , "deployment", "deployment_status", "check_run", "check_suite", "pull_request_review"
  , "pull_request_review_comment", "dynamic"
  ]
