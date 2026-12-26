module Sauron.Search.Issue (
  IssueSearchKind(..)
  , IssueSearchValues(..)
  , issueSearchValuesFromIssues
  , issueSearchValuesFromRepo
  , issueSearchSyntax
  ) where

import qualified Data.Vector as V
import GitHub
import Relude
import Sauron.Search.Completion


data IssueSearchKind = IssueSearchIssues | IssueSearchPulls
  deriving (Eq)

-- | Values to suggest for the filters that take users, labels and milestones.
data IssueSearchValues = IssueSearchValues {
  issueSearchValuesUsers :: [Text]
  , issueSearchValuesLabels :: [SearchValue]
  , issueSearchValuesMilestones :: [SearchValue]
  }

instance Semigroup IssueSearchValues where
  IssueSearchValues u1 l1 m1 <> IssueSearchValues u2 l2 m2 =
    IssueSearchValues (ordNub (u1 <> u2)) (ordNubOn searchValueText (l1 <> l2)) (ordNubOn searchValueText (m1 <> m2))

instance Monoid IssueSearchValues where
  mempty = IssueSearchValues [] [] []

-- | Suggestions from the issues or PRs already loaded.
issueSearchValuesFromIssues :: [Issue] -> IssueSearchValues
issueSearchValuesFromIssues issues = IssueSearchValues {
  issueSearchValuesUsers = ordNub [untagName (simpleUserLogin u) | issue <- issues, u <- issueUser issue : V.toList (issueAssignees issue)]
  , issueSearchValuesLabels = ordNubOn searchValueText [labelValue l | issue <- issues, l <- V.toList (issueLabels issue)]
  , issueSearchValuesMilestones = ordNubOn searchValueText [SearchValue (milestoneTitle m) "" | Just m <- issueMilestone <$> issues]
  }

-- | Suggestions from the repo's full lists of labels and milestones.
issueSearchValuesFromRepo :: [IssueLabel] -> [Milestone] -> IssueSearchValues
issueSearchValuesFromRepo labels milestones = IssueSearchValues {
  issueSearchValuesUsers = []
  , issueSearchValuesLabels = labelValue <$> labels
  , issueSearchValuesMilestones = [SearchValue (milestoneTitle m) (fromMaybe "" (milestoneDescription m)) | m <- milestones]
  }

labelValue :: IssueLabel -> SearchValue
labelValue l = SearchValue (untagName (labelName l)) (fromMaybe "" (labelDesc l))

-- | GitHub's issue and pull request search syntax.
issueSearchSyntax :: IssueSearchKind -> IssueSearchValues -> SearchSyntax
issueSearchSyntax kind (IssueSearchValues {..}) = SearchSyntax {
  searchSyntaxFilters = filters
  , searchSyntaxHint = Just "Words without a filter search the text. Put - before a filter to exclude it."
  , searchSyntaxCheck = checkQualifiers filters
  , searchSyntaxNegatable = const True
  }
  where
    filters = [
      SearchFilter "is" "State or type" isValues True True
      , SearchFilter "state" "Open or closed" [SearchValue "open" "", SearchValue "closed" ""] True False
      , SearchFilter "label" "Has the label" issueSearchValuesLabels False True
      , SearchFilter "no" "Is missing" noValues True True
      , SearchFilter "author" "Opened by" users False False
      , SearchFilter "assignee" "Assigned to" users False False
      , SearchFilter "mentions" "Mentions the user" users False False
      , SearchFilter "commenter" "Has a comment by" users False False
      , SearchFilter "involves" "Author, assignee, mentioned user or commenter" users False False
      , SearchFilter "milestone" "In the milestone" issueSearchValuesMilestones False False
      ]
      <> (if kind == IssueSearchPulls then pullFilters else issueFilters)
      <> [
      SearchFilter "in" "Where to look for the words" [SearchValue "title" "", SearchValue "body" "", SearchValue "comments" ""] True True
      , SearchFilter "created" ("Created: " <> dateFormatHint) [] False False
      , SearchFilter "updated" ("Last updated: " <> dateFormatHint) [] False False
      , SearchFilter "closed" ("Closed: " <> dateFormatHint) [] False False
      , SearchFilter "comments" ("Number of comments: " <> numberFormatHint) [] False False
      , SearchFilter "sort" "Order of the results" sortValues True False
      , SearchFilter "repo" "In the repository owner/name" [] False True
      , SearchFilter "org" "In a repository of the organization" [] False True
      , SearchFilter "user" "In a repository of the user" [] False True
      ]

    issueFilters = [
      SearchFilter "reason" "Why it was closed" [SearchValue "completed" "", SearchValue "not planned" ""] True False
      , SearchFilter "linked" "Has a linked pull request" [SearchValue "pr" ""] True False
      ]

    pullFilters = [
      SearchFilter "review" "Review status" reviewValues True False
      , SearchFilter "review-requested" "Review requested from" users False False
      , SearchFilter "reviewed-by" "Reviewed by" users False False
      , SearchFilter "head" "Branch the changes come from" [] False False
      , SearchFilter "base" "Branch it merges into" [] False False
      , SearchFilter "status" "Status of the checks" [SearchValue "success" "", SearchValue "failure" "", SearchValue "pending" ""] True False
      , SearchFilter "draft" "Whether it's a draft" [SearchValue "true" "", SearchValue "false" ""] True False
      , SearchFilter "merged" ("Merged: " <> dateFormatHint) [] False False
      , SearchFilter "linked" "Has a linked issue" [SearchValue "issue" ""] True False
      ]

    users = SearchValue "@me" "You" : [SearchValue u "" | u <- issueSearchValuesUsers]

    -- Everything GitHub accepts, with the ones that matter for this kind of list first
    isValues = [SearchValue "open" "", SearchValue "closed" ""]
      <> (if kind == IssueSearchPulls then pullIsValues <> issueIsValues else issueIsValues <> pullIsValues)
      <> [SearchValue "locked" "Conversation locked", SearchValue "unlocked" "", SearchValue "public" "In a public repo", SearchValue "private" "In a private repo"]
    issueIsValues = [SearchValue "issue" "Issues only"]
    pullIsValues = [
      SearchValue "pr" "Pull requests only"
      , SearchValue "merged" "", SearchValue "unmerged" "Closed without merging"
      , SearchValue "draft" "", SearchValue "queued" "In the merge queue"
      ]

    noValues = [SearchValue "label" "", SearchValue "milestone" "", SearchValue "assignee" "", SearchValue "project" ""]

    reviewValues = [
      SearchValue "none" "Not reviewed yet"
      , SearchValue "required" "Needs a review before merging"
      , SearchValue "approved" ""
      , SearchValue "changes_requested" ""
      ]

    sortValues = [SearchValue v "" | v <- ["created-desc", "created-asc", "updated-desc", "updated-asc", "comments-desc", "comments-asc", "reactions-desc", "reactions-asc"]]
