{-# LANGUAGE TupleSections #-}

module Sauron.Search.Notification (
  parseNotificationSearch
  , notificationSearchSyntax
  ) where

import qualified Data.List as L
import Data.String.Interpolate
import qualified Data.Text as T
import GitHub
import Relude
import Sauron.Search.Completion


-- | Parse a notification search into a predicate. The notifications endpoint can't filter, so this
-- runs over the fetched list. Several values for one filter match any of them (@repo:a repo:b@);
-- different filters, negated filters (@-reason:subscribed@) and plain words (matched against the
-- title) must all match.
parseNotificationSearch :: Text -> Either Text (Notification -> Bool)
parseNotificationSearch text = do
  terms <- traverse parseTerm (searchTokens text)
  let alternatives = L.groupBy ((==) `on` fst) (sortOn fst [(key, p) | (Just key, False, p) <- terms])
  let required = [if negated then not . p else p | (key, negated, p) <- terms, isNothing key || negated]
  return $ \n -> all ($ n) required && all (any (($ n) . snd)) alternatives
  where
    parseTerm :: Text -> Either Text (Maybe Text, Bool, Notification -> Bool)
    parseTerm token = case T.breakOn ":" positive of
      (_, "") -> Right (Nothing, negated, T.isInfixOf (T.toLower positive) . T.toLower . subjectTitle . notificationSubject)
      (T.toLower -> key, T.dropAround (== '"') . T.drop 1 -> value)
        | T.null value -> Left [i|#{key}: needs a value|]
        | otherwise -> (Just key, negated,) <$> filterFor key value
      where
        (negation, positive) = T.span (== '-') token
        negated = not (T.null negation)

    filterFor "is" "read" = Right (not . notificationUnread)
    filterFor "is" "unread" = Right notificationUnread
    filterFor "type" value = case find ((== T.toLower value) . searchValueText . fst) typeValues of
      Just (_, subjectType') -> Right ((== subjectType') . subjectType . notificationSubject)
      Nothing -> Left [i|Unknown value "type:#{value}"|]
    filterFor "reason" value = case find ((== T.replace "-" "_" (T.toLower value)) . searchValueText . fst) reasonValues of
      Just (_, reason) -> Right ((== reason) . notificationReason)
      Nothing -> Left [i|Unknown value "reason:#{value}"|]
    filterFor "repo" value = Right ((== T.toLower value) . T.toLower . repoFullName . notificationRepo)
    filterFor "org" value = Right ((== T.toLower value) . T.toLower . untagName . simpleOwnerLogin . repoRefOwner . notificationRepo)
    filterFor key _ = Left [i|Unknown filter "#{key}:"|]

-- | The syntax for the completion popup, suggesting repos and orgs from the notifications loaded.
notificationSearchSyntax :: [Notification] -> SearchSyntax
notificationSearchSyntax notifications = SearchSyntax {
  searchSyntaxFilters = [
    SearchFilter "is" "Read or unread" [SearchValue "unread" "", SearchValue "read" ""] True False
    , SearchFilter "type" "What the notification is about" (fst <$> typeValues) True True
    , SearchFilter "reason" "Why you got it" (fst <$> reasonValues) True True
    , SearchFilter "repo" "In the repository" [SearchValue r "" | r <- ordNub (repoFullName . notificationRepo <$> notifications)] False True
    , SearchFilter "org" "In a repository of the owner" [SearchValue o "" | o <- ordNub (untagName . simpleOwnerLogin . repoRefOwner . notificationRepo <$> notifications)] False True
    ]
  , searchSyntaxHint = Just "Words without a filter match the title. Put - before a filter to exclude it."
  , searchSyntaxCheck = either (Just . SearchError) (const Nothing) . parseNotificationSearch
  , searchSyntaxNegatable = const True
  }

repoFullName :: RepoRef -> Text
repoFullName (RepoRef {..}) = untagName (simpleOwnerLogin repoRefOwner) <> "/" <> untagName repoRefRepo

-- | Values of @type:@, with the subject type each one matches.
typeValues :: [(SearchValue, Text)]
typeValues = [
  (SearchValue "issue" "", "Issue")
  , (SearchValue "pr" "Pull request", "PullRequest")
  , (SearchValue "release" "", "Release")
  , (SearchValue "discussion" "", "Discussion")
  , (SearchValue "check-suite" "Workflow runs", "CheckSuite")
  , (SearchValue "commit" "", "Commit")
  ]

reasonValues :: [(SearchValue, NotificationReason)]
reasonValues = [
  (SearchValue "review_requested" "Your review was requested", ReviewRequestedReason)
  , (SearchValue "mention" "You were mentioned", MentionReason)
  , (SearchValue "team_mention" "A team you're on was mentioned", TeamMentionReason)
  , (SearchValue "assign" "You were assigned", AssignReason)
  , (SearchValue "author" "You opened it", AuthorReason)
  , (SearchValue "comment" "You commented", CommentReason)
  , (SearchValue "state_change" "You opened or closed it, or merged it", StateChangeReason)
  , (SearchValue "ci_activity" "A workflow run you triggered finished", CiActivityReason)
  , (SearchValue "subscribed" "You're watching the repository", SubscribedReason)
  , (SearchValue "manual" "You subscribed to it", ManualReason)
  , (SearchValue "invitation" "You were invited to the repository", InvitationReason)
  , (SearchValue "approval_requested" "A deployment needs your approval", ApprovalRequestedReason)
  , (SearchValue "security_alert" "A security vulnerability was found", SecurityAlertReason)
  , (SearchValue "security_advisory_credit" "You were credited on a security advisory", SecurityAdvisoryCreditReason)
  , (SearchValue "member_feature_requested" "A member asked for a feature", MemberFeatureRequestedReason)
  ]
