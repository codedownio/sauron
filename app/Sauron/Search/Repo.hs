module Sauron.Search.Repo (
  repoSearchSyntax
  ) where

import Relude
import Sauron.Search.Completion


-- | GitHub's repository search syntax, suggesting owners and languages from the repos already loaded.
repoSearchSyntax :: [Text] -> [Text] -> SearchSyntax
repoSearchSyntax owners languages = SearchSyntax {
  searchSyntaxFilters = filters
  , searchSyntaxHint = Just "Words without a filter search names and descriptions. Put - before a filter to exclude it."
  , searchSyntaxCheck = checkQualifiers filters
  , searchSyntaxNegatable = const True
  }
  where
    filters = [
      SearchFilter "user" "Owned by the user" ownerValues False True
      , SearchFilter "org" "Owned by the organization" ownerValues False True
      , SearchFilter "repo" "The repository owner/name" [] False True
      , SearchFilter "language" "Main language" [SearchValue l "" | l <- languages] False True
      , SearchFilter "topic" "Has the topic" [] False True
      , SearchFilter "in" "Where to look for the words" inValues True True
      , SearchFilter "is" "Visibility" [SearchValue "public" "", SearchValue "private" ""] True False
      , SearchFilter "fork" "Include forks, or show only forks" [SearchValue "true" "Include forks", SearchValue "only" "Only forks"] True False
      , SearchFilter "archived" "Whether it's archived" booleanValues True False
      , SearchFilter "template" "Whether it's a template" booleanValues True False
      , SearchFilter "mirror" "Whether it's a mirror" booleanValues True False
      , SearchFilter "license" "License keyword" licenseValues False False
      , SearchFilter "stars" ("Number of stars: " <> numberFormatHint) [] False False
      , SearchFilter "forks" ("Number of forks: " <> numberFormatHint) [] False False
      , SearchFilter "size" ("Size in KB: " <> numberFormatHint) [] False False
      , SearchFilter "topics" ("Number of topics: " <> numberFormatHint) [] False False
      , SearchFilter "good-first-issues" ("Issues labeled \"good first issue\": " <> numberFormatHint) [] False False
      , SearchFilter "help-wanted-issues" ("Issues labeled \"help wanted\": " <> numberFormatHint) [] False False
      , SearchFilter "created" ("Created: " <> dateFormatHint) [] False False
      , SearchFilter "pushed" ("Last pushed to: " <> dateFormatHint) [] False False
      , SearchFilter "sort" "Order of the results" sortValues True False
      ]

    ownerValues = SearchValue "@me" "You" : [SearchValue o "" | o <- owners]

    inValues = [SearchValue v "" | v <- ["name", "description", "readme", "topics"]]

    booleanValues = [SearchValue "true" "", SearchValue "false" ""]

    licenseValues = [SearchValue v "" | v <- ["mit", "apache-2.0", "gpl-3.0", "agpl-3.0", "lgpl-3.0", "bsd-3-clause", "bsd-2-clause", "mpl-2.0", "unlicense"]]

    sortValues = [SearchValue v "" | v <- ["stars-desc", "stars-asc", "forks-desc", "forks-asc", "updated-desc", "updated-asc", "help-wanted-issues-desc", "help-wanted-issues-asc"]]
