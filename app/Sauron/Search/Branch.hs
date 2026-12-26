module Sauron.Search.Branch (
  branchSearchSyntax
  ) where

import Relude
import Sauron.Search.Completion


-- | Branch lists are filtered locally by name, so there are no filters to complete.
branchSearchSyntax :: SearchSyntax
branchSearchSyntax = SearchSyntax {
  searchSyntaxFilters = []
  , searchSyntaxHint = Just "Shows the branches whose name contains this text"
  , searchSyntaxCheck = const Nothing
  , searchSyntaxNegatable = const False
  }
