module Sauron.Search.Completion (
  SearchSyntax(..)
  , SearchFilter(..)
  , SearchValue(..)
  , SearchProblem(..)
  , checkQualifiers

  , SearchCompletions(..)
  , SearchSuggestion(..)
  , searchCompletions
  , applySearchSuggestion
  , selectedSuggestion
  , clampSelection
  , finishedText
  , searchTokens

  , dateFormatHint
  , numberFormatHint
  ) where

import Data.String.Interpolate
import qualified Data.Text as T
import Relude


-- | The filter syntax a search box accepts, used to drive its completion popup. Each searchable
-- node provides its own (actions, issues, pulls, ...).
data SearchSyntax = SearchSyntax {
  searchSyntaxFilters :: [SearchFilter]
  -- | Shown while no filter value is being typed, to say what the search does
  , searchSyntaxHint :: Maybe Text
  -- | Check the whole search text. Only a 'SearchError' stops it being submitted.
  , searchSyntaxCheck :: Text -> Maybe SearchProblem
  -- | Whether the filter with this key can be negated with a leading @-@
  , searchSyntaxNegatable :: Text -> Bool
  }

-- | A @key:value@ filter.
data SearchFilter = SearchFilter {
  searchFilterKey :: Text
  , searchFilterDescription :: Text
  -- | Values to suggest after @key:@
  , searchFilterValues :: [SearchValue]
  -- | Whether 'searchFilterValues' are the only values allowed (used by 'checkQualifiers')
  , searchFilterValuesClosed :: Bool
  -- | Whether the filter can be given more than once (e.g. several labels). Ones that can't aren't
  -- suggested again once used.
  , searchFilterRepeatable :: Bool
  }

data SearchValue = SearchValue {
  searchValueText :: Text
  , searchValueDescription :: Text
  }

data SearchProblem =
  SearchError Text
  | SearchWarning Text

-- | A check for GitHub-style search text, where words without a filter are searched as text and a
-- filter can be negated with a leading @-@. Unknown filters are only warned about, since GitHub
-- searches for them as text rather than rejecting them.
checkQualifiers :: [SearchFilter] -> Text -> Maybe SearchProblem
checkQualifiers filters text = viaNonEmpty head (mapMaybe errorFor qualifiers) <|> viaNonEmpty head (mapMaybe warningFor qualifiers)
  where
    qualifiers = [(T.toLower key, unquote (T.drop 1 value))
                 | (key, value) <- T.breakOn ":" . T.dropWhile (== '-') <$> searchTokens text
                 , not (T.null value)]

    errorFor (key, value) = case findFilter filters key of
      Just _ | T.null value -> Just (SearchError [i|#{key}: needs a value|])
      Just (SearchFilter {searchFilterValuesClosed=True, searchFilterValues})
        | T.toLower value `notElem` (T.toLower . searchValueText <$> searchFilterValues) -> Just (SearchError [i|Unknown value "#{key}:#{value}"|])
      _ -> Nothing

    warningFor (key, _) = case findFilter filters key of
      Nothing -> Just (SearchWarning [i|Unknown filter "#{key}:", so GitHub will search for it as text|])
      Just _ -> Nothing

data SearchCompletions = SearchCompletions {
  -- | What the filter whose value is being typed expects, or else the syntax's general hint
  searchCompletionsHint :: Maybe Text
  , searchCompletionsSuggestions :: [SearchSuggestion]
  }

data SearchSuggestion = SearchSuggestion {
  -- | The whole token to put in place of the one being typed, e.g. @is:active@ or @branch:@
  searchSuggestionToken :: Text
  , searchSuggestionDescription :: Text
  }

-- | Completions for the last token of the search text, which is where the cursor is while typing.
searchCompletions :: SearchSyntax -> Text -> SearchCompletions
searchCompletions (SearchSyntax {..}) text = case T.breakOn ":" current of
  (prefix, "") -> SearchCompletions {
    searchCompletionsHint = searchSyntaxHint
    , searchCompletionsSuggestions = rankByMatch searchSuggestionToken prefix [
        SearchSuggestion (negation <> searchFilterKey f <> ":") (searchFilterDescription f)
        | f <- searchSyntaxFilters
        , T.toLower (searchFilterKey f) `notElem` usedKeys
        , T.null negation || searchSyntaxNegatable (searchFilterKey f)
        ]
    }
  (key, T.drop 1 -> valuePrefix) -> case findFilter searchSyntaxFilters key of
    Nothing -> SearchCompletions searchSyntaxHint []
    Just f -> SearchCompletions {
      searchCompletionsHint = Just (searchFilterDescription f)
      , searchCompletionsSuggestions =
          [SearchSuggestion (negation <> key <> ":" <> quoteIfNeeded (searchValueText v)) (searchValueDescription v)
          | v <- rankByMatch searchValueText (T.dropWhile (== '"') valuePrefix) (searchFilterValues f)]
      }
  where
    (negation, current) = T.span (== '-') (lastToken text)
    usedKeys = [T.toLower k
               | (k, v) <- T.breakOn ":" . T.dropWhile (== '-') <$> searchTokens (finishedText text)
               , not (T.null v)
               , maybe False (not . searchFilterRepeatable) (findFilter searchSyntaxFilters k)]

-- | Replace the token being typed with the suggestion. A completed value gets a trailing space so
-- the next filter can be typed straight away; a completed key doesn't, since its value comes next.
applySearchSuggestion :: Text -> SearchSuggestion -> Text
applySearchSuggestion text (SearchSuggestion {searchSuggestionToken}) =
  finishedText text <> searchSuggestionToken <> bool " " "" (":" `T.isSuffixOf` searchSuggestionToken)

-- | The suggestion Enter would complete: the one picked with the arrow keys, or else the first once
-- part of a token has been typed. Nothing is picked while the token is empty or already typed out in
-- full, so Enter submits the search then.
selectedSuggestion :: Text -> [SearchSuggestion] -> Maybe Int -> Maybe Int
selectedSuggestion text suggestions picked = case suggestions of
  [] -> Nothing
  top : _ -> clampSelection suggestions <$> (picked <|> (0 <$ guard (startedTyping top)))
  where
    token = lastToken text
    startedTyping top = not (T.null token) && T.toLower token /= T.toLower (searchSuggestionToken top)

-- | Keep a selected suggestion index within the list.
clampSelection :: [a] -> Int -> Int
clampSelection xs n = max 0 (min (length xs - 1) n)

-- | The search text before the token being typed.
finishedText :: Text -> Text
finishedText text = T.dropEnd (T.length (lastToken text)) text

-- | The token being typed: empty after a trailing space, unless that space is inside quotes.
lastToken :: Text -> Text
lastToken text = case viaNonEmpty last (searchTokens text) of
  Just token | token `T.isSuffixOf` text -> token
  _ -> ""

-- | Split on spaces, keeping quoted values like @label:"good first issue"@ together.
searchTokens :: Text -> [Text]
searchTokens (T.dropWhile (== ' ') -> t)
  | T.null t = []
  | otherwise = token : searchTokens rest
  where
    (token, rest) = T.splitAt (tokenLength False 0) t
    tokenLength inQuotes n = case T.uncons (T.drop n t) of
      Nothing -> n
      Just (' ', _) | not inQuotes -> n
      Just ('"', _) -> tokenLength (not inQuotes) (n + 1)
      Just _ -> tokenLength inQuotes (n + 1)

-- | How to write a date (or date range) in a filter value.
dateFormatHint :: Text
dateFormatHint = "YYYY-MM-DD, >=YYYY-MM-DD, or YYYY-MM-DD..YYYY-MM-DD"

-- | How to write a number (or range) in a filter value.
numberFormatHint :: Text
numberFormatHint = "10, >10, or 5..10"

findFilter :: [SearchFilter] -> Text -> Maybe SearchFilter
findFilter filters key = find ((== T.toLower key) . T.toLower . searchFilterKey) filters

unquote :: Text -> Text
unquote = T.dropAround (== '"')

quoteIfNeeded :: Text -> Text
quoteIfNeeded t
  | T.any (== ' ') t = "\"" <> t <> "\""
  | otherwise = t

-- | Keep the items matching the typed text: those starting with it first, then (once a couple of
-- characters are typed, since a single one matches too much) those containing it.
rankByMatch :: (a -> Text) -> Text -> [a] -> [a]
rankByMatch getText typed xs = filter (startsWith . getText) xs <> infixMatches
  where
    infixMatches
      | T.length typed < 2 = []
      | otherwise = filter (\x -> not (startsWith (getText x)) && contains (getText x)) xs
    typed' = T.toLower typed
    startsWith = T.isPrefixOf typed' . T.toLower
    contains = T.isInfixOf typed' . T.toLower
