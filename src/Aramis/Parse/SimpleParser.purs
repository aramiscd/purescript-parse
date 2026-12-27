-- | Parsing string input

module Aramis.Parse.SimpleParser
    ( Parser
    , Result
    , string
    , fail
    , succeed
    , skip
    , optional
    , zeroOrMore
    , oneOrMore
    , accumulate
    , oneOf
    , sequence
    , map
    , andThen
    , run
    ) where

import Aramis.Vorspiel

import Data.Array as Array
import Data.String as String

-- ## Data types

-- | Parser
type Parser a =
    String -> Maybe (Result a)

-- | Parse result
type Result a =
    { backlog :: String -- Input not yet read
    , values :: Array a -- intermediate results
    }

-- ## Basic parsers

-- | Parse a fixed string
string :: String -> Parser String
string match input =
    if
        String.startsWith (String.Pattern match) input then
        Just
            { backlog: String.drop (String.length match) input
            , values: [ match ]
            }
    else
        Nothing

-- | Always fail
fail :: forall a. Parser a
fail _ = Nothing

-- | Always succeed and produce a fixed list of values
succeed :: forall a. Array a -> Parser a
succeed values input =
    Just { backlog: input, values: values }

-- ## Combinators

-- | Apply a parser and discard the result
skip :: forall a. Parser a -> Parser a
skip parse input =
    case parse input of
        Nothing -> Nothing
        Just result -> Just { backlog: result.backlog, values: [] }

-- | Apply a parser if possible
optional :: forall a. Parser a -> Parser a
optional parse input =
    case parse input of
        Nothing -> Just { backlog: input, values: [] }
        Just result -> Just result

-- | Apply a parser as often as possible
zeroOrMore :: forall a. Parser a -> Parser a
zeroOrMore parse input =
    Just (accumulate parse { backlog: input, values: [] })

-- | Apply a parser as often as possible, but at least once
oneOrMore :: forall a. Parser a -> Parser a
oneOrMore parse input =
    case parse input of
        Nothing -> Nothing
        Just result -> Just (accumulate parse result)

-- | Accumulate parsed values from a parse backlog in a result structure
accumulate :: forall a. Parser a -> Result a -> Result a
accumulate parse acc =
    case parse acc.backlog of
        Nothing -> acc
        Just result -> accumulate parse { backlog: result.backlog, values: acc.values ++ result.values }

-- | Apply the first successful parser from a list of parsers
oneOf :: forall a. Array (Parser a) -> Parser a
oneOf parsers input =
    oneOfHelper parsers { backlog: input, values: [] }

-- | Apply several parsers in succession
sequence :: forall a. Array (Parser a) -> Parser a
sequence parsers input =
    sequenceHelper parsers { backlog: input, values: [] }

-- ## Transformations

-- | Transform the parsed values
map :: forall a b. (Array a -> Array b) -> Parser a -> Parser b
map f parse input =
    case parse input of
        Nothing -> Nothing
        Just result -> Just { backlog: result.backlog, values: f result.values }

-- | Transform the result of a parser
andThen :: forall a b. (Result a -> Maybe (Result b)) -> Parser a -> Parser b
andThen f parse input =
    case parse input of
        Nothing -> Nothing
        Just result -> f result

-- ## Execution

-- | Apply a parser and produce a final result
run :: forall a. Parser a -> String -> Maybe a
run parse input =
    case parse input of
        Just { backlog: "", values: [ value ] } -> Just value
        _ -> Nothing

-- Internal

oneOfHelper :: forall a. Array (Parser a) -> Result a -> Maybe (Result a)
oneOfHelper parsers acc =
    case Array.uncons parsers of
        Nothing -> Nothing
        Just { head, tail } ->
            case head acc.backlog of
                Nothing -> oneOfHelper tail acc
                Just result -> Just result

sequenceHelper :: forall a. Array (Parser a) -> Result a -> Maybe (Result a)
sequenceHelper parsers acc =
    case Array.uncons parsers of
        Nothing -> Just acc
        Just { head, tail } ->
            case head acc.backlog of
                Nothing -> Nothing
                Just { backlog, values } -> sequenceHelper tail { backlog: backlog, values: acc.values ++ values }
