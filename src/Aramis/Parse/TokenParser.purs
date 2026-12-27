-- | Parsing of tokenized input

module Aramis.Parse.TokenParser
    ( Parser
    , Result
    , values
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

-- ## Data types

-- | Parser
type Parser src dst =
    Array src -> Maybe (Result src dst)

-- | Parse result
type Result src dst =
    { backlog :: Array src -- Input not yet read
    , values :: Array dst -- intermediate results
    }

-- ## Basic parsers

-- | Parse a fixed sequence of values
values :: forall a. Eq a => Array a -> Parser a a
values match input = do
    let
        isMatch = Array.take (Array.length match) input == match

    case isMatch of
        false ->
            Nothing

        true ->
            Just
                { backlog: Array.drop (Array.length match) input
                , values: match
                }

-- | Always fail
fail :: forall src dst. Parser src dst
fail _ =
    Nothing

-- | Always succeed and produce a fixed list of values
succeed :: forall src dst. Array dst -> Parser src dst
succeed vals input =
    Just
        { backlog: input
        , values: vals
        }

-- ## Combinators

-- | Apply a parser and discard the result
skip :: forall src dst. Parser src dst -> Parser src dst
skip parse input =
    case parse input of
        Nothing ->
            Nothing

        Just result ->
            Just
                { backlog: result.backlog
                , values: []
                }

-- | Apply a parser if possible
optional :: forall src dst. Parser src dst -> Parser src dst
optional parse input =
    case parse input of
        Just result ->
            Just result

        Nothing ->
            Just
                { backlog: input
                , values: []
                }

-- | Apply a parser as often as possible
zeroOrMore :: forall src dst. Parser src dst -> Parser src dst
zeroOrMore parse input =
    Just
        ( accumulate parse
              { backlog: input
              , values: []
              }
        )

-- | Apply a parser as often as possible, but at least once
oneOrMore :: forall src dst. Parser src dst -> Parser src dst
oneOrMore parse input =
    case parse input of
        Nothing ->
            Nothing

        Just result ->
            Just (accumulate parse result)

-- | Accumulate parsed values from a parse backlog in a result structure
accumulate :: forall src dst. Parser src dst -> Result src dst -> Result src dst
accumulate parse acc =
    case parse acc.backlog of
        Nothing ->
            acc

        Just result ->
            accumulate parse
                { backlog: result.backlog
                , values: acc.values ++ result.values
                }

-- | Apply the first successful parser from a list of parsers
oneOf :: forall src dst. Array (Parser src dst) -> Parser src dst
oneOf parsers input =
    oneOfHelper parsers
        { backlog: input
        , values: []
        }

-- | Apply several parsers in succession
sequence :: forall src dst. Array (Parser src dst) -> Parser src dst
sequence parsers input =
    sequenceHelper parsers
        { backlog: input
        , values: []
        }

-- ## Transformations

-- | Transform the parsed values
map :: forall src dst1 dst2. (Array dst1 -> Array dst2) -> Parser src dst1 -> Parser src dst2
map f parse input =
    case parse input of
        Nothing ->
            Nothing

        Just result ->
            Just
                { backlog: result.backlog
                , values: f result.values
                }

-- | Transform the result of a parser
andThen :: forall src dst1 dst2. (Result src dst1 -> Maybe (Result src dst2)) -> Parser src dst1 -> Parser src dst2
andThen f parse input =
    case parse input of
        Nothing ->
            Nothing

        Just result ->
            f result

-- ## Execution

-- | Apply a parser and produce a final result
run :: forall src dst. Parser src dst -> Array src -> Maybe dst
run parse input =
    case parse input of
        Just
            { backlog: []
            , values: [ value ]
            }
        ->
            Just value

        _ ->
            Nothing

-- Internal

oneOfHelper :: forall src dst. Array (Parser src dst) -> Result src dst -> Maybe (Result src dst)
oneOfHelper parsers acc =
    case Array.uncons parsers of
        Nothing ->
            Nothing

        Just { head, tail } ->
            case head acc.backlog of
                Just result ->
                    Just result

                Nothing ->
                    oneOfHelper tail acc

sequenceHelper :: forall src dst. Array (Parser src dst) -> Result src dst -> Maybe (Result src dst)
sequenceHelper parsers acc =
    case Array.uncons parsers of
        Nothing ->
            Just acc

        Just { head, tail } ->
            case head acc.backlog of
                Nothing ->
                    Nothing

                Just { backlog, values: vals } ->
                    sequenceHelper tail
                        { backlog: backlog
                        , values: acc.values ++ vals
                        }
