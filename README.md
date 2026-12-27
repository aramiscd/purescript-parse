# purescript-parse

Basic building blocks for the construction of combinatory parsers


## Example

Here is a parser for booleans


```
import Aramis.Parse.SimpleParser as Parse

parseBool =
    Parse.oneOf
        [ Parse.string "false" |> Parse.map ( \ _ -> [ False ] )
        , Parse.string "true" |> Parse.map ( \ _ -> [ True ] )
        ]
```
```
> Parse.run parseBool "true"
Just True

> Parse.run parseBool "false"
Just False

> Parse.run parseBool "asdf"
Nothing
```


## Usage

Use `SimpleParser` for simple parsers that do not require tokenization.
Or use `SimpleParser` for tokenization and `TokenParser` for the subsequent parsing.


## Documentation

(todo)

---

See [aramiscd/purescript-json](https://github.com/aramiscd/purescript-json) for a JSON parser based on this.

See [https://vimeo.com/171704565](https://vimeo.com/171704565) for an introduction to combinatory parsing.
