# Search the knowledge base

Finds functions by plain-language description, or by the author of a
method, such as "Horn's method for the number of factors". Works offline
and needs no AI key once the knowledge base has been built with
[`kb_build()`](https://www.okanbulut.com/packsmith/reference/kb_build.md).

## Usage

``` r
kb_search(query, n = 10, package = NULL, con = NULL)
```

## Arguments

- query:

  What you are looking for, in plain language.

- n:

  The largest number of results to return.

- package:

  Look only in this package, such as `"mirt"`. By default, in all
  psychometric packages and the packages you kept.

- con:

  A connection from `kb_open()`. Opened for you by default.

## Value

A data frame with the best matches first: `id` (package and help topic),
`title`, the psychometric `methods` it is linked to, the package's
`license`, how many other CRAN packages call it (`used_by`), a `url` for
the help page, and a relevance `score`. Printing it also names other
methods that answer the same question.

## Examples

``` r
if (FALSE) { # \dontrun{
kb_search("coefficient omega with confidence intervals")
kb_search("person fit", package = "mirt")
} # }
```
