# Plan a package from a description

Looks for existing functions in the knowledge base and drafts a plan:
what to reuse, what to write, how missing data is treated, and how the
numbers will be checked. Nothing is built.
[`make_package()`](https://www.okanbulut.com/packsmith/reference/make_package.md)
calls this for you.

## Usage

``` r
plan_package(description, chat = NULL, con = NULL)
```

## Arguments

- description:

  What you need, in plain language.

- chat:

  The name of a model provider, such as `"openai"` or
  `"ollama/<model>"`, or a chat made with ellmer, such as
  [`ellmer::chat_openai_compatible()`](https://ellmer.tidyverse.org/reference/chat_openai_compatible.html)
  for any service that works like OpenAI's. By default,
  `getOption("packsmith.chat")`, or a provider whose key is set.

- con:

  A connection from `kb_open()`. Opened for you by default.

## Value

A `packsmith_plan`. If the request was too vague to plan, its `question`
says what to clarify and it has no functions.

## Details

Packages that you name are always considered: the plan uses them, or
says why not. packsmith may also suggest others from anywhere on CRAN.
It reads the help pages of a package from CRAN when it first needs them.
