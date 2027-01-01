# Change a package you made

Say what should be different, in plain language. packsmith plans the
change, shows you what is new, what changes and what stays, and after
your yes rewrites only that. Then every check runs again, also those of
the functions that stay the same.

## Usage

``` r
change_package(name, change, chat = NULL, ask = interactive())

undo_change(name)
```

## Arguments

- name:

  The package's name, as shown by
  [`my_packages()`](https://www.okanbulut.com/packsmith/reference/my_packages.md).

- change:

  What should change, in plain language.

- chat:

  The name of a model provider, such as `"openai"` or
  `"ollama/<model>"`, or a chat made with ellmer, such as
  [`ellmer::chat_openai_compatible()`](https://ellmer.tidyverse.org/reference/chat_openai_compatible.html)
  for any service that works like OpenAI's. By default,
  `getOption("packsmith.chat")`, or a provider whose key is set.

- ask:

  Whether to ask you before building, installing packages or running
  risky code. With `FALSE`, the plan is built as it is, and anything
  that would need your approval stops the build.

## Value

`change_package()` returns the path of the changed package, or `NULL` if
you cancelled. `undo_change()` returns the package's name. Both
invisibly.

## Details

The version before the change is always kept: `undo_change()` brings it
back. If you had already kept the package, the installed version stays
in use until you keep the new one with
[`keep_package()`](https://www.okanbulut.com/packsmith/reference/try_package.md).

## Examples

``` r
if (FALSE) { # \dontrun{
change_package("itemlens", "Add a plot of the item curves")
undo_change("itemlens")
} # }
```
