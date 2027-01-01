# Make a package from a description

Describe what you need in plain language. packsmith looks for existing
functions, shows you a plan, and after your yes writes the package, runs
R's package check, and tests the numbers.

## Usage

``` r
make_package(description, chat = NULL, ask = interactive())
```

## Arguments

- description:

  What you need, in plain language. Say so if you want something written
  from scratch rather than built on existing packages.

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

The path of the draft, invisibly, or `NULL` if you cancelled.

## Details

Every function gets one label for the evidence behind its numbers:

- `matched`: agrees with an independent, existing function.

- `recovered`: finds known values in simulated or hand-worked data.

- `unverified`: runs, but nothing confirms the numbers.

- `failed`: a check did not pass. Either the code or the check is wrong,
  so do not rely on the function until you have looked at both.

The report also says what confirmed each main result of a function, such
as an estimate and its confidence interval: an existing function, or
only the AI's own calculation or simulation. packsmith asks the AI to
compare every main result with an existing function, or to say in the
plan which one comes closest and why it cannot be used. If a planned
function turns out not to give a result, packsmith offers others. It
asks you before it installs a package only for this.

Every check in the plan must pass for `matched` or `recovered`. The
checks are written by a separate AI conversation that never sees the
code. If one disagrees with the code, it is reworked once without
showing what the code returned, and it may not be made less strict. One
that crashes before comparing anything may be mended up to three times.
If a check with random data fails, it is repeated with other random
data. One that chance decides does not count, unless it can be reworked
with clearer data. The label also names the results in which a small
mistake would go unnoticed, as in
`its checks would miss small mistakes in table$se`: test these yourself.
Corrections are shown, and noted beside the label. Labels describe tests
on small examples. They are not a substitute for your own judgement
about the method.

For ten common methods, such as coefficient alpha, Mantel-Haenszel DIF
and the Rasch model, packsmith brings its own definitions and test cases
with known answers. The definitions guide the plan unless you ask for
something else. If the finished package gets one of the answers wrong,
its label is `failed`. A repair that breaks a right answer is undone. To
build without them, set `options(packsmith.cases = FALSE)`.

Code that deletes or writes files, runs system commands or uses the
internet is shown to you before it runs. Generated code runs in a
separate R process with a time limit and without your keys. This limits
accidents, but it is not a security sandbox.

## See also

[`try_package()`](https://www.okanbulut.com/packsmith/reference/try_package.md)
to try, keep or drop the result.

## Examples

``` r
if (FALSE) { # \dontrun{
make_package("Flag careless survey respondents using long-string,
  Mahalanobis distance and response time, with a plot")
} # }
```
