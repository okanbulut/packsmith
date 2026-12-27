Write tests that confirm the numbers produced by an R package. The code has not
been shown to you on purpose: the tests must come from the plan alone, so that
they can catch mistakes in the code. They cannot be changed later.

<plan>
{{plan}}
</plan>

The checks to write, by number:

{{checks}}

Help for the existing functions to compare with:

{{help}}

Rules:

- `checks`: give one entry for each numbered check above, with testthat code
  containing one or more `test_that()` blocks.
  - For a `match` check, call both the package's function and the function named
    in `against`, written as `package::function()`, on the same data, and compare
    the numbers. Take care that both use the same definition, scale and
    direction, and that you extract the right part of each result.
  - For a `recover` check, simulate data from known values, with enough data that
    the true values must be recovered, and allow for sampling error with a
    tolerance that a wrong method would fail. Or use a small case that you have
    worked out by hand, and show the working in a comment.
- `missing`: give one entry for each of these functions: {{functions}}. Put `NA` in the data
  and test that the function treats it exactly as the plan says.
- Call the package's own functions by name, without `library()`. Call everything
  outside base R and testthat as `package::function()`. The packages that the
  plan reuses may prepare the data, but never supply the answer to compare with.
- Rely only on what the plan promises: the arguments, the returned value and the
  names it states. Do not test messages word for word, or anything the plan does
  not mention.
- Use `set.seed()` before random numbers. Each entry must finish in under 20
  seconds.
- Put every expectation inside `test_that()`. Do not use `try()`, `tryCatch()` or
  mocking, and do not define a function that the package provides.
- Never skip a test. Do not read, write or delete files or use the internet.
- To test a plot, open `grDevices::pdf(NULL)` first, and test the values that the
  function returns. Never look into the drawing itself, for example with `trace()` or
  a recorded plot. If a check asks for something that can only be seen in the drawing,
  leave that part out.
- Test that numbers are right, not merely that something was returned.
