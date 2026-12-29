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
    direction, and that you extract the right part of each result. Existing
    functions often round what they return, or stop their search a little earlier, so
    use `tolerance = 0.002` unless the plan gives a reason for another one. Methods that
    search or sample at random, such as Metropolis-Hastings, the bootstrap or random
    splits, never agree that closely, with others or with themselves: allow them half a
    standard error of the estimate.
  - Test every result named after "to confirm". A mistake in any of them must make the
    test fail. If the function in `against` gives only some of them, name the others in
    `own`, and confirm those in the same code with known answers, or with your own
    calculation in base R. The researcher is told which results were really compared.
  - If the function named in `against` does not return what the check is about, or
    needs something that the data cannot give, say why in `cannot`. Then confirm the
    same numbers with known answers, or with your own calculation in base R. Never
    test something else instead, such as the number of rows.
  - For a `recover` check, simulate data from known values, with enough data that
    the true values must be recovered, and allow for sampling error with a
    tolerance that a wrong method would fail. The `tolerance` of `expect_equal()` is
    relative: 0.05 around a true value of 0.10 allows only 0.005. For an estimate
    within 0.05 of the truth, write `expect_lt(max(abs(estimate - truth)), 0.05)`. Or use a small case that you have
    worked out by hand, and show the working in a comment. A quantity calculated from
    estimates, such as information or a score, may be compared closely only with the
    formula at those same estimates, not at the true values.
  - A right method must pass in nearly every sample, whatever the seed. Work out how
    far its result varies by chance, and allow about four standard errors. Use enough
    data that a wrong method still fails. Of many significance tests at the 5% level, one
    in twenty is significant by chance: never expect that none is, or that all p-values
    are large. Test the size of the effects, or that few are significant. Estimated scores
    correlate with the true ones only as highly as the square root of their reliability.
    If a numbered check asks for more than a right method can give, use a limit that it
    can keep to, and say so in a comment.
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
- Test that numbers are right, not merely that something was returned. Each check is
  also run with the function's numbers changed, and it counts only if it then fails.
