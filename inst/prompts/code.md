Write the R code for this package.

<plan>
{{plan}}
</plan>

Help for the existing functions the plan mentions:

{{help}}

Rules:

- Give one entry per planned function, named exactly as in the plan. Put any
  helper it needs in the same entry, below it, with `#' @noRd`.
- Follow the plan exactly for the arguments, the returned value and the
  treatment of missing responses.
- Write roxygen2 comments for each planned function: a title, a short
  description, `@param` for every argument, `@return`, `@examples` and `@export`.
  Use no other tags apart from `@details`, `@references`, `@seealso` and `@noRd`,
  and no inline R code. Name the method, and cite a source with `@references` only if you are certain
  that it exists.
- Examples must run on their own in under 5 seconds with small simulated data.
  Call reused packages with `package::function()` there too.
- Call everything outside base R as `package::function()`, including `stats::`,
  `utils::` and `graphics::`. Never use `library()`, `require()` or `@import`.
- Call every existing function listed in the plan's `uses`. Do not rewrite what
  they already do. You may also call other exported functions of those same
  packages where they are needed, for example to prepare the input. Use no other
  packages apart from R's own.
- Do the whole job. If the help does not show how to use an existing function, do
  without it and write that part yourself in base R. Never give a function that stops
  because a part of it is not written or its documentation is missing.
- The functions named in `against` are used to check your numbers independently.
  Never call them.
- Check the input briefly at the start, for the mistakes a researcher is likely
  to make, and stop with a message that they can act on. Accept a data frame wherever a matrix is expected. Keep row and column
  names where they are useful.
- Take results of existing functions apart by the names in their help above. Where the
  help does not say, look the part up by its name and stop with a clear message if it
  is not there. Never catch an error from an existing function to return missing
  values instead: the researcher would not learn that something is wrong.
- Return results; do not print them. Plot functions draw the plot and return
  their data invisibly.
- For random numbers use R's own functions, such as `sample()` and
  `stats::rnorm()`. Do not take a seed argument or call `set.seed()`: users set
  the seed themselves.
- Do not read or write files, use the internet, run system commands, change
  global options, or build code from text.
- For iterative estimation, stop at a stated tolerance, limit the number of
  iterations, and warn if it did not converge.
- Write clear code: short functions, plain names, comments only where the reason
  is not obvious.
