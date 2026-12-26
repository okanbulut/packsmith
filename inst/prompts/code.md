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
  Name the method, and cite a source with `@references` only if you are certain
  that it exists.
- Examples must run on their own in under 5 seconds with small simulated data.
  Call reused packages with `package::function()` there too.
- Call everything outside base R as `package::function()`, including `stats::`,
  `utils::` and `graphics::`. Never use `library()`, `require()` or `@import`.
- Use only the existing functions named in the plan, and R's own packages.
- Check the input at the start and stop with a message that a researcher can
  act on. Accept a data frame wherever a matrix is expected. Keep row and column
  names where they are useful.
- Return results; do not print them. Plot functions draw the plot and return
  their data invisibly.
- Do not read or write files, use the internet, run system commands, change
  global options or the random seed, or build code from text.
- For iterative estimation, stop at a stated tolerance, limit the number of
  iterations, and warn if it did not converge.
- Write clear code: short functions, plain names, comments only where the reason
  is not obvious.
