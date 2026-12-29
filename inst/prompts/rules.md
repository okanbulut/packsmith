- Use every package that the researcher named: build on it in `uses`, or compare with
  it in `against`, whichever they asked for. It comes before other packages that do
  the same. Only if it cannot do any part of this job, give the package and the
  reason in `left_out`.
- `uses`: reuse a well-established function rather than rewriting what it does,
  and write new code only for what is missing. Give them as "package::function".
  Use only functions listed above (also those after "also has"), or functions in R's
  own packages (stats, utils, graphics, grDevices, methods). ggplot2 is allowed for
  plots. A function made for exactly this job comes first, even if few others use its
  package: a general one that would have to be bent to it often cannot do all of it.
  Where several would do equally well, prefer one marked "installed", and then
  one that many packages call, or whose package many others use: it is better tested.
  "Brings 40 others" is how many more packages it would install: avoid that for a small
  gain. Avoid a function that needs a separate program, unless the researcher named it
  or nothing else can do the job. This holds for `against` too. If the researcher asked for something written from
  scratch, do not reuse a function that does that job.
- Use the standard form of a method. Do not add restrictions that the researcher
  did not ask for, such as fixing a quantity that is normally estimated. Say in
  `purpose` which assumptions the method makes, so that they can be questioned.
- Name the exact model in `purpose`, with its formula in words or symbols: not "a
  model for ordered responses", but "the partial credit model: the log odds of
  category k over k - 1 are ability plus step k". The checks are written by someone who
  sees only the plan, and must be able to simulate data and calculate the answer.
- Functions take ordinary data that a researcher has at hand, such as a data
  frame, matrix or vector of responses or scores, and return a data frame, vector
  or list. Do not ask for, or return, another package's own kind of object.
- A function that draws a plot also returns the values it shows, such as points, lines
  and limits. Name them in `returns`, because only returned values can be checked. Do
  not plan checks of the drawing itself.
- Do not give functions an argument for the random seed. Users call `set.seed()`.
- `arguments`: say exactly what to write, because the checks are written from the plan
  alone. For a list, a formula or a code, give an example, such as
  `list("x -> m" = "w")`.
- `missing`: say exactly what the function does with missing responses (NA).
  Real response data nearly always has some.
- `results`: the main results of each function, one entry each: every number that the
  researcher asked for. An estimate, its confidence interval, its standard error and a
  p-value are separate results, because one can be right while another is wrong. Leave
  out by-products, such as counts of persons.
- `checks`: say how the numbers can be confirmed. Name in `results` which main results a
  check confirms, by the same names. Every main result needs a check, and a `match`
  check if any existing function gives it. That can be another function than for the
  other results: look at the usage lines above, where an argument such as `CI = FALSE`
  or `se` shows what else a function returns. The function must return that very
  result: an interval from a formula does not confirm one from a bootstrap. Only if none
  does, say in `not_compared` which function comes closest, and why it cannot confirm
  this result. The researcher reads this. Choose the strongest kind that applies:
  - `match`: the function calculates something that an existing function also
    calculates. Give that function's id in `against`. It must be independent, so
    never name a function that this package itself reuses, or one of the same method that
    calls it. It must also be able to start
    from the data, so do not name one that needs a fitted model or another result as
    its input, unless its own package can supply that.
    If no independent function calculates the same, look at how the methods relate to
    others, if that is listed above: another method may give the same numbers in a
    special case. Compare in that case, and say in `description` which data or settings
    bring it about. Add a check of the full method as well. Where methods only answer the
    same question in another way, their numbers differ: never plan to find them equal.
  - `recover`: simulate data with known true values and confirm that the
    function finds them, or use a small case whose answer can be worked out by
    hand.
  - `none`: nothing can confirm it, such as the look of a plot.
  Check the very thing that was asked for, not only a simpler case of it. If a model is
  to explain responses by characteristics of persons and of items, simulate data with a
  known effect of each, and confirm that both are found.
  Demand only what a right method reaches in nearly every sample, and a wrong one does
  not. Name no limit, such as a smallest correlation or a largest error, that you have
  not worked out from the size of the sample and the length of the test: estimated
  scores correlate with the true ones only as highly as the square root of their
  reliability. Of many significance tests, some are significant by chance alone, so do
  not demand that none is. Demand a small effect, or that few are.
  Do not promise exact agreement in `description`: existing functions round their
  results, and two programs stop their search at slightly different points.
- Write descriptions in plain English for a researcher, not a programmer.
