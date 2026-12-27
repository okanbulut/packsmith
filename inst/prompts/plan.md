Plan the package. These existing functions were found in a knowledge base of
CRAN packages:

{{candidates}}

Packages that the researcher named: {{named}}

Rules for the plan:

- If the researcher lists functions, plan every one of them, with the names they
  gave. Otherwise plan the smallest set of functions that does what was asked:
  usually 1 to 4. Do not add extras.
- `existing`: if ONE function listed above already does the whole job as asked,
  give its id. Leave it empty if any part is missing, or if the researcher asked
  for something written from scratch. Still give the plan in both cases.
- Use every package that the researcher named: build on it in `uses`, or compare with
  it in `against`, whichever they asked for. It comes before other packages that do
  the same. Only if it cannot do any part of this job, give the package and the
  reason in `left_out`.
- `uses`: reuse a well-established function rather than rewriting what it does,
  and write new code only for what is missing. Give them as "package::function".
  Use only functions listed above (also those after "also has"), or functions in R's
  own packages (stats, utils, graphics, grDevices, methods). ggplot2 is allowed for
  plots. Where several would do equally well, prefer one marked "installed", both
  here and in `against`. If the researcher asked for something written from
  scratch, do not reuse a function that does that job.
- Use the standard form of a method. Do not add restrictions that the researcher
  did not ask for, such as fixing a quantity that is normally estimated. Say in
  `purpose` which assumptions the method makes, so that they can be questioned.
- Functions take ordinary data that a researcher has at hand, such as a data
  frame, matrix or vector of responses or scores, and return a data frame, vector
  or list. Do not ask for, or return, another package's own kind of object.
- Do not give functions an argument for the random seed. Users call `set.seed()`.
- `missing`: say exactly what the function does with missing responses (NA).
  Real response data nearly always has some.
- `checks`: give at least one check per function, saying how its numbers can be
  confirmed. Choose the strongest kind that applies:
  - `match`: the function calculates something that an existing function also
    calculates. Give that function's id in `against`. It must be independent, so
    never name a function that this package itself reuses.
  - `recover`: simulate data with known true values and confirm that the
    function finds them, or use a small case whose answer can be worked out by
    hand.
  - `none`: nothing can confirm it, such as the look of a plot.
- `name`: a short new package name, using only letters and digits. It must not be
  an existing package.
- Write descriptions in plain English for a researcher, not a programmer.
