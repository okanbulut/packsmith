# packsmith <img src="man/figures/logo.png" align="right" height="139" alt="packsmith logo">

Describe the analysis you need in plain language and get a tested R package,
built on what psychometric packages on CRAN already do. Keep it if it is useful,
drop it if not.

> This is an early version, and you can
> [help test it](https://www.okanbulut.com/packsmith/articles/testers.html). The website
> is <https://www.okanbulut.com/packsmith/>.

## Start

```r
install.packages("remotes")
remotes::install_github("okanbulut/packsmith")

library(packsmith)
kb_build()                                  # once; needs internet, no AI key
kb_search("differential item functioning")  # free and offline from here on
```

Making packages needs an AI model. Set a key such as `OPENAI_API_KEY`, or use
[a local model or another service](https://www.okanbulut.com/packsmith/articles/start.html#choose-an-ai-model):

```r
options(packsmith.chat = "openai")          # or "anthropic", "ollama/<model>", ...

make_package("Flag careless survey respondents using long-string,
              Mahalanobis distance and response time, with a plot")
```

Name the packages you want it to build on, such as "with psych and mirt", and it
always considers them. It also suggests others, from the titles and descriptions of
everything on CRAN.

You see a plan first: what is reused, what is written, how missing data is
treated, and how the numbers will be checked. Then:

```r
try_package("...")    # use the draft without installing it
keep_package("...")   # install it, and let later packages build on it
drop_package("...")   # delete it
my_packages()         # everything you have made
```

Not quite what you wanted? Say what should be different:

```r
change_package("...", "Add a plot of the item curves")
undo_change("...")    # go back to the version before
```

Only what the change touches is written again. Every check runs again, and the
version before is always kept.

## What the labels mean

| Label | Meaning |
|---|---|
| `matched` | Agrees with an independent, existing function |
| `recovered` | Finds the known answers in simulated or hand-worked data |
| `unverified` | Runs, but nothing confirms the numbers |
| `failed` | A check did not pass. The code or the check is wrong, so look at both first |

One label covers the whole function, so the report also says what confirmed each main
result, such as an estimate and its confidence interval:

```
alpha_boot(): matched, but not in every result
  alpha: agrees with psych::alpha()
  confidence interval: confirmed only by the AI's own calculation or simulation
```

packsmith asks the AI to compare every main result with an existing function, or to say
which one comes closest and why it cannot be used. You see this in the plan, before you say
yes. If a function turns out not to give a result after all, packsmith offers the AI up to
four others before that result rests on the AI's own calculation alone. The AI itself names the main results and says which check covers them, so look whether
one is missing.

Every check that could be written must pass for `matched` or `recovered`. If one could
not be written, the label says `(not all of it could be checked)`. The checks are
written from the plan by a separate AI conversation that never sees the code. If
one fails, it is reworked once without showing what the code returned, because
the check itself can contain a slip. Its author sees only what the existing functions
returned. It may not be made less strict. A check that
crashes before comparing anything may be mended further. packsmith also runs each
check on deliberately wrong numbers: if it still passes, it is reworked or does not
count. At the end, it makes one result after the other 10% too high or too low, for up
to a minute. The label names those where no check notices, as in `matched (its checks
would miss small mistakes in table$se)`: test these yourself. If a check with random data
fails, packsmith repeats it with other random data. If it then passes, chance decides
it: it is reworked with clearer data, or does not count for or against the code. For ten common methods, such as coefficient alpha, Mantel-Haenszel DIF and the
Rasch model, packsmith also brings its own
[test cases with known answers](https://github.com/okanbulut/packsmith/tree/main/data-raw/cases).
A package that gets one of them wrong is `failed`, and the label says how many were
right, and for which result. Corrections are shown
before and after, and noted beside the label, as in `matched (a check was
corrected)`. The author of the code can never change a check, and the code may
not call the function it is compared with. A repair that breaks a known answer is undone. (The first design had no
rework. Live tests showed that the checks themselves are sometimes wrong.)

The labels describe tests on small examples. They do not replace your judgement
about whether the method suits your data.

How often the labels are right:
[Tests](https://www.okanbulut.com/packsmith/articles/tests.html).

## Safety

- A reused function must exist in the knowledge base or in an installed package.
- Code that deletes or writes files, runs system commands, uses the internet or
  evaluates text as code is shown to you before it runs, including code in help
  examples. If the code changes after your yes, you are asked again.
- Generated code is checked in a separate R process with a time limit and
  without the keys and passwords in your environment or `.Renviron`.
- These steps catch accidents and obvious problems. **They are not a security
  sandbox**: code written to get around them could.
- Deleting a package you kept asks first, unless you set `ask = FALSE`.
- packsmith's own tests run on Windows, Mac and Linux after every change to its
  code. Complete builds with a real AI have been tried on Linux only.

## The knowledge base

| | |
|---|---|
| CRAN packages indexed | 26,206 |
| Psychometric packages read in full | 587 |
| Help topics | 20,058 (15,100 document functions) |
| Psychometric methods | 120 in 17 areas |
| Links between methods | 135 |
| Links between functions and methods | about 7,600 |
| Links between packages | 119,852 needed to run, 7,413 needed to compile |
| Links between functions | 8,147 from a package to a function it calls, 6,081 from one function to another |
| File size | 120 MB |
| Time to build | 2 to 5 minutes |

Measured on 2026-12-28, the search on 2026-12-29. On 22 test questions with known
good answers, a right answer was in the top 10 for 21, and on 36 further questions
that the search was not tuned on, for 31. `data-raw/search-check.R` repeats this.

The links between functions come from the source code of 4,057 CRAN packages: the
psychometric ones and all that need one of them. packsmith uses the links in three ways:

- A function that many packages call comes higher in a search, as far as it fits the question.
- A plan shows what has to be installed for it, including programs such as JAGS.
- A function is not checked against one that calls it for the same method, because the
  two would agree even if both were wrong.

The links between methods say, for example, that equating is a family of methods, or that
the intraclass correlation gives the same numbers as coefficient alpha if the items take the
place of the raters. When packsmith plans a package, such a special case can be a check that
no other package offers. The [list of methods](https://www.okanbulut.com/packsmith/articles/methods.html)
shows them.

Three lists are for a psychometrician to review:

- `data-raw/review.csv`: packages outside CRAN's official Psychometrics list, and
  whether each was included. Exclusions are in `inst/extdata/exclude.csv`.
- `inst/extdata/methods.csv`: the methods, their areas and their synonyms.
- `inst/extdata/relations.csv`: how the methods relate. Reviewed on 2026-12-29.
