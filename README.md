# packsmith <img src="man/figures/logo.png" align="right" height="139" alt="packsmith logo">

Describe the analysis you need in plain language and get a tested R package,
built on what psychometric packages on CRAN already do. Keep it if it is useful,
drop it if not.

> This is an early version. The website is <https://www.okanbulut.com/packsmith/>.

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

Every check that could be written must pass for `matched` or `recovered`. If one could
not be written, the label says `(not all of it could be checked)`. The checks are
written from the plan by a separate AI conversation that never sees the code. If
one fails, it is reworked once without showing what the code returned, because
the check itself can contain a slip. Its author sees only what the existing functions
returned. It may not be made less strict. A check that
crashes before comparing anything may be mended further. packsmith also runs each
check on deliberately wrong numbers: if it still passes, it is reworked or does not
count. Corrections are shown
before and after, and noted beside the label, as in `matched (a check was
corrected)`. The author of the code can never change a check, and the code may
not call the function it is compared with. (The first design had no
rework. Live tests showed that the checks themselves are sometimes wrong.)

The labels describe tests on small examples. They do not replace your judgement
about whether the method suits your data.

## Thirty typical requests

How often does it work? Thirty requests that a psychometrician might make, each
built once with OpenAI's default model in ellmer and nobody stepping in. Afterwards
the main numbers of every package were recalculated separately, on other data, in
base R or with packages such as mirt and lavaan.

| Label | Packages | Numbers were right |
|---|---|---|
| `matched` or `recovered` | 19 | 18 |
| `failed` | 10 | 7 |
| No package: packsmith stopped | 1 | |

A package took 2.2 minutes (1 to 8.4) and $0.06 (at most $0.12). Installing
packages that were missing came on top: usually seconds, but up to 19 minutes on
Linux, where they are compiled.

What this shows:

- **A confirming label was right 18 times out of 19.** The exception, for
  differential item functioning, returned only missing values, and its check looked
  at nothing but the sample size. packsmith now tests its own checks: one that would
  not notice wrong numbers no longer counts.
- **`failed` was a false alarm 7 times out of 10.** The check was wrong, not the
  package. Of the other three, one stopped with an error, one defined its statistic
  differently, and one was right except for an unusual setting.
- **Requests 19 to 30 are the fairest test.** The first 18 had been used before to
  find faults in packsmith. Of the 12 new ones, 6 got a confirming label (5 rightly),
  5 were false alarms and 1 stopped. The numbers were right in 10 of the 12.

Most of these problems came from packsmith itself, and were fixed afterwards. The 12
requests with a problem were then repeated: the numbers were right in all 12, with a
confirming label for 10, `unverified` for one and `failed` for one. That
shows that the fixes work. It is not a new success rate, because these requests are
the ones the fixes were made for, and some needed more than one round of fixes.

Keep in mind that thirty requests are few, that they were chosen for this test, and
that the recalculations were written by an AI model too (Claude), not by
a psychometrician. **`matched` does not judge the method either.** An early version
of a Rasch package matched another package that made the same questionable
assumption. The plan states each method's assumptions: read them before you say yes.

Every result, package and recalculation is in
[`data-raw/thirty`](https://github.com/okanbulut/packsmith/tree/main/data-raw/thirty).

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
| CRAN packages indexed | 26,204 |
| Psychometric packages read in full | 587 |
| Help topics | 20,058 (15,100 document functions) |
| Psychometric methods | 119 in 17 areas |
| Links between functions and methods | about 11,400 |
| File size | 120 MB |
| Time to build | under 2 minutes |

Measured on 2026-12-26. On 22 test questions with known good answers, a right
answer was in the top 10 for 21. `data-raw/search-check.R` repeats this.

Two lists are meant to be reviewed by a psychometrician:

- `data-raw/review.csv`: packages outside CRAN's official Psychometrics list, and
  whether each was included. Exclusions are in `inst/extdata/exclude.csv`.
- `inst/extdata/methods.csv`: the methods, their areas and their synonyms.
