# packsmith

Describe the analysis you need in plain language and get a tested R package,
built on what psychometric packages on CRAN already do. Keep it if it is useful,
drop it if not.

> `packsmith` is a working name, and this is an early version.

## Start

```r
# In the folder that holds packsmith:
install.packages("packsmith", repos = NULL, type = "source")

library(packsmith)
kb_build()                                  # once; needs internet, no AI key
kb_search("differential item functioning")  # free and offline from here on
```

Making packages needs an AI model. Set a key such as `OPENAI_API_KEY`, or use a
free local model:

```r
options(packsmith.chat = "openai")          # or "anthropic", "ollama/llama3.2", ...

make_package("Flag careless survey respondents using long-string,
              Mahalanobis distance and response time, with a plot")
```

You see a plan first: what is reused, what is written, how missing data is
treated, and how the numbers will be checked. Then:

```r
try_package("...")    # use the draft without installing it
keep_package("...")   # install it, and let later packages build on it
drop_package("...")   # delete it
my_packages()         # everything you have made
```

## What the labels mean

| Label | Meaning |
|---|---|
| `matched` | Agrees with an independent, existing function |
| `recovered` | Finds the known answers in simulated or hand-worked data |
| `unverified` | Runs, but nothing confirms the numbers |
| `failed` | A check did not pass, so do not rely on it |

The checks are written from the plan by a separate AI conversation that never
sees the code. If one fails, it is reworked once without showing what the code
returned, because the check itself can contain a slip. Any correction is
reported. The author of the code can never change a check.

The labels describe tests on small examples. They do not replace your judgement
about whether the method suits your data.

## Safety

- A reused function must exist in the knowledge base or in an installed package.
- Code that deletes files, runs system commands, uses the internet or evaluates
  text as code is shown to you before it runs.
- Generated code is checked in a separate R process with a time limit and
  without your keys. This limits accidents. **It is not a security sandbox.**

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
