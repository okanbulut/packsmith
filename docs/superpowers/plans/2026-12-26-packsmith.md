# packsmith Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** An R package that searches a psychometric knowledge base and turns a plain-language description into a tested R package.

**Architecture:** A SQLite knowledge base is built from CRAN's own index and help pages. A planner and a builder call an AI model through `ellmer`, but only the knowledge base decides whether a reused function exists. Generated code is built and checked in a separate R process, and results are labelled by the evidence behind them.

**Tech Stack:** R, SQLite with FTS5 (DBI, RSQLite), xml2, ellmer, callr, roxygen2, rcmdcheck, testthat 3e, cli, jsonlite.

**Spec:** `docs/superpowers/specs/2026-12-26-packsmith-design.md`

## Global Constraints

- R >= 4.3. `ellmer` >= 0.5.0 (`chat$chat_structured(..., type =)`).
- Imports are limited to: DBI, RSQLite, xml2, ellmer, callr, roxygen2, rcmdcheck, testthat, cli, jsonlite, plus base packages.
- Tests make no internet or AI calls. AI is replaced by `fake_chat(replies)`; help pages by small hand-written fixtures in CRAN's format.
- CRAN is read only from `https://cloud.r-project.org`, at most 6 requests at a time.
- At most 3 repairs. Child processes time out after 120 seconds and never receive a variable whose name ends in `_API_KEY`.
- Evidence labels are exactly `matched`, `recovered`, `unverified`, `failed`.
- User files go under `tools::R_user_dir("packsmith", ...)`. Tests redirect it to a temporary folder.
- Every task ends with `Rscript -e 'testthat::test_local()'` passing, then a commit. Task 1 starts with `git init`.

## Review Focus

1. Response data with missing values: every planned function states how it treats them, and the checks include a case with `NA` (Tasks 5 and 7).
2. No AI key, or no internet: searching still works, and building stops with a message naming what to set (Tasks 4 and 9).
3. A vague or non-psychometric request: the planner asks one question instead of guessing (Task 5).
4. The installed version of a reused package lacks the function: the build stops and names the package to update (Task 6).
5. The proposed name is taken on CRAN or already kept: a different name is required, and nothing is overwritten (Tasks 5 and 8).

---

### Task 1: Package skeleton and knowledge base store

**Files:** Create `DESCRIPTION`, `NAMESPACE`, `LICENSE`, `R/kb-store.R`, `tests/testthat/helper.R`, `tests/testthat/test-kb-store.R`

**Interfaces, produces:**
- `kb_create(path) -> DBIConnection`
- `kb_open(path = kb_path()) -> DBIConnection`
- `kb_add(con, table, rows)`: inserts, or replaces on the same key
- Tables: `packages(name, version, title, description, license, url, psychometric, source)`; `functions(id, package, name, title, description, usage, arguments, value, examples, url)` with `id = "pkg::topic"`; `methods(name, area, synonyms)`; `edges(from_id, type, to_id, evidence)`; `meta(key, value)`; FTS5 table `search(id, name, title, body)`
- Edge types: `depends`, `contains`, `implements`

- [ ] Write failing tests: all six tables exist after `kb_create()`; adding a package twice leaves one row with the newer version; `kb_open("missing.sqlite")` errors with "No knowledge base found".
- [ ] Implement, run, commit.

### Task 2: Read CRAN

**Files:** Create `R/cran.R`, `inst/extdata/exclude.csv` (`package,reason`), `tests/testthat/fixtures/toyrasch.html`, `tests/testthat/test-cran.R`

**Interfaces, produces:**
- `read_cran_packages(rds) -> data.frame` in the `packages` layout, plus a `depends` list column without base packages
- `read_help_page(html, package) -> data.frame` in the `functions` layout; `arguments` is a JSON object of name to description
- `select_psychometric(packages, task_view, exclude) -> character`
- `fetch_all(urls, max_active = 6) -> list`, with failures returned as `NULL` and reported by name

Topics are `h2` elements with an `id`; their sections are the following `h3` elements up to the next `h2`.

- [ ] Write failing tests:

```r
f <- read_help_page(test_path("fixtures/toyrasch.html"), "toyrasch")
expect_equal(f$id, c("toyrasch::fit_rasch", "toyrasch::toy_data"))
expect_equal(jsonlite::fromJSON(f$arguments[1])$x, "a matrix of 0/1 responses")
expect_true(is.na(f$usage[2]))

p <- data.frame(name = c("careless", "relsys", "mirt"),
  title = c("Indices of Careless Responding", "System Reliability", "Multidimensional IRT"),
  description = "")
expect_setequal(select_psychometric(p, task_view = "mirt", exclude = "relsys"), c("careless", "mirt"))
```

- [ ] Implement, run, commit.
- [ ] Run against live CRAN and write the borderline matches to `data-raw/review.csv` for expert review. Fill `exclude.csv` with the clear false hits, such as engineering reliability.

### Task 3: Psychometric methods

**Files:** Create `inst/extdata/methods.csv`, `R/methods.R`, `tests/testthat/test-methods.R`

**Interfaces, produces:** `read_methods() -> data.frame(name, area, synonyms)` with synonyms separated by `|`; `tag_methods(functions, methods) -> data.frame(from_id, type = "implements", to_id, evidence)`

The file starts with at least 60 methods covering every area in the spec. Matching ignores case and respects word boundaries, so "CAT" does not match "category". Acronyms match only in capitals.

- [ ] Write failing tests: a function titled "Mantel-Haenszel test for DIF" links to `mantel_haenszel_dif` with the matched phrase as evidence; "categorical data" does not link to `computerized_adaptive_testing`; every spec area has at least 3 methods; no synonym belongs to two methods.
- [ ] Implement, run, commit.

### Task 4: Build and search the knowledge base

**Files:** Create `R/kb-build.R`, `R/kb-search.R`, `tests/testthat/test-kb-search.R`

**Interfaces, produces:**
- `kb_build(path = kb_path()) -> path`, exported
- `kb_search(query, n = 10, con = kb_open()) -> data.frame(id, title, methods, license, url, score)`, exported
- `kb_has(ids, con) -> logical`
- `kb_alternatives(id, con) -> character`: functions sharing a method, from other packages

Ranking is `bm25` with weights name 5, title 3, body 1, plus a boost when the query matches a method's synonym.

- [ ] Write failing tests on a small in-memory base: "long string careless responding" ranks `careless::longstring` first; `kb_has(c("careless::longstring", "careless::nope"))` is `TRUE, FALSE`; punctuation such as `"DIF (2PL) - what's best?"` does not error; a search with no match returns zero rows; searching works with no AI key set.
- [ ] Implement, run, commit.
- [ ] Build the real knowledge base. Record its size, build time and row counts in `README.md`. Confirm that `kb_search("differential item functioning")` and four similar queries return sensible results.

### Task 5: Plan a package

**Files:** Create `R/plan.R`, `R/ai.R`, `inst/prompts/plan.md`, `tests/testthat/test-plan.R`

**Interfaces:**
- Consumes: `kb_search`, `kb_has`, `kb_alternatives`
- Produces: `plan_package(description, chat = NULL, con = kb_open()) -> packsmith_plan`, exported, with a `print` method that shows `Reusing:` (each function and what it is for), `Writing:` (each new function), `Missing data:` and `Checked by:`
- A plan is a list: `name`, `title`, `question` (or `NULL`), `existing` (an id, or `NULL`), `functions` (each with `name`, `purpose`, `arguments`, `returns`, `missing`, `uses`), `checks` (each with `fun`, `kind` in `match`, `recover`, `none`, `against`, `description`)
- `get_chat(chat)`: accepts an ellmer chat or a string such as `"openai"`; the default comes from `options(packsmith.chat =)`

- [ ] Write failing tests with `fake_chat()`: an unknown id in `uses` or `against` is sent back once, then errors naming it; a plan with an empty `missing` field is sent back; a taken CRAN name is sent back; a vague request returns a `question` and no functions; when `existing` is set, printing names that package first; a `match` check against a function the plan itself reuses is rejected as circular.
- [ ] Implement, run, commit.

### Task 6: Write the package

**Files:** Create `R/write.R`, `R/guard.R`, `inst/prompts/code.md`, `tests/testthat/test-write.R`, `tests/testthat/test-guard.R`

**Interfaces, produces:**
- `write_package(plan, chat, dir) -> path`: writes DESCRIPTION, R files with roxygen comments, and a `.packsmith` marker file
- `scan_code(files) -> data.frame(file, line, call, reason)`: based on parsed code, not text search
- `check_installed(plan) -> character`: missing packages, or packages lacking a planned function

Flagged calls: `system`, `system2`, `shell`, `unlink`, `file.remove`, `download.file`, `url`, `source`, `Sys.setenv`, `eval` combined with `parse`, and `::` calls into `processx`, `callr`, `httr`, `httr2` or `curl`.

- [ ] Write failing tests: `base::system("ls")` and `do.call("unlink", ...)` are flagged; the word "system" in a comment or string is not; DESCRIPTION lists exactly the packages used; the licence is GPL-3 when a reused package is GPL, otherwise MIT; a reused function absent from the installed package stops with "Update".
- [ ] Implement, run, commit.

### Task 7: Check, repair and label

**Files:** Create `R/check.R`, `inst/prompts/checks.md`, `inst/prompts/repair.md`, `tests/testthat/test-check.R`

**Interfaces, produces:**
- `write_checks(plan, chat, path)`: uses a fresh conversation that receives the plan only
- `run_checks(path) -> list(errors, warnings, results)`: `rcmdcheck` plus per-function results, through `callr`
- `repair_package(path, results, chat, max = 3)`
- `label_evidence(plan, results) -> named character`

- [ ] Write failing tests using a tiny real package on disk: a correct mean function checked against `base::mean` is `matched`; the same function with a deliberate error is `failed`, never `matched`; a function with check kind `none` is `unverified`; a skipped or empty check counts as `unverified`; checksums of the check files are unchanged after a repair; the checks conversation never contains the code; an endless loop stops at the time limit; the child process cannot see `OPENAI_API_KEY`.
- [ ] Implement, run, commit.

### Task 8: Keep, drop and list

**Files:** Create `R/library.R`, `tests/testthat/test-library.R`

**Interfaces, produces, all exported:** `try_package(name)` loads a draft; `keep_package(name)`; `drop_package(name)`; `my_packages() -> data.frame(name, title, status, evidence, created)`

- [ ] Write failing tests: keeping installs the package and makes `kb_search()` find it with source `kept`; dropping a kept package asks first and removes it from the knowledge base; names such as `"../x"` are refused; a folder without the `.packsmith` marker is never deleted; keeping a name that is already installed from elsewhere stops without overwriting; a package with a `failed` label needs `force = TRUE` to keep.
- [ ] Implement, run, commit.

### Task 9: One command, tested for real

**Files:** Create `R/make.R`, `tests/testthat/test-make.R`, `data-raw/benchmark.R`, `README.md`

**Interfaces, produces:** `make_package(description, chat = NULL, ask = interactive()) -> path`, exported

- [ ] Write failing tests with `fake_chat()`: a full run goes from description to a draft in `my_packages()`; answering "cancel" writes nothing; no AI key stops before any work, naming the variable to set; reused packages that are not installed are listed and installed only after a yes; flagged code is shown and does not run unless accepted; with `ask = FALSE`, flagged code always stops; after 3 failed repairs the draft is reported as failed, with the reason.
- [ ] Implement, run, commit.
- [ ] Run five live requests and record time, cost, repairs and labels in `README.md`, including any that fail:
  1. Flag careless respondents (mostly reuse)
  2. Mantel-Haenszel DIF from scratch, checked against an existing package
  3. Coefficient omega with a confidence interval
  4. Rasch model estimation from scratch, checked by simulation
  5. Linear equating for two test forms
- [ ] For each result, recompute the main statistic independently, outside packsmith, and confirm that its label is deserved.
