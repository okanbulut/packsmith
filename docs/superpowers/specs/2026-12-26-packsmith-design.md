# packsmith: R packages on demand, backed by a psychometric knowledge base

`packsmith` is a working name. It is free on CRAN today and has no archived predecessor there.

## Why

Researchers lose time hunting through CRAN for the right function, or joining several packages by hand. With packsmith they describe what they need, get a working R package a few minutes later, keep it if it is useful and drop it if not.

## Goals

- A large, searchable psychometric knowledge base that anyone can use at any time.
- `make_package("...")` goes from a plain-language description to an installed, documented, tested package.
- Every number a new package produces is checked against something, or labelled as unchecked.

## Non-goals for the first release

- Training a language model.
- A website, or use without R (see "Later").
- Function-level detail outside psychometrics.
- Making generated packages ready for CRAN submission.

## What would make this a failure

- A package that runs but gives wrong results without saying so.
- Reusing a function that does not exist.
- Building something that an existing package already does well.
- Code running on someone's computer that they had no chance to see.

## Approaches

| Approach | For | Against |
|---|---|---|
| Train or fine-tune a model on CRAN | Self-contained | Expensive, out of date as CRAN changes, cannot show where an answer came from |
| **Existing model + knowledge graph (chosen)** | Refreshable, traceable, works with any AI provider | Needs a good knowledge base |
| Existing model alone | Quickest to build | Invents functions; misses less-known packages |

Delivery for R users first, as an R package, was agreed on 2026-12-26, as was psychometrics as the first field.

## What was measured (2026-12-26)

- CRAN lists about 26,200 packages, with about 123,000 dependency links.
- The official Psychometrics task view has 242 packages. All 242 have a readable help page in the same format, holding 9,534 help topics; 7,623 describe arguments and 6,788 have examples. Downloading them took 6 seconds.
- The task view is not enough. It omits `careless`, for example. A title search finds 311 further candidates, some of them false hits such as engineering reliability.
- For a small example package, writing the documentation and running R's full package check took about 10 seconds. Most of the build time will therefore be the AI writing code. That part has not been timed.

## The knowledge base

One SQLite file. It holds:

- **Packages:** all of CRAN, with title, description, licence, version and link. Those in the psychometric set are marked.
- **Functions:** every help topic in the psychometric set, with title, description, usage, arguments, return value, examples and link.
- **Methods:** a curated list of psychometric methods (for example "Rasch model", "Mantel-Haenszel DIF", "coefficient omega"), each with an area and synonyms. Areas follow the task view's headings, plus DIF, equating, adaptive testing, cognitive diagnosis, reliability and careless responding.
- **Links:** package depends on package; package contains function; function implements method. Two functions that implement the same method are alternatives, which is how packsmith finds something to check new code against.

Rules:

- The psychometric set is the task view, plus title and description matches, minus a hand-reviewed exclusion list.
- Methods are linked to functions by matching synonyms in the help text. The matched phrase is stored, so an expert can see and correct why a link exists.
- Searching needs no AI key and no internet once the file is present.
- Package licence and link are always stored with the content.

## Making a package

1. **Look.** Search the knowledge base for the description. If one existing package already does the whole job, say so and stop, unless the user wants to continue.
2. **Plan.** Show the package name, each function, what is reused, what is new, how each function treats missing responses, and how each new statistic will be checked. The user says yes, change or cancel.
3. **Build.** Write the code, help pages and tests, then run R's package check. Repair up to 3 times.
4. **Check the numbers.** Checks are written from the plan by a separate AI conversation that never sees the code. The author of the code can never change the checks. If a check fails, it is reworked once by another conversation that sees neither the code nor its result, because the check itself may contain a slip. Such corrections are always reported. (Changed during building; see the README.)
5. **Report.** Each function gets one label:
   - `matched`: agrees with an existing package
   - `recovered`: recovers known values from simulated data
   - `unverified`: runs, but nothing confirms the numbers
   - `failed`: a check did not pass
6. **Keep or drop.** Drafts live in their own library. Keeping installs the package normally and adds it to the user's own knowledge base, so later builds can reuse it.

## Safety

- Every reused `package::function` must exist in the knowledge base, or the plan is rejected.
- New code is scanned before it first runs. Anything that deletes files, runs system commands, uses the internet or evaluates text as code is shown to the user first.
- Code runs in a separate R process with a time limit and without the user's AI keys. This limits accidents. It is not a security sandbox, and the documentation says so.
- `drop_package()` deletes only folders that packsmith created.

## Calls made without asking

- **AI access:** through the `ellmer` package, so each user picks a provider or a free local model and pays for their own use. Searching is free for everyone.
- **Distribution:** the knowledge base is a downloadable file, not bundled in the package, because it will exceed what CRAN accepts and will be refreshed more often.
- **Licence:** MIT for packsmith. Generated packages default to MIT, or to GPL-3 when they reuse a GPL package.
- **Author details:** generated packages use a placeholder until the user sets their own.

## Later, as separate projects

1. **Any AI assistant.** Offer the same knowledge base as a connector, so people can use it from Claude, ChatGPT or others without R. This covers the "use my AI model" idea without training one.
2. **A website** for people who do not use R.
3. **More fields,** one at a time.
4. **A shared library** of kept packages that people choose to publish.
