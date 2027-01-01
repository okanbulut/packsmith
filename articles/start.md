# Get started

## Install packsmith and build the knowledge base

``` r

install.packages("remotes")
remotes::install_github("okanbulut/packsmith")

library(packsmith)
kb_build()
```

[`kb_build()`](https://www.okanbulut.com/packsmith/reference/kb_build.md)
downloads the CRAN index and the help pages of 587 psychometric
packages. It takes two to five minutes and 120 MB of disk space, and it
needs no AI key. Run it again whenever you want newer packages.

## Search it

Searching is free and works offline.

``` r

kb_search("differential item functioning")$id
```

    "CDM::gdina.dif"  "mirt::DTF"  "sirt::dif.logistic.regression"  "mirt::DRF"  ...

Each result also has a title, the methods it covers, its licence, the
number of other CRAN packages that call it, and a link to its help page.

## Choose an AI model

Making packages needs an AI model. packsmith uses a provider whose key
is already set in R, such as `OPENAI_API_KEY`. To choose one yourself:

``` r

options(packsmith.chat = "openai")   # or "anthropic", "google_gemini", ...
```

Put this line in your `.Rprofile` to keep the choice.

### A model on your own computer

Models that run through [Ollama](https://ollama.com) are free, and
nothing you write leaves your computer. Give Ollama more room than it
uses by default, because a plan does not fit into 4,096 tokens: set
`OLLAMA_CONTEXT_LENGTH` to 32768 and start Ollama again. Then name a
model that you have downloaded:

``` r

options(packsmith.chat = "ollama/<model>")
```

Use a large model, and a computer with a good graphics card. In our
trials two small models (Qwen 2.5 with 3 and 7 billion parameters) could
not write a usable plan: they invented functions and names, and
packsmith refused them. Without a graphics card, each reply also took 2
to 10 minutes. We do not know yet which local model is good enough.
Complete builds have been tried only with OpenAI’s default model so far.

### Another service that works like OpenAI’s

Many services and servers accept requests in OpenAI’s format, such as
vLLM, LM Studio, or a server at your university. Give the address, the
model and the key:

``` r

options(packsmith.chat = ellmer::chat_openai_compatible(
  base_url = "https://api.example.org/v1",
  model = "name-of-the-model",
  credentials = function() Sys.getenv("MY_SERVICE_KEY")
))
```

**Always give `credentials`.** Without them, ellmer sends your OpenAI
key to that address if you have one. The model must support structured
output (JSON schema). ellmer also has ready-made functions for many
services, such as
[`ellmer::chat_openrouter()`](https://ellmer.tidyverse.org/reference/chat_openrouter.html),
`chat_azure_openai()` and `chat_groq()`, which can be used in the same
way.

### What is sent

Your request, the plan, the generated code and its test results go to
that provider, with help pages and the names of relevant packages you
have installed. packsmith never asks for your data, so leave it out of
your request.

## Put your name on what you make

Packages you make have a placeholder author until you set yours. Add
this to your `.Rprofile` so that it is always there:

``` r

options(packsmith.author = person("Your", "Name", email = "you@example.org"))
```

## Make a package

``` r

make_package("Linear equating of two test forms for an equivalent-groups design,
              with bootstrap standard errors and a conversion table")
```

It helps to say:

- the method and the design, as you would in a methods section;
- what the result should contain, such as standard errors or a plot;
- the functions you want, if you have them in mind: “with `item_stats()`
  for difficulty, `reliability()` for alpha and `test_report()` that
  calls both”. Each one is written, checked and labelled separately;
- the packages you want it to build on or compare with, such as “with
  psych and mirt”. packsmith always considers them, and says why if it
  leaves one out;
- “from scratch”, if you do not want it to build on existing packages.

packsmith may also suggest packages you did not name. It searches the
titles and descriptions of everything on CRAN, and prefers packages that
many others rely on. It reads their help pages when it needs them, and
asks before it installs anything.

You see the plan first. **Read the assumptions it states.** The checks
can confirm that numbers are right for a model, not that the model suits
your data.

If the code would delete or write files, run system commands or use the
internet, you see that code and are asked before it runs.

## Try it, then keep it or drop it

``` r

try_package("FormLinkEG")
keep_package("FormLinkEG")
drop_package("FormLinkEG")
my_packages()
```

A package you keep is installed like any other, and later requests can
build on it. If a check failed,
[`keep_package()`](https://www.okanbulut.com/packsmith/reference/try_package.md)
stops unless you add `force = TRUE`.

## Change it

``` r

change_package("FormLinkEG", "Add a plot of the equating function with its
                              confidence band")
```

packsmith plans the change and shows what is new, what changes and what
stays. After your yes it writes only what the change touches: other
functions keep their code word for word, including edits you made
yourself. Then every check runs again, also those of the functions that
stay the same.

``` r

undo_change("FormLinkEG")
```

The version before a change is always kept, and
[`undo_change()`](https://www.okanbulut.com/packsmith/reference/change_package.md)
brings it back. If you had already kept the package, the installed
version stays in use until you use
[`keep_package()`](https://www.okanbulut.com/packsmith/reference/try_package.md)
on the new one.

Packages made before packsmith had
[`change_package()`](https://www.okanbulut.com/packsmith/reference/change_package.md)
have to be made again first. The message then shows the request you
used.
