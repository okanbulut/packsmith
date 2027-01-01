# Help test packsmith

Thank you for trying packsmith. So far, only its makers have tested it
with a real AI model, and only on Linux. What is missing is **your
requests, in your words, on your computer**. Allow about an hour.

You need:

- R 4.3 or later on Windows, Mac or Linux;
- an API key from OpenAI, Anthropic (Claude) or Google (Gemini). A
  subscription to ChatGPT or Claude is not enough: a key is set up
  separately and paid by use. In our tests, a package usually cost
  \$0.05 to \$0.09, and at most \$0.19, with OpenAI’s default model.
  Gemini has hardly been tried and Claude not at all, so reports about
  them are especially useful.

## 1. Set it up

``` r

install.packages("remotes")
remotes::install_github("okanbulut/packsmith")

library(packsmith)
kb_build()    # once, takes a few minutes
```

Then save your key. This opens a settings file:

``` r

file.edit("~/.Renviron")
```

Add one line, save the file and restart R:

    OPENAI_API_KEY=your-key

For Claude the name is `ANTHROPIC_API_KEY`, for Gemini `GOOGLE_API_KEY`.
You can save more than one.

## 2. Make two or three packages

Ask for things you would really use. Please write the requests without
help, because how people ask is part of the test.

``` r

library(packsmith)
make_package("Describe what you need here")
```

- Choose at least one analysis that you can check, such as one you have
  already done in other software.
- packsmith shows a plan before it builds anything. Read it, and answer
  `yes`, `change` or `cancel`.
- With OpenAI, a package typically takes 2 to 4 minutes. The slowest so
  far took 30.
- Gemini takes longer and costs more: 7 to 25 minutes and \$0.26 to
  \$0.67 for the first four packages, at the prices of December 2026. A
  single reply can take 10 minutes. We stopped one more build after 35
  minutes, because its replies kept breaking off.

If you saved more than one key, say which model to use. The names are
`"openai"`, `"anthropic"` and `"google_gemini"`:

``` r

make_package("Describe what you need here", chat = "anthropic")
```

Trying the same request with two or three models is very useful. Please
report each one separately.

## 3. Check the numbers

``` r

try_package("itsname")
help(package = "itsname")
```

Run it on your own data or on made-up data, and compare the results with
software you trust. packsmith gives each function a
[label](https://www.okanbulut.com/packsmith/articles/checks.md), such as
`matched` or `failed`. Whether you agree with it is what we most want to
know.

## 4. Tell us how it went

[**Fill in the
form**](https://github.com/okanbulut/packsmith/issues/new?template=test-report.yml),
once for each request. Please do so too if you got stuck or gave up:
those reports help the most.

The form needs a free GitHub account, and what you write there is
public. You can also email Dr. Okan Bulut at
[bulut@ualberta.ca](mailto:bulut@ualberta.ca?subject=packsmith%20test).
Please include:

- your request, word for word;
- everything packsmith printed, from the request to the end;
- whether the numbers were right, and how you checked them;
- whether you would use the package, and what was confusing or missing;
- your computer (Windows, Mac or Linux) and the AI model.

## Good to know

- **What leaves your computer:** your request, the plan, the code and
  its test results go to the AI provider you chose. packsmith never asks
  for your data, so leave it out of your request. We see only what you
  send us.
- **What we do with it:** your request may become one of packsmith’s
  public test requests, without your name. If you email us and do not
  want that, just say so.
- **The code runs on your computer.** packsmith asks before it runs code
  that deletes or writes files, uses the internet or runs system
  commands. Say `no` if you are not sure. This is [not a complete
  protection](https://github.com/okanbulut/packsmith#safety), so do not
  test on a computer where that would be a problem.
- **Do not use the results in real work yet** without checking them
  yourself.

To remove everything afterwards, including the drafts you made:

``` r

remove.packages("packsmith")
unlink(tools::R_user_dir("packsmith", "data"), recursive = TRUE)
```

Packages you kept with
[`keep_package()`](https://www.okanbulut.com/packsmith/reference/try_package.md)
stay installed, and your key stays in `.Renviron` until you delete that
line.
