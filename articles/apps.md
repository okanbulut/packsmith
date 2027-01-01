# Use packsmith in Claude Code or Codex

With a Claude or ChatGPT plan that includes Claude Code or Codex, you
can use packsmith there without an API key. You ask for a package in the
chat. The app’s own AI plans it and writes the code and the checks.
packsmith leads the build, runs the checks and gives the labels. The
work counts towards the usage limits of your plan.

**This is new.** packsmith’s own tests cover it, and both apps connect
to it. So far, one package has been made and kept in each app. If
something goes wrong, please [tell
us](https://github.com/okanbulut/packsmith/issues).

## Set it up

First install packsmith and build its knowledge base in R, once:

``` r

install.packages("pak")
pak::pak("okanbulut/packsmith")
packsmith::kb_build()
```

Then let packsmith show you what to paste. The lines fit your computer:

``` r

packsmith::connect_app("claude")   # for Claude Code
packsmith::connect_app("codex")    # for Codex
```

- **Claude Code** needs one line in a terminal. It installs a small
  plugin. Claude Code must be version 2.1.275 or later.
- **Codex** needs a few lines at the end of the file
  `~/.codex/config.toml`.

After you update packsmith, start the app again.

## Ask for a package

Start the app and say what you need, for example:

> Use packsmith to make a package that calculates coefficient alpha with
> a bootstrap confidence interval.

1.  You see packsmith’s plan. Say yes, say what should change, or
    cancel.
2.  The app answers packsmith’s questions. This takes several minutes.
3.  You get the same report as in R, with a label for each function. Say
    whether to keep or drop the package. To try it first, use
    [`packsmith::try_package()`](https://www.okanbulut.com/packsmith/reference/try_package.md)
    in R.

The app asks before it uses packsmith’s tools. You can allow them for
good. Claude Code still shows you every request to install packages, or
to run code that does more than calculate. The lines for Codex ask it to
do the same.

## How far to trust the checks

The labels mean the same as in R, and [the same
rules](https://www.okanbulut.com/packsmith/articles/checks.md) apply.
The difference is who writes the checks:

|  | In R, with a key | Claude Code | Codex |
|----|----|----|----|
| Who writes the checks | a separate conversation | a separate helper | Codex, if possible in a separate agent |
| Can they open the code? | no | no, if Claude Code uses the helper | yes |

packsmith cannot see who answers its questions. An AI that ignores the
instructions could write both the code and its checks. The report names
the app, and for Codex it adds that the author of the checks may have
seen the code.

packsmith’s cases with known answers are on GitHub and in the installed
package. An AI that can open files could look them up. packsmith tells
it not to.

## Good to know

- To change a package that you have already made, you still need a key
  and
  [`change_package()`](https://www.okanbulut.com/packsmith/reference/change_package.md)
  in R.
- A build stops if nobody answers for an hour, or when you close the
  app. It then stays in
  [`my_packages()`](https://www.okanbulut.com/packsmith/reference/my_packages.md)
  as `unfinished`. Remove it with
  [`drop_package()`](https://www.okanbulut.com/packsmith/reference/try_package.md),
  and ask again.
- packsmith itself uses the internet only to read about packages on CRAN
  and to download them. Your request and the answers go to the company
  behind the app, as with everything that you write there.
