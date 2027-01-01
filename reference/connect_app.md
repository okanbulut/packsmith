# Use packsmith inside Claude Code or Codex

In these apps you ask for a package in the chat, and the app's own AI
plans it, writes the code and writes the checks. packsmith leads the
build, runs the checks and gives the labels, as
[`make_package()`](https://www.okanbulut.com/packsmith/reference/make_package.md)
does. It makes no AI calls itself, so you need no key. The work counts
towards the usage limits of your plan with the app.

## Usage

``` r
connect_app(app = c("claude", "codex"))

packsmith_server(helper = FALSE)
```

## Arguments

- app:

  Which app to connect: `"claude"` for Claude Code, or `"codex"` for
  Codex.

- helper:

  Whether the app has packsmith's helper for the checks. The lines from
  `connect_app()` set this.

## Value

Nothing. `connect_app()` prints the lines to paste.

## Details

`connect_app()` shows what to paste, once, to connect packsmith to the
app. It changes nothing itself. The app then starts `packsmith_server()`
whenever it needs it. You never call that function yourself.

You decide about the plan, and about installing packages and running
code that does more than calculate. Claude Code shows you each request
for the last two itself. For Codex, the lines from `connect_app()` ask
it to do the same.

How far to trust the checks: in Claude Code, a separate helper writes
them. It has only two of packsmith's tools and cannot open files, so it
does not see the code. Codex cannot limit a helper in this way, so the
author of the checks may have seen the code, and the report says so.
packsmith cannot see who answers its questions.

## Examples

``` r
connect_app("codex")
#> ! Build the knowledge base first, once: `packsmith::kb_build()`
#> Paste these lines at the end of the file ~/.codex/config.toml:
#> 
#> [mcp_servers.packsmith]
#> command = "/opt/R/4.6.2/lib/R/bin/Rscript"
#> args = ["--no-init-file", "-e", "packsmith::packsmith_server()"]
#> startup_timeout_sec = 60
#> 
#> [mcp_servers.packsmith.tools.get_consent]
#> approval_mode = "prompt"
#> 
#> Then start Codex again, and ask for a package.
```
