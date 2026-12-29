# packsmith inside Claude Code and Codex

Approved and built on 29 December 2026. What was built differently is under "Changes while building".

## Why

packsmith needs an API key, which is paid for separately. Many researchers already pay for Claude or ChatGPT and use Claude Code or Codex. They should be able to use packsmith there without a key.

## Goals

- "Make me a package that ..." in Claude Code or Codex gives the same kind of package as `make_package()`, with the same checks and labels.
- packsmith makes no AI calls of its own and needs no key. The work counts towards the person's usual plan limits.
- Setting it up takes one command, once R and packsmith are installed.
- `make_package()` in R keeps working as it does now.

## Not in the first version

- Checking a package that the AI wrote on its own (see "Later").
- Changing an existing package. `change_package()` still needs a key.
- Use without R, or in a browser.

## What would make this a failure

- A label that promises more than was checked.
- The AI says yes to a plan, an installation or risky code in the person's place.
- A second copy of packsmith's rules that slowly drifts away from the first.

## Three ways to build it

| | How | For | Against |
|---|---|---|---|
| **A. packsmith leads** (recommended) | packsmith runs its usual build. Each question that now goes to the API goes to Claude Code or Codex instead | Same steps, rules and checks as today. Little new code | The AI follows our steps and cannot use its own way of working |
| B. The AI leads | The AI writes the package as it likes, and packsmith checks the result | Suits these apps, and works for any package | Much more to build, and less control over what was checked |
| C. packsmith starts Claude Code itself | R runs `claude -p` in the background | Stays in R | Anthropic asks people who build products to use API keys instead |

B is a natural second step. It needs what A builds, so nothing is lost by starting with A.

## What a trial showed

On 29 December, `make_package()` ran with a stand-in that passed each question to an AI assistant through files. packsmith itself was not changed.

- The request was coefficient alpha with a bootstrap interval. The result was `matched`, and right on all 4 cases with known answers. On new data with missing answers it gave the same numbers as psych.
- It took 6 questions and no API call. Together they had about 66,000 characters, and the answers 9,000.
- The question for the checks did not contain the code. The question for the known answers did not contain the answers.
- An R program built with the mcptools package starts in 4 seconds, and a search takes 1 to 3 seconds. A long task can run in the background while the AI asks for its result.
- Text that R prints gets into the connection. That has to be prevented.

One easy request is not proof. No repair was needed, and one assistant answered everything, so the trial says nothing about independent checks. Neither Claude Code nor Codex was connected.

## What the person sees

1. They ask for a package in their own words.
2. The AI shows packsmith's plan and asks: build, change or cancel?
3. The AI answers packsmith's questions. This takes a few minutes.
4. They get the same report as in R: a label for each function, what was not confirmed, and how to try, keep or drop the package.

## The parts

**Tools for the AI.** There are few of them, each with one purpose:

| Tool | What it does |
|---|---|
| `find_functions` | Searches the knowledge base |
| `start_package` | Starts a build from the person's words |
| `next_step` | Gives the next question, the progress, or the final report |
| `answer` | Hands in an answer. If it cannot be used, packsmith says why, as it does today |
| `get_consent` | Records the person's yes to installing packages or running risky code, and shows exactly what for |
| `keep_or_drop` | Keeps or deletes the draft |

**The build** runs in an R process of its own, which waits for each answer. If nobody answers for an hour, it stops.

**The helper for the checks.** In Claude Code, a separate helper answers the questions about checks and known answers. It gets only packsmith's tools, so it cannot open the code. The main AI sees that such a question is waiting, but not what it says.

**Setting it up.** For Claude Code, a plugin in packsmith's repository brings the connection and the helper together. For Codex, packsmith prints the command to paste.

## How far the checks can be trusted

| | R with an API key | Claude Code | Codex |
|---|---|---|---|
| Checks are written in a separate conversation | always | by the helper | if Codex follows the instruction |
| Their author cannot open the code | yes | yes, if the helper is used | no |
| packsmith alone runs the checks and gives the label | yes | yes | yes |
| Checks are tested with wrong numbers | yes | yes | yes |
| Known answers are left out of the questions | yes | yes | yes |

Some limits cannot be removed:

- packsmith cannot see who answers a question. An AI that ignores the instructions could write both the code and its checks.
- The known answers are part of the installed package and public on GitHub. An AI with access to files could look them up.
- An AI could answer for the person. Claude Code and Codex can ask before they use a tool, so `get_consent` is a tool of its own. People can turn that question off.

So the label stays the same, but the report names the app that was used. For Codex it adds: "The author of the checks may have seen the code."

## Technical limits

- Codex stops a tool after 60 seconds and expects the program to start within 10. `next_step` answers within 45 seconds, if only with "still working". The printed command allows more time to start.
- Claude Code moves results of more than 50,000 characters or 25,000 tokens to a file. The largest question in the trial had 26,000 characters. Longer ones are given in parts.
- Codex shortens long results too. Its limit depends on the model and has to be tested.
- mcptools is only needed for this, so packsmith suggests it and does not require it.

## How we will know that it works

Automatic tests, without an AI:

- a build through the connection gives the same files and labels as one in R with the same answers;
- an unusable answer is sent back with the reason;
- text printed by R never reaches the connection;
- every tool answers in time, also while checks are running;
- a question about checks never contains the package's code;
- nothing is installed and no risky code runs without a recorded yes;
- a build that is left alone stops, and does not look finished.

By hand, before it is announced: two packages in Claude Code and two in Codex, on somebody's own plan.

## Place in the comparison

This version is the group "a frontier AI that runs R, with packsmith's content". The comparison with a plain AI follows once it works. If it shows no gain there, B is not worth building.

## Changes while building

- **packsmith has a connection of its own, without mcptools.** Claude Code can be told to ask the person before every use of one tool, whatever they have allowed (`anthropic/requiresUserInteraction`). This is what `get_consent` needs, and mcptools cannot pass it on. The connection has about 60 lines, and there is one package less to install.
- **`get_consent` takes the text of the request, word for word.** So the person sees in Claude Code's own question exactly what they allow. A yes in any other way is refused.
- **A tool more, `check_question`,** shows the questions about checks. `next_step` only says that one is waiting.
- **The yes to a plan goes through `answer`.** Claude Code asks for `get_consent` every time, which would be too much for a plan that the person has just approved.
- **Codex needs lines in its settings file, not a command,** because only there can the limits and the question before `get_consent` be set. `connect_app()` prints them.
- **Questions are divided after 24,000 characters.** Codex keeps about 10,000 tokens of a result by default.

## Later

- `check_package()`: independent checks and a label for a package that the AI wrote itself (B).
- Changing a package in the same way.
- Claude Desktop and the ChatGPT desktop app, which can connect to such programs too.

## Already possible for ChatGPT plans

The CRAN package ellmercodex signs in with a ChatGPT plan and gives a chat that packsmith should accept: `make_package("...", chat = ellmercodex::chat_codex())`. It is not made by OpenAI, and nobody has tested it with packsmith. The website should mention it only after a test.
