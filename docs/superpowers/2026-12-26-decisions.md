# Decisions made while building packsmith

Each line gives the decision, the reason, and what it costs if it is wrong.

- Pre-flight: T7->T8 evidence labels stored in .packsmith marker written by T6. marker is JSON (name,title,status,evidence,created) — T6 says only 'marker file', T8 needs status/evidence/created — low cost if wrong
- Task 1: author left as 'packsmith authors' placeholder — the user's name was never given to me directly — they fill it in (set on 2026-12-27)
- Task 2: functions gets an extra column 'callable' (names a page documents that appear as calls in its usage) — help topics are not the same as functions (one page can cover several, or a dataset), and kb_has must answer for functions — small schema addition
- Task 2: broad phrases (factor analysis, SEM, latent class...) count only in a title; 'factor model' dropped, it is mostly finance — keeps false hits low; borderline ones listed in data-raw/review.csv — some relevant packages may be left out until reviewed
- Task 4: added kb_fill(con, packages, functions, methods) shared by kb_build and tests; popularity (number of CRAN packages depending on it) added to ranking as a small tie-break — spec's graph makes it free — may favour well-known packages slightly
- Task 5: a reused function outside the psychometric set (e.g. ggplot2, stats) is accepted only if that package is installed and exports it — the spec's own example uses ggplot2, whose functions the knowledge base does not list; still proven to exist — a plan needing an uninstalled non-psychometric package is sent back
- Task 5: without a chat or option, the provider is picked from whichever AI key is set, and announced — friendlier than an error — user may be surprised which provider is used, hence the message
- Task 6: plans carry help text and licences of the functions they name (plan$help, plan$packages) — write_package/write_checks take no knowledge base connection in the plan's interface but need both — plan objects a little larger
- Task 6: check_installed returns missing packages and stops itself ("Update ...") when an installed package lacks the function — brief asks for both a return value and a stop — none
- Task 6: scan also flags pipe, shell.exec, socketConnection, install.packages, file.rename, dyn.load, quit, setwd and web addresses in strings — spec says anything that deletes files, runs commands, uses the internet or evaluates text; the plan's list was shorter — a few more prompts for harmless code
- Task 7: run_checks scans the code itself through an `approve` callback before running anything, so repaired code is scanned too — spec: scanned before it first runs — none
- Task 7: repair_package also takes the plan: repair_package(path, plan, results, chat, max = 3) — needed to hold repaired code to the plan — interface differs from the plan document
- Task 7: every function also gets a separate missing-data test, required from the AI — Review Focus 1 — slightly longer builds
- Task 7: child processes also lose variables ending in _TOKEN, _SECRET, _PASSWORD, _PAT, _ACCESS_KEY — same reason as API keys — code needing them would fail
- Task 7: spec says repairs never change the checks; a live run showed the check itself can be wrong (the AI miscounted a run of 2 as 1) and no repair can fix that. Now a failing check is reworked ONCE by a separate conversation that sees the plan and the check but not the code or the value it returned; it may not drop expectations, and every correction is recorded and reported. The code's author still never touches the checks — if wrong, a sound check could be loosened, which the report would show
- Task 7: code must actually call every planned reuse; repairs send back only changed functions; unchanged code ends the repairs — live run showed the reuse silently dropped and time wasted — none
- Task 9: a build that stops halfway is marked 'unfinished', and unfinished packages can be dropped but not tried or kept — installing runs code, and unfinished ones may hold code the user refused — must be rebuilt
- Task 9: packages with leftover errors need force = TRUE to keep, like failed checks — same risk — none
- Task 9: temporary AI service errors are retried up to 3 times, and a reply that stays unusable gets one last try in a clean conversation — both stopped live builds — a build that cannot succeed takes a little longer to say so
- Task 9: the AI may not add a seed argument or fix quantities that are normally estimated, and must state a method's assumptions in the plan — live builds did both; the Rasch build fixed the ability SD at 1 and shrank difficulties when the SD was larger — none
- Task 9: more than five live builds were run, because early ones stopped on missing comparison packages and on faults in packsmith — each costs about 5 to 9 cents — about 1.20 dollars in total
- Task 9: a function's own example is run once in a child process to see what it returns, and that is added to the help the AI reads — the help page of SNSequate::lin.eq describes its result wrongly, which gave a false 'failed' label — a build takes a few seconds longer
- Task 9: code may call companion functions of a package in the plan, and checks may use them to prepare data but never as the answer — the equating build could not be written without equate::freqtab — reuse is a little looser than the plan's wording
- Task 9: packsmith questions stop with an error outside an interactive session — they looped forever — none
- Task 9: a check that crashes in its own code may be mended up to three times, and its author is told the error; one that disagrees still gets a single blind rework — live builds were falsely labelled failed by crashing checks — an error message could hint at the shape of the package's result
- Final: tolerances may not be raised when a check is reworked, even for simulation noise — it is the easiest way to pass wrong code — more false 'failed' labels
- Final: a yes to risky code ends when any of the package's code or checks change — strictest reading of "shown before it runs" — more questions during repairs
- Final: the five live builds were run again after the fixes — the README must describe the version delivered — about 30 cents
- Final: methods list and exclusions not judged by the reviewer — they need the user's expertise — a method or package may be missing or wrongly included
- Final: GPL-3 is used whenever a reused package is GPL — the spec sets it — wrong for the few GPL-2-only or AGPL packages, so check before publishing
- Final: quality of live AI replies not judged — covered by the five live builds and separate recalculations — five is a small sample
- Final: deliberately hostile code can get around the checks — the spec says this is not a sandbox, and the README says so — harm if someone runs untrusted requests
- Final: existing CRAN packages' own examples run after the plan is approved — they are packages the person already installed — none
- Final: kb_build(path) replaces the file it is given — the person chooses the path — a wrong path loses that file
- Final: function names differing only in capitals are not handled — unlikely — one file would replace the other on Windows or macOS
- Final: a comparison function that itself uses the reused one is not detected — the data does not show it — a match could be less independent than it looks (detected since 28 December, see the last section)
- Final: placeholder author in generated packages — set options(packsmith.author) — must be changed before publishing

## Smaller problems left for later

- two builds of the same package name at the same moment could write over each other
- one damaged .packsmith file stops my_packages() and the other commands
- if the AI asks a question and also gives search phrases, the question is dropped
- a comparison function written with "()" costs one extra AI reply
- a key saved as GEMINI_API_KEY is not recognised, only GOOGLE_API_KEY
- kb_alternatives() (finding similar functions through the knowledge graph) is not used by the planner yet

## Fixed after the final review

- code in help comments ran unscanned — test-guard "code hidden in help comments is found", test-check "risky code in an example does not run" RED→GREEN
- saved keys reaching generated code — test-check "saved settings reach generated code without keys and passwords" RED→GREEN; confirmed by reading callr, no end-to-end trial with a key in .Renviron (the reviewer's trial was blocked by a permission check)
- dropping a kept package without asking — test-library "a kept package is recognised however its folder is written" RED→GREEN; not run on Windows
- approval covering later code — test-make "a yes covers only the code that was shown" RED→GREEN
- unflagged file writing and deleting — test-guard "ways of overwriting or creating files are flagged" RED→GREEN
- matching a function against itself — test-write "code that calls the function it is compared with is refused" RED→GREEN
- one confirmed number labelling the whole function — test-check "every planned check must pass for a label", "what nothing can confirm is named beside the label" RED→GREEN
- loosened checks — test-check "reworking cannot loosen a check...", "a check that disagreed gets no second chance by crashing", "a corrected check is shown before and after" RED→GREEN
- gaps in check validation — test-check "a check that could hide a failure is sent back" RED→GREEN
- unreported calls to missing functions — test-check "a function that does not exist is an error..." RED→GREEN
- repairs leaving a package worse — test-check "a repair never leaves the package worse than it was" RED→GREEN
- "update it and try again" — test-write "an updated package is recognised without restarting R" RED→GREEN
- partial downloads replacing a good knowledge base — test-cran "missing help pages are tried again..." RED→GREEN, suite 417/417

## Fixed after testing on Windows and Mac (2026-12-27)

- a settings file that names another startup file (R_PROFILE_USER) replaced the one callr gives a child session, on any system: errors were lost and the person's own .Rprofile was loaded — test-check "settings that name another startup file do not reach a child session" RED→GREEN
- tests compared and pasted temporary paths in a form that differs on Windows and Mac — tests only, no change to packsmith

## Named and suggested packages, other AI models (2026-12-27)

- a package named in a request had no priority: in 2 of 3 plans that named mirt it was not used — test-bring "a package named in the request is offered even if the search ranks it low", "a plan that ignores a named package is sent back" RED→GREEN; the same two requests planned again with a real AI now use mirt
- a named package may be left out only with a reason, which the plan shows. A package that cannot be found or read is reported and does not stop the plan
- the AI may suggest up to 3 packages from anywhere on CRAN. Their help pages are read when first needed and stored, but stay out of the general search, so that searches for psychometric methods give the same results as before (search-check: 21 of 22 and 0.67 before and after)
- Ollama's default space for a conversation (4,096 tokens) is too small for a plan (about 13,000), and ellmer's limit of 5 minutes per reply is too short without a graphics card: both seen in a real trial. packsmith now explains the first and allows an hour for models on the same computer — test-ai RED→GREEN
- ellmer::chat_openai_compatible() without `credentials` sends the OpenAI key to the other service (seen with a stand-in server): the guide warns about it
- real trials through Ollama 0.40.26 on 4 processor cores, "Item analysis with psych and mirt": Qwen 2.5 3B (19 minutes) and 7B (21 minutes) each used up three attempts without a usable plan. The connection, structured replies and the longer limit worked. Larger models could not be tried there

## Changing a package, suggestions from all titles (2026-12-27)

- change_package(): the AI returns only functions that are new or different, with their checks, and packsmith merges them with the stored plan. So what the change does not touch cannot drift: its code and checks stay word for word — test-change "a new function is added, and nothing else is rewritten"
- the work is done in a copy, so a change that is cancelled or stops half way leaves the package as it was — test-change
- every earlier version is kept in the folder `earlier`, and undo_change() goes back one version. A kept package stays installed until its new version is kept. Dropping a package drops its earlier versions too, after a question
- the plan is now stored with the package. Packages from before cannot be changed, and the message gives the original request
- suggestions: the titles and descriptions of the 25,617 packages outside the psychometric set are searched, and the AI chooses up to 3 from the matches. How many packages rely on one counts a little. Among 20 topics with a well-known answer, that raised the number with one in the first 8 from 13 to 20 (the weight was chosen on the same 20 topics)
- this adds one short AI call to each plan, and replaces what the AI suggested before it saw the matches
- keep_package() now stops if the folder cannot be moved
- some functions have a help page but can only be called by their own package, such as irtQ::ctt_item(). The knowledge base is made from help pages, so a plan could rely on one, and the build then stopped with the advice to update the package (seen in a real build). Now an installed package has the last word on what it offers, and if a package installed for a plan does not offer a planned function, packsmith plans again without it — test-write "planned functions that an installed package does not offer are found", test-make "a function that a new package does not offer leads to another plan" RED→GREEN
- a package that could not be installed ended the build (seen with examly, whose own needs include system libraries). Now packsmith plans again without it, and leaves it out of plans until R restarts — test-make "a package that cannot be installed leads to another plan" RED→GREEN
- real trials of change_package() with OpenAI's default model: two packages, two changes each (a plot, a choice between two models, one more statistic, a new function). All four ended with every function `matched` or `recovered`, in 1.9 to 3.1 minutes. Functions that the plan did not name stayed identical, and undo_change() brought back the version before
- a check that looked into a drawing with trace() crashed in its own code and gave a false `failed`. Now a function that plots also returns what it shows, and checks may only test returned values — test-check "a check that could hide a failure is sent back" RED→GREEN

## Weak spots found with typical requests (2026-12-27)

30 typical requests were written down before any was tried (`data-raw/requests.csv`). A first round ran numbers 1 to 18: 10 packages with every function `matched` or `recovered`, 4 labelled `failed`, 4 stopped. The causes were in packsmith, not in the statistics, and led to these changes:

- a check that the AI cannot write in three tries no longer ends the build. It is left out, counts as `none`, and the label says that not all could be checked — test-check "a check that cannot be written is left out of the evidence", test-make "a check that cannot be written does not stop the build" RED→GREEN
- a function to compare with must be able to start from the data (rule for plans only)
- one slow check made all checks count as not run, and the code was then repaired in vain. When time runs out, the unfinished checks now run one by one, and the slow one goes back to its author — test-check "one slow check does not take the others with it" RED→GREEN
- a check may not call functions that do not exist. The code was already held to that — test-check "a check that could hide a failure is sent back" RED→GREEN
- a repair called a helper that it never defined. That is now noticed before the code runs — test-write "a helper that is called but not defined is noticed" RED→GREEN; no false alarm in 34 packages built so far
- a check that read a column its reference does not have compared the package with nothing and gave a false `failed`. An empty expected value now counts as a slip in the check, and the author of a failed check is shown what the reference functions returned, never what the package returned — test-check "a check that misreads its reference is told what the reference returned" RED→GREEN; the package in question changed from `failed` to `matched`
- plans often chose packages that no other package uses. The AI now sees how many packages rely on each one, and is asked to prefer well-used ones — test-plan "the AI is told how many packages rely on each one" RED→GREEN

## Final round of the 30 requests, and what it led to (2026-12-27)

All 30 requests ran from scratch with commit ac9d1e1. The main numbers of every package were then calculated again, separately, in base R or with a well-known package. The results are in `data-raw/thirty/results.csv`. This found one false `matched`: a package for DIF that returned only missing values. The check could not make the planned comparison and tested only the sample size. Changes since that round:

- packsmith now tests its own checks. A check that passes runs again with the function's numbers changed. If it still passes, it confirms nothing: its author may mend it, and otherwise it does not count — test-check "a check that would not notice wrong numbers is found out", "a check that looks at the numbers is not suspected" RED→GREEN, "a check that stays blind does not count" (seen to fail without the code it protects). Of the 15 packages that had passed so far, only the one above is flagged
- limit: a check counts if it notices that all numbers are wrong. It is not yet known which of several returned numbers it covers
- if the function to compare with cannot confirm the numbers, the author of the check says so and uses known answers. The label is then `recovered`, not `matched` — test-check "a check may use known answers if the other function cannot confirm them" RED→GREEN
- the author of the code sees what the existing functions in it returned, and the warnings, when a check failed — test-check "the author of the code sees what the functions it calls returned" RED→GREEN
- a reference function that stopped with an error was reported to the author of the check as returning nothing — test-check "a function that stops is not reported as returning nothing" RED→GREEN
- the author of a check sees the names and types of what the package returned, never the values — test-check "a check that would not notice wrong numbers is found out"
- instructions: allow for rounding (0.002) when comparing with another function; compare a quantity based on estimates with the formula at those estimates; never turn an error of an existing function into missing values
- one request installed 36 packages in 19 minutes, only to compare with one function. A package that only serves as a comparison may now bring in at most 10 others, unless the request names it; otherwise packsmith plans again without it. The question before an installation says how many packages come along — test-make "a package that is only compared with may not bring in many others", "the number of packages that come along is counted", "the question before an installation says how many packages come along" RED→GREEN
- two checks failed only because the tolerance of `expect_equal()` is relative, and their author meant an absolute one. The instructions now explain it
- one request stopped because the code did its job without a function that the plan wanted to reuse. The AI is still asked twice more to reuse it, but in the end such code is accepted, its label is given by the checks as always, and the plan no longer claims the reuse. It is still refused if the person named that package — test-make "code that does without a planned function is accepted in the end" RED→GREEN, test-write "code that drops a planned reuse is sent back, and refused if the package was named" (changed with the rule)
- a check often calls the function it compares with inside a small function of its own (`vapply(..., function(i) ...)`). R assigns that function to the tested package, so an error in it was taken for the package's own and kept from the author of the check, who then could not mend it. Such functions are now traced to the check; the package's own errors stay hidden — test-check "a small function written in a check belongs to the check, not to the package" RED→GREEN, and confirmed with the real case (request 14)
- when an existing function returned a large result, only its first 30 parts (20 before the code is written) were shown to the authors of code and checks. `catR::simulateRespondents()` returns 34, and the table with the answers is the 32nd, so its columns could only be guessed. Every part is now named, with less detail the more parts there are — test-observe "every part of a large result is named, also the columns of its tables" RED→GREEN
- the repeat of request 30 gave a package that checked its input and then stopped with "Please provide the documentation": the plan reused a function whose input is made by others that were not explained. Instructions only: do the whole job, and do without a function whose help does not show how to use it
- the AI was asked for "the complete code of the functions you change", and often mended only a small helper below a planned function. packsmith knew only planned functions and dropped such a reply without a word, so a correct repair was lost and the label stayed `failed`. The helper now takes the place of the old one in its file — test-check "a repair may consist of a helper on its own" RED→GREEN, and confirmed with the real case (request 14: `failed` → `matched` after one repair)
- result of the round (30 requests, one build each, commit ac9d1e1): 19 confirming labels, 18 of them right; 10 `failed`, 7 of them false alarms; 1 stopped. Requests 19 to 30, never tried before: 6 confirming (5 right), 5 false alarms, 1 stopped. The 12 with a problem were repeated on 5e5643b; 14, 17 and 30 needed further fixes and were repeated on 05d12a7 (14, 17) and bc63fc5 (30), and 14 was mended with 7f09b7e without a new build. Last labels: 10 confirming, 22 `failed` (plain against robust fit indices), 23 `unverified` (its check would pass with other eigenvalues, though the number of factors was tested). All 12 recalculated. The other 18 were not built again, so no rate is claimed for the improved version
- cost of the item: 0.99 dollars for the first round, 1.78 for the final one, about 1.15 for repeats and replays, 3.9 in total

## Ten requests by the author, and what they led to (2026-12-27)

The author wrote ten requests, stored word for word as numbers 31 to 40 of `data-raw/requests.csv` before the first build (5c66201). Each was built once: 6 with confirming labels, all 6 right; 2 `failed`, both rightly; 2 stopped. Results, packages and recalculations are in `data-raw/ten`. Changes since:

- a plan that built on nothing and compared with nothing stopped with "non-character argument" (38, 39) — test-make "a package may be written without building on any other" RED→GREEN
- a check whose own error came to light only after a repair of the code could no longer be mended (31). Now it goes back to its author at once — test-check "a check whose own error shows only after a repair is mended then" RED→GREEN
- a good check was taken for a blind one because the p value was exactly 0, which looked like a count (31) — test-check "a number that happens to be whole is still a number" RED→GREEN
- the same for a number of factors, next to eigenvalues that the check did not look at. Now a whole number counts as a result unless it repeats what was put in: sizes, row numbers or copies. Of the 12 packages built that day, only this check is judged differently — test-check "a count that was calculated is a result, the size of the data is not" RED→GREEN. The label in the results is the one from the build (`unverified`)
- withr moved from the suggested to the required packages. testthat needs it anyway
- a function made for exactly the job comes before a general one, even if few others use its package (instructions only). The rule to prefer well-used packages had kept eirm out of a plan that needed it (40)
- plans name the exact model with its formula, give examples for arguments that are lists or formulas, and check the very thing that was asked for (instructions only). Without that, the author of the checks could not simulate data and said so
- an author of code who could not follow the plan wrote the reason in a comment. packsmith asked for the same twice more and then stopped without passing on the reason. Now it plans again once, with the reason, and if that fails too the person hears it — test-make "an author who says that the plan cannot work is heard" RED→GREEN
- a check ended in a deliberate `fail()`, so it could never pass. Such a check goes back to its author — test-check "a check that fails on purpose is sent back" RED→GREEN. This came after the last build, so no build has shown its effect
- 31, 38, 39 and 40 were repeated. 38 and 39 are `recovered` and right. 31: the one-factor model is right; the number of factors is what psych::fa.parallel() gives, too many in 6 of 9 further data sets with binary items and one trait, where Horn's rule on principal components gives 1 every time. The label does not judge the method
- 40 was repeated five times: `unverified`, stopped, `unverified` (it agreed with a recalculation by the same method, a logistic mixed model on pairs of neighbouring categories), stopped, `failed` (by the deliberate `fail()`). It remains unsolved. After five rounds the instructions were left alone, because more rules for one request would not show that packsmith works better in general
- cost: 0.82 dollars for the ten, 0.66 for the repeats, 1.5 in total. About 1 had been announced

## Test cases for ten common methods (28 December 2026)

`data-raw/cases` holds a first draft of test cases with known answers. The author answered the 14 open questions; `README.md` there lists the answers under each method. What the answers changed:

- alpha with missing answers uses every pair of answers, as psych does. The author said only that people should not be left out by default; pairs were my reading of that, and the author confirmed it. ltm::cronbach.alpha(na.rm = TRUE) takes the variance of the total from complete cases only, so it counts as a mistake here
- the share of people in the upper and lower groups has no default. A package has to ask
- size of DIF by the limits of Jodoin and Gierl
- "marginal reliability" in the answer to question 9 was read as marginal estimation of the Rasch model. The author confirmed it
- categories that nobody chose are renumbered, with a warning. A case can now ask for a warning, and the right numbers without it are a mistake
- pairs of neighbouring categories in a logistic mixed model are an approximation that has to be named. It has a case of its own

### packsmith uses the cases

The author agreed to build the cases into packsmith and to 20 test builds for at most 3 dollars. New behaviour is in `R/known.R`, tests in `test-known.R`, all RED→GREEN.

- the AI that reads the request picks the methods; methods that the request mentions by name are added. The definitions go to everyone who plans, writes or checks the package
- a separate conversation writes only the lines that get the numbers from the package. It sees the plan and what each case gives and asks for, but not the answer. packsmith writes the rest of the test file and does the comparing, so no AI can change a number or a tolerance
- it may say that a case does not fit the package. The person sees the reason
- a wrong answer makes the function `failed`, whatever its other checks say. A right one is worth `recovered`. How many were right stands beside the label
- the lines go through the same tests as other checks: wrong numbers on purpose must be noticed, and a mistake in the lines can be mended once, without showing the answer
- a package that is too slow for a case is not wrong. The case does not count then
- tried on eight packages from earlier builds before any new one: five right, one rightly wrong (it dropped everyone with a missing answer), one with too many factors. The trial showed that the first case for item analysis was unfair: 27% of ten people can be rounded two ways, and some packages do not allow groups of 50%. It now has twenty people and groups of 30%
- every case went through packsmith's own test file: 61 right calculations pass, 62 mistakes fail

### 20 test builds, with and without the cases

Requests, rules, results and packages are in `data-raw/known`. Cost: 1.84 dollars of the 3 agreed.

- numbers right in 9 of 10 packages with the cases and 9 of 10 without; the author's choices followed in 9 of 10 and 5 of 10. The gain that can be seen came from the definitions: no finished package with the cases was wrong, except one that also fails its other checks. The logs do not say whether a known answer led to a repair on the way (46-with and 48-with had two each)
- 50-with is rightly `failed`: its formula, built with `call()`, lacks parentheses around the random term, and lme4 then drops every predictor without a word. The AI did not see this in three attempts to repair it
- fault found on the way: lines that call the package's function as `package::function()` were refused. So the known answers of 41-with and 42-with were not tested. Fixed in 5c55335
- the author of the lines was also told to explain the definitions to the user, and wrote needless output. Only plan and code get that advice now (`follow.md`)
- one note under coefficient alpha contained the answer of a case ("psych gives 0.676"). The AI that writes the code would have seen it. Reworded, and a test looks for this in all methods. It did not matter for the test builds: 41-with was right on new data too
- `known.md` asked for about 50 repetitions in slow methods, now 20. 46-with took 18 minutes, mostly in checks that ran into the time limit
- a function that fails a known answer by an error was called "wrong on a test case". Now "failed a test case"
- 50-without has right numbers but is `failed`, because brms compiles its model for every check and one check ran out of time. A false alarm, and 26 minutes long

### First builds with Gemini (28 December 2026)

Two builds with Gemini 3.8 Flash, for at most 2 dollars, before colleagues test with it.

- request 43 (item analysis): `recovered`, both known answers right, 7.3 minutes, $0.26. The numbers agree with a new calculation on new data
- request 45 (logistic regression DIF): the numbers agree with a new calculation, but the build was stopped after 19 minutes. One of Gemini's own checks expected an effect of at least 0.035 where its example gives 0.0333. Asked to repair correct code, Gemini did not finish a reply within five minutes, three times
- cause: Gemini sometimes thinks for tens of thousands of tokens. The reply was cut off by ellmer's limit of five minutes and repeated from the start, up to 12 times, each time paid for and without a word to the person
- now one reply may take 15 minutes (first 10, see below), and one that is not finished, or cut off for its length, is asked for only once more. Then packsmith stops and says what to do. Tested with fakes and, through ellmer, with a stand-in for Google's service on this computer. 
- cost of the second build: 11 cents counted, plus up to 75 cents for the replies that were cut off, which packsmith cannot see

Two more builds with the fix, for at most 2 dollars. Cost: 1.34, no reply was cut off.

- request 45 again: numbers right, both known answers right, but `failed`. 24.5 minutes, $0.67
- request 48 (two-parameter logistic model): all numbers right, also with 10% missing answers. `fit_2pl()` `recovered`, `plot_icc()` `matched`, `score_persons()` `failed`. 18.6 minutes, $0.67
- both `failed` are false alarms. The check for 45 wants eight fair items to have p >= 0.05 all at once: chance prevents that in 34% of samples. The check for 48 wants a correlation of 0.90 with the true ability: a right method stays below that in 88% of samples from a similar test
- about two thirds of the output for request 45 went into reworking and repairing after the unfair check
- replies took up to 567 seconds, for 42,000 tokens. At that speed the longest reply that Gemini allows (65,536 tokens) needs almost 15 minutes, so the limit is now 15

Then the rule "a right method must pass in nearly every sample" went into `rules.md` (plan) and `checks.md` (checks), and requests 45 and 48 were built again with Gemini and OpenAI, for at most 2 dollars. Cost: 1.08 counted, plus at most 0.82 for three replies that broke off.

- 45 OpenAI: `matched`, 4.6 minutes, $0.10. 48 OpenAI: all three `recovered`, 5.0 minutes, $0.13. 48 Gemini: one `matched`, two `recovered`, 10.4 minutes, $0.33. All numbers agree with a new calculation, for 48 also with 10% missing answers. No false alarm. Each check with simulated data passes with 20 of 20 other seeds
- in both builds of 48 the first code had a real mistake (coefficients read in the wrong order, or not found). The checks caught it and the repair was right
- the same test on the packages from before the rule: the unfair checks passed with 0 of 20 (45) and 0 of 7 (48) other seeds
- 45 Gemini: the rule did not help. The first code was right. The plan demanded a change in R squared of at least 0.035 for an item whose true value is 0.031, so right code passes the two checks with 9 and 5 of 20 seeds. The repair then changed the right formula for R squared into a wrong one, which both known answers noticed
- the next reply broke off three times, before the limit of 15 minutes, and httr2 repeated it without a word. Stopped after 35 minutes. Now a reply that breaks off after more than a tenth of the limit is also asked for only once more
- four builds of the requests that the rule was made for give no success rate
- ideas, both without an AI: repeat a failed check with other seeds before the code is repaired, and blame the check if right and wrong depend on the seed; throw away a repair that breaks a known answer that was right before. Both are built, see below

### Two safeguards (28 December 2026)

- `is_chancy()`: a check that failed on a comparison is repeated with all seeds shifted, up to 20 times or 30 seconds. One pass is enough to say that chance decides it. Cases with a known answer, code that stops, and checks without random data are not repeated
- such a check goes back to its author once, with the instruction to make the data clearer and keep the limits. A wider limit is refused as before. A reworked check that passes is repeated too and may fail once in twenty, so another seed does not help
- a check that chance still decides counts neither for nor against the code. The label is then `unverified`, or `recovered` if a known answer is right, never `matched`. It causes no repair
- chance could also hide code that is slightly wrong. Then the label is `unverified` instead of `failed`, which still promises nothing
- `repair_package()`: a repair that breaks a known answer that was right is undone at once, and the author of the code is told. Before, code bent to a mistaken check could be kept, because the number of problems was the same
- on the stored packages: the false alarms of 45 (after the rule) and 48 (before it) are gone, that of 45 before the rule stays (passes with 0 of 20 seeds). The first code of both builds of 48 was really wrong and stays `failed`
- eight planted mistakes (parameters 5 to 70% too large, difficulties shifted by 0.1, scores by 0.3, too narrow a prior): the AI's own checks found three, the known answers the other five. (First noted as two and six, because the missing-data tests had been left out.) A correlation does not notice a shift or a wrong scale. This led to the next section

### Checks that would miss small mistakes (28 December 2026)

- `misses_small()` runs once at the end of a build, for confirmed functions only. One result after the other is multiplied by 1.1 and by 0.9. If no check that counts notices one of the two, the label names the result. It changes no label, asks no AI and causes no rework
- first try: all results at once. Only 3 of 65 stored functions stood out, because one strict comparison hides everything else. One after the other finds gaps in 8 of 64
- both directions, because a limit on one side misses mistakes on the other
- not named: what repeats an argument or the size of the data, values that were put in and come back in another shape, zeros, and the parts of a fitted model
- without the known answers, it names the results that held four of the five planted mistakes that the AI's checks had missed. The fifth was 5%
- time: at most half the time limit (a minute) for a package, 6 seconds at the median. 3 of 48 packages needed more on a computer with nothing else to do. packsmith then says that not every result was tried
- limits: a shift, a mistake below 10%, words and yes/no results

### The knowledge graph: right links, calls between functions, full dependencies (28 December 2026)

- 4,230 of 11,408 links between functions and methods (37%) were wrong. In the pattern for the words of a synonym, `[ -‐]` means "every character from space to ‐", so any text could stand between them: "D stud" matched "data from a real study". Now 7,178 links
- which function is called by which package comes from the source code of the 4,057 CRAN packages that need a psychometric one. NAMESPACE files alone would miss almost two thirds (sample of 80 packages: 83 calls there, 150 more only in the code). No code is run. It takes about 40 minutes and 3 GB, so the result ships with packsmith (`function-use.csv.gz`, 100 KB) and has to be renewed now and then with `data-raw/function-use.R`
- two kinds of links: `uses` (package -> function, 8,147) for the ranking, and `calls` (function -> function, 6,081, also through functions of the same package) for independence. For `calls`, only real calls count. With names that are merely mentioned there were 18% more, some by chance
- a comparison is refused as circular if the function to compare with calls the reused one, or the other way round, and both belong to the same method. Without that condition, a shared tool such as `lavaan::cfa` would rule out useful comparisons. On the 65 comparisons in stored plans it refuses none, so it costs nothing there, and has not yet shown that it helps
- dependencies: needed to run and needed to compile are kept apart, with the version asked for, the version of R and separate programs. Of the 587 psychometric packages, half bring 20 or more others, 195 more than 50, and 20 need a program such as JAGS, Java or Python
- the AI sees this for every candidate, and the plan shows what has to be installed before the person says yes. Packages that need a newer R are left out
- 36 new test questions, written before the ranking was changed and not used to choose weights. The weights were chosen with the 22 old ones

| | 22 old questions: top 10, first, mean reciprocal rank | 36 new questions |
|---|---|---|
| before | 21, 12, 0.67 | 29, 13, 0.48 |
| links corrected | 20, 13, 0.69 | 27, 12, 0.46 |
| and calls between functions in the ranking | 21, 14, 0.76 | 29, 16, 0.55 |

- so the right answer comes higher, but no more questions are answered. Some wrong links had helped by accident: "linear equating" is no longer found, because the help page of `equate::equate` does not use these words. Relations between methods (linear equating is a kind of test equating) could solve that
- 29 December 2026: they do not, a trial showed. The cause was missing names: help pages say "the linear method of equating". With four names added ("linear method of equating", "mean method of equating", and both with "test equating"), `SNSequate::lin.eq` and `SNSequate::mea.eq` are linked to linear equating, no other link changes, and "linear equating" is found at rank 5 (22 old questions: 22, 14, 0.77; the 36 new ones unchanged). The help page of `equate::equate` says "observed score linking and equating". That is a name for all equating, so it was added to test equating, not to linear equating: `equate::equate` moves from rank 27 to 2 for "test equating" and from 14 to 1 for "observed score equating", and stays at 19 for "linear equating" (scores on the test questions unchanged)

### Unrelated functions near the top of a search (29 December 2026)

"linear equating" found `MASS::glm.nb` and `MASS::lda` first. Two causes:

1. Popularity was added to the score whatever the fit: `MASS::glm.nb` matched one word (0.43 of 1) and got 1.25 for its users. Now popularity counts in proportion to the fit, with weights twice as large (users 0.1, calls 0.4). Other forms tried on the 22 old questions: no popularity (17 found, 9 first), popularity times the words only, times the squared fit, and a limit on popularity. None was better.
2. The index keeps the stems of words, so "equating" found "equation" and "discrimination" found "discriminant". For eight stems with several meanings (`same_stem` in `R/kb-search.R`, picked by hand from the 110 most frequent of the 282 stems that hold several different words) a word found only through the wrong meaning no longer counts.

| | 22 old questions: top 10, first, mean reciprocal rank | 36 new questions | clearly unrelated in the top 5 of the new questions |
|---|---|---|---|
| before | 22, 14, 0.77 | 29, 16, 0.55 | 43 of 180 |
| popularity in proportion to the fit | 21, 17, 0.84 | 31, 18, 0.62 | 23 of 180 |
| and stems with several meanings | 21, 17, 0.85 | 31, 18, 0.62 | 22 of 180 |

- "Unrelated" is a judgement: the results of the first two rows were judged mixed together, without knowing where each came from. The one new result of the third row was judged afterwards
- the old question that is lost is "two parameter logistic model". `mirt::mirt` was at rank 10 only because it is popular. Now `exametrika::TwoPLM` and `psychotools::nplmodel` are among the first three. Both are right, but not in the list of good answers, which was left as it is
- of 76 functions used in the stored builds, 50 instead of 52 are in the top 40 for the request (41 instead of 42 in the top 12). `lme4::VarCorr` and `lavaan::model.syntax` fall out: helpers that share few words with the request
- still wrong: "average variance extracted and discriminant validity" (finds discriminant analysis, the same word) and "content validity ratio" (finds cross-validation)
- a knowledge base from before is corrected when it is opened (16 seconds, once), without the internet. Versions of R and programs come only with a new `kb_build()`

### Relations between methods (29 December 2026)

A draft of 73 statements was reviewed by the author of packsmith, who is a psychometrician. Decided: principal components and factor analysis stay apart, IRT linking is a kind of equating (and a step in vertical scaling), alpha, omega, agreement between raters and the intraclass correlation go under a new entry "reliability", PLS is an alternative to structural equation models, bifactor models are linked to confirmatory factor analysis only, a search for DIF also names measurement invariance and the other way round.

- 135 links in `inst/extdata/relations.csv`: 57 kinds, 45 steps or tools, 17 with the same numbers in a special case, 5 with nearly the same, 11 alternatives. Of the 22 with (nearly) the same numbers, 21 were confirmed by calculation and the testlet model by its formula
- whoever plans a package now sees which methods agree in which special case, with functions to compare with, and which only answer the same question. In the words of the 50 test requests this happens for 27. Kinds and steps are stored but not shown: the AI knows them
- functions to compare with are those that fit the name of a method best, one of each package. The most called ones were a poor choice: `psych::smc` for alpha, `GDINA::extract` for the G-DINA model
- a comparison is also refused as circular if the two functions belong to related methods and one calls the other. In the stored plans this refuses none of 65 comparisons
- "reliability" matches 424 help topics. The search scores do not change
- the relations are not used to rank a search: in a trial with the draft they answered one more of 58 questions
- tested with OpenAI on requests 4, 9, 11, 13, 29 and 44, each planned once with and once without the relations (the block of text and its rule), judged without knowing which was which: no benefit shown. No plan used a relation. Of the 12 plans, 11 had an independent function to compare with. For split-half reliability only the plan with relations had one, but it did not come from a relation, and one plan each cannot tell this from chance
- little can be expected: 16 methods have functions in fewer than 3 packages, and only linear and kernel equating among them have a method to compare with. The relations stay, because they did no visible harm and searches use them too
- an older knowledge base gets the relations and all new names when it is opened (6 seconds, once, from the version of 28 December)

### The third try had lost the request (29 December 2026)

Found while testing the relations. If two plans in a row cannot be used, `ask_until_usable()` clears the conversation and repeats the instructions. Those in `plan.md` did not hold the request, which was only in the earlier question on what to search for. So the AI had to guess from the list of functions what was wanted. Now `plan.md` holds the request. `change_package()` was not affected, because `change.md` always held the change.

- in the first 12 test plans the test setup had left out the request in the same way, so they were not used. All 24 plans cost about $0.35

### packsmith inside Claude Code and Codex (29 December 2026)

The design and what changed while building are in `specs/2026-12-29-mcp-design.md`. Tested without an AI: Claude Code and Codex both connect, and Codex lists all seven tools. The answers of a real build from before (coefficient alpha with a bootstrap interval) were handed in again over the connection, with the same result.

- a build that nobody answers must stop even where packsmith carries on after an error (a check that cannot be written makes a function `unverified`, not the build fail). So the stop is a condition of its own that such places do not catch
- a new helper does not know what an earlier one was asked. A follow-up question about checks repeats the conversation, others do not
- R is started without the person's `.Rprofile`. One that prints would disturb the connection, and one of a project with renv would hide packsmith. Options set there do not apply in an app
- apps may start R without a language setting (R then uses "C"). The server chooses UTF-8 itself, or names with accents would be damaged
- an app that is killed leaves the build waiting for up to an hour, or until its folder is gone
- the first real build in Claude Code worked: alpha with a bootstrap interval, `matched`, right on all 4 known answers, 6 minutes. Claude Code showed the plan and the report word for word, waited for the yes to the plan and to keeping the package, and by its own account gave the checks to the helper with only the number of the build. It tried its code out in R before handing it in, which an AI behind an API key cannot do
- the first real build in Codex worked too: the same request, `matched`, right on all 4 known answers, 2.1 minutes. It waited for the yes to the plan and to keeping the package, and the report said that the author of the checks may have seen the code
- the two plans checked the interval differently, under the same label. Claude Code planned to compare its limits with `ltm::cronbach.alpha()`, and planned a test of the coverage. Codex planned only its own second calculation with the same random draws. This led to the next section
- not tested: a request to install packages or run risky code with a real AI, and a check that has to be reworked

### Evidence for each main result (29 December 2026)

`matched` said only that one planned check compares with an existing function. In the first Codex build that check covered alpha, but not the interval. The AI had seen `ltm::cronbach.alpha(..., CI = FALSE, ...)`, and nothing asked it to use it.

- a plan names the main results of each function, and which of them each check confirms. The report, the plan and `my_packages()` say what confirms each one. The four labels stay as they were, so the numbers on the Tests page still hold
- a result that is compared with nothing is sent back to the AI, with up to four functions that a search for the result and the title of the package finds. A reason is accepted only if it names an existing function, unless the search finds none
- this never stops a build. After three tries the plan is used as it is, and the person sees which result has no comparison
- the author of the checks can say that a function does not give one of the results. That result then counts as confirmed by the AI's own work
- the remark about known answers says what they are about, as in "for alpha"
- not certain: the AI decides what the main results are, and says itself what a check compares. packsmith does not verify either. The test with results that are 10% off still names places where no check notices
- tested without an AI: the recorded answers of the alpha build, first with a plan like the one from Codex. packsmith objected and named `ltm::cronbach.alpha()` first. With that comparison added, the build ended as `matched` for all three results
- the same request in Codex again, by the author: this time the plan compared the interval as well, with the bootstrap limits of `psych::alpha()`. The report named what confirmed alpha and the interval, 1.9 minutes instead of 2.1. In a check here, `psych` (with `n.iter`), `ltm` and a calculation of our own gave the same limits within 0.003. A test like the one in that plan notices limits that are 10% off, and failed when the upper limit was 0.05 too high
- not known: whether Codex planned this at once, or only after packsmith sent the plan back. One build does not show how often a real AI finds the right function

### Three changes after twelve test builds (1 January 2027)

Three requests were built four times each, on a Claude plan: with packsmith, by Claude alone in a chat, by Claude Code without packsmith, and by Claude Code with packsmith's definitions. All twelve packages gave the right numbers, on complete data and on data with missing answers. packsmith took 4.8 minutes for a build, the others one to two. So these requests were too easy to tell the four apart. They are not in this repository, because an AI could look them up. Reading the logs led to three changes.

- **The helper is told that its checks are handed in.** After the last answer, packsmith said only that there was no question about checks. The helper passed that on, and the main AI thought that nothing had been checked — test-app "the helper is told that its checks were handed in"
- **Another function is tried if the planned one does not give a result.** In one build the author of the checks found, from the example on the help page, that the planned function follows another formula for one of three results. packsmith went straight to known answers, although its own search had four other functions. Now it offers the author of the checks up to four, with their help and what they return — test-check "another existing function is tried if the planned one does not give a result"
  - this only adds checks. Those with known answers stay. If the new comparison finds other numbers, the function is `failed`, as with any other check. If it does not get to compare anything, because it stops with an error of its own, takes too long or is decided by chance, it is removed (unless the package itself stopped in it), and the label is what it would have been without it — test-check "an added comparison counts only if it compared something"
  - a function is offered only if it does not rest on one that the package uses. If its package is not installed, it must not bring in more than ten others or a separate program, and the person is asked first. A no costs only the comparison
  - a function that returns a *different* number is not replaced. That stays a failed check, or packsmith would look around until something agrees
  - not tested with a real AI
- **The search knows which authors a help page cites.** Many methods go by the name of their author, and the help page often names them only under "Details" or "References", which packsmith did not read. 6,163 of 20,058 help pages cite somebody
  - only surnames are kept, with a weight of 4, chosen from 0 to 5 with 11 questions that name an author (`authors_a` in `data-raw/search-check.R`, which leaves out three that are about the requests above). Mean reciprocal rank from 0.61 to 0.73
  - on 15 other questions of this kind, not used for the choice: 0.68 to 0.75. All were in the first ten before and after
  - on the 58 general questions nothing left the first ten. One went from first to second
  - a knowledge base from before is updated when it is opened, but has no names until `kb_build()` runs again
