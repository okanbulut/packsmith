# Do the definitions and test cases help?

Requests 41 to 50 in `../requests.csv`, one for each of the ten methods in `../cases`.
Each is built twice with the same version of packsmith: once with the definitions and
test cases, and once without them (`Rscript data-raw/benchmark.R 41 openai without`).
One build each, so 20 in all. The requests and the rules below were stored before the
first build. An AI model (Claude) wrote both. It knew the test cases, so some requests
touch on what the definitions decide, such as missing answers in 41 and 43, or an option
that nobody chose in 49.

How each package is judged, on new data that is not in the test cases:

- **Numbers**: do the main numbers of the method agree with a separate calculation, or
  with the values that the data was simulated from? Complete data, and the package's own
  default settings unless it asks for a choice. Another accepted definition counts as
  right if the package says which one it uses.
- **Choices**: does it follow the author's answers where the request says nothing?

| Request | Choices that are checked |
|---|---|
| 41 | alpha uses all pairs of answers, and people with a missing answer still count |
| 42 | says which omega it reports |
| 43 | a missing answer is left out and not wrong; the size of the groups has to be chosen; says that the correlation is corrected |
| 44 | continuity correction; no purification |
| 45 | limits of Jodoin and Gierl for the size of DIF; no purification |
| 46 | principal components, or says which other variant it uses |
| 47 | marginal estimation |
| 48 | no constant 1.7 |
| 49 | an option that nobody chose is merged, with a warning |
| 50 | the full partial credit model, or says that it is an approximation; positive effects mean higher answers |

- **Label**: a confirming label (`matched`, `recovered`) on wrong numbers is a false
  confirmation. `failed` on right numbers is a false alarm.

## Results (28 December 2026)

- `results.csv`: one row per build. `label` is the weakest label of its functions,
  `by_function` lists them all, `known_answers` says how the test cases went, and
  `numbers` and `authors_choices` are judged by the rules above.
- `packages/`: the code and checks of the packages, as packsmith built them. The files
  of 50-with are not here yet: the author will look at them first.
- `fresh.R` makes the new data and the right numbers, `recalculate.R` compares the
  packages with them. Run it from the main folder.

Built with OpenAI's default model in ellmer 0.5.2, on Linux, up to three requests at a
time, each once. Builds 41-with to 43-with used commit 32b7226 of packsmith, the others
5c55335. The times depend on what else the computer was doing.

What did not go as planned:

- **The known answers of 41-with and 42-with were never tested.** packsmith refused the
  lines that call the package, because they were written as `package::function()`. That
  was fixed before the other builds, and 43-with already ran with a corrected prompt.
  Both packages did get the definitions. Run by hand afterwards, their known answers
  were right.
- **47-without is hard to place in the rules.** Joint maximum likelihood is a known
  method and its help names it, so one could count its numbers as right. Here they
  count as biased, because the difficulties are up to 0.3 away from the right ones and
  the help does not mention the bias.

The known answers were also tried on the packages built without them, by hand and after
the builds. They would have caught two: 47-without (wrong difficulties) and 49-without
(no warning). 46-without found two factors in one of four sets of items with one trait.
43-without and 45-without pass them, because the cases always say how large the groups
should be, and do not ask for the class of the size of DIF.
