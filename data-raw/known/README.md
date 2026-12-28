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
