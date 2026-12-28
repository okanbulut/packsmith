# The test with ten requests by the package's author

Requests 31 to 40 in `../requests.csv`, in the author's own words, stored before any
of them was tried.

- `results.csv`: one row per request. `label` is the weakest label of its functions,
  `by_function` lists them all, and `recalculated` is what a separate calculation
  showed. `label_after_fixes` is the last label of the four requests that were
  repeated after packsmith was improved. A typing error in request 36 ("meditation")
  is corrected here. packsmith was given the original in `../requests.csv`.
- `packages/`: the code and checks of the eight packages, as packsmith built them.
  Two are wrong in part (31 and 40), so do not use them for real work.
- `packages-after-fixes/`: packages from the repeats. Request 40 was repeated five
  times. The package here is the third, the only one with right numbers for persons
  and items. Its label was `unverified`. The last one was labelled `failed`.
- `recalculate.R`: the separate calculations. Run it from the main folder.

Built on 27 December 2026 with commit 5c66201 of packsmith and OpenAI's default
model in ellmer 0.5.2, on Linux, three requests at a time, each request once. When
packsmith asked something, the answer was "Whatever is most common." (request 35).
The repeats used commit e9ca95c (31, 38, 39 and 40), 44144f9, fca7f3e, 096bba7 and
74263cf (40). `../benchmark.R` repeats a build.
