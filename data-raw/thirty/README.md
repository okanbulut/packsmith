# The test with thirty requests

- `results.csv`: one row per request. `label` is what packsmith said, and
  `recalculated` what a separate calculation showed. `label_after_fixes` is the last
  label of the twelve requests that were repeated after packsmith was improved.
- `packages/`: the code and checks of the 29 packages, as packsmith built them.
  Some are wrong, so do not use them for real work.
- `recalculate.R`: the separate calculations. Run it from the main folder.

Built on 27 December 2026 with commit ac9d1e1 of packsmith and OpenAI's default
model in ellmer 0.5.2, on Linux, three requests at a time, each request once. The
requests are in `../requests.csv`, and `../benchmark.R` repeats a build.
