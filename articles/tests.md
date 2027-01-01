# Tests

How often does packsmith work? To find out, it was given forty requests
that a psychometrician might make: thirty written for this test, then
ten by the package’s author. Each was built once, with OpenAI’s default
model in ellmer and nobody stepping in. Afterwards the main numbers of
every package were recalculated separately, on other data, in base R or
with packages such as mirt and lavaan. [How numbers are
checked](https://www.okanbulut.com/packsmith/articles/checks.md)
explains the labels.

## Ten requests by the author

These are the fairest test: packsmith had never seen them, and they were
stored word for word before the first build.

| Label                         | Packages | Numbers were right |
|-------------------------------|----------|--------------------|
| matched or recovered          | 6        | 6                  |
| failed                        | 2        | 0 (half of each)   |
| No package: packsmith stopped | 2        |                    |

- **All six confirmed packages were right**: simulated item responses,
  scoring of short answers, an adaptive test, process data, path models
  with bootstrapping, and data cleaning.
- **Both failed labels were deserved.** One package counted too many
  factors in binary data with a single trait. The other, for explanatory
  item response models, returned zero for an effect of an item
  characteristic.
- **Two requests stopped with an error in packsmith itself**, because
  their plans did not build on any existing function. That is fixed.

A package typically took 3.9 minutes (2.1 to 8) and cost \$0.10 (at most
\$0.15).

The four requests with a problem were then repeated with an improved
packsmith:

- Generating survey items, and scoring by accuracy and response time,
  now give a recovered package with right numbers. Both use the simplest
  common method: question templates, and accuracy divided by time.
- The unidimensionality package tests a one-factor model correctly. Its
  number of factors is the one psych gives, which is still too high in
  some binary data.
- **Explanatory models for polytomous responses remain unsolved.** Of
  five more builds, one agreed with a separate calculation by the same
  method (unverified), and none was confirmed. The eirm package already
  does this job, and two of the plans said so.

## Thirty requests written for this test

| Label                         | Packages | Numbers were right |
|-------------------------------|----------|--------------------|
| matched or recovered          | 19       | 18                 |
| failed                        | 10       | 7                  |
| No package: packsmith stopped | 1        |                    |

A package typically took 2.2 minutes (1 to 8.4) and cost \$0.06 (at most
\$0.12). Installing packages that were missing came on top: usually
seconds, but up to 19 minutes on Linux, where they are compiled.

- **A confirming label was right 18 times out of 19.** The exception,
  for differential item functioning, returned only missing values, and
  its check looked at nothing but the sample size.
- **failed was a false alarm 7 times out of 10.** The check was wrong,
  not the package. Of the other three, one stopped with an error, one
  defined its statistic differently, and one was right except for an
  unusual setting.
- **Requests 19 to 30 say more than the others.** The first 18 had been
  used before to find faults in packsmith. Of the 12 new ones, 6 got a
  confirming label (5 rightly), 5 were false alarms and 1 stopped. The
  numbers were right in 10 of the 12.

### After the fixes

Most of these problems came from packsmith itself, and were fixed
afterwards. For example, it now tests its own checks: one that would not
notice wrong numbers no longer counts.

The 12 requests with a problem were then repeated. The numbers were
right in all 12, with a confirming label for 10, unverified for one and
failed for one. That shows that the fixes work. It is not a new success
rate, because these requests are the ones the fixes were made for, and
some needed more than one round of fixes.

## With and without known answers

packsmith now knows ten common methods better: for each it has a
definition with the choices of the package’s author, and [test cases
with known
answers](https://github.com/okanbulut/packsmith/tree/main/data-raw/cases).
Do they help? One request for each method was built twice, with and
without them. The requests and the rules for judging were stored before
the first build.

|                                            | With            | Without         |
|--------------------------------------------|-----------------|-----------------|
| Numbers were right                         | 9 of 10         | 9 of 10         |
| Followed the author’s choices              | 9 of 10         | 5 of 10         |
| matched or recovered, but numbers were off | 0               | 1               |
| Typical time in minutes (longest)          | 3.1 (18)        | 3.2 (26)        |
| Typical cost (highest)                     | \$0.08 (\$0.19) | \$0.07 (\$0.17) |

- **The numbers were mostly right either way.** The clearest difference
  is a Rasch package built without the cases. It used joint maximum
  likelihood, which spreads the difficulties of ten items 12% too
  widely, and was labelled recovered. The one built with them used
  marginal estimation and was right.
- **Choices are where the definitions helped.** Without them, packages
  took the upper and lower 27% without asking, gave no size for
  differential item functioning, and merged an unused option without a
  warning.
- **One package built with the cases does not work**: the explanatory
  model for rating scales. It was rightly labelled failed. The same
  request without them gave right numbers, but was labelled failed too,
  because a check was too slow.
- **The known answers of the first two requests were never tested**,
  because of a fault in packsmith that is now fixed. Both packages were
  right on them when tried afterwards.

This comparison is small, with one build each, and it favours the cases:
the AI model that wrote the requests and judged the packages (Claude)
knew them. Every result is in
[`data-raw/known`](https://github.com/okanbulut/packsmith/tree/main/data-raw/known).

## First builds with Gemini

All builds above used OpenAI. With Gemini 3.8 Flash we first finished
three, for the requests about item analysis, logistic regression for
differential item functioning, and the two-parameter logistic model.

|  | Item analysis | Logistic regression | Two-parameter model |
|----|----|----|----|
| Numbers were right | yes | yes | yes |
| Label | recovered | failed | two functions confirmed, one failed |
| Minutes | 7 | 25 | 19 |
| Cost, at the prices of December 2026 | \$0.26 | \$0.67 | \$0.67 |

- **Both failed labels were false alarms.** Gemini’s own checks asked
  for more than a right method can give. One wanted no significant
  result among eight items without a difference, which chance alone
  prevents in a third of all samples.
- **Most of the time and cost went into these false alarms**, because
  Gemini tried to repair code that had no mistake.

packsmith now tells the AI that right code must pass a check in nearly
every sample. We then repeated the last two requests, with Gemini and
with OpenAI:

|  | Logistic regression, OpenAI | Two-parameter model, OpenAI | Two-parameter model, Gemini | Logistic regression, Gemini |
|----|----|----|----|----|
| Numbers were right | yes | yes | yes | stopped |
| Label | matched | recovered | matched and recovered | none |
| Minutes | 5 | 5 | 10 | 35 |
| Cost | \$0.10 | \$0.13 | \$0.33 | \$0.52 to \$1.34 |

- **The three finished packages had no false alarm.** Their checks also
  passed with 20 other samples each.
- **The rule did not help in the fourth build.** Gemini again demanded a
  larger effect than its own example gives, and then broke right code
  while repairing it. The test cases with known answers noticed that.
- **The connection then broke three times** during long replies, and we
  stopped the build. packsmith now asks for such a reply only once more.
- Four builds of requests that the rule was made for do not show how
  often it helps.

Two safeguards that need no AI came out of this:

- **A failed check with random data is repeated** with up to 20 other
  samples. If it passes in one of them, chance decides it, so it no
  longer speaks against the code.
- **A repair that breaks a known answer is undone.**

We tried them on the packages from these builds. Two of the three false
alarms would not have happened, and the bad repair would have been
undone. The third check asked for something that almost no sample gives,
so repeating it does not help. Code that was really wrong was still
found.

We also planted eight small mistakes in two right packages, such as
discriminations that are 10% too high. **The AI’s own checks missed five
of the eight. The test cases with known answers found all five.** For a
method without such cases, a confirming label says less.

packsmith therefore now looks for such gaps itself, again without AI. At
the end of a build, it makes one result after the other 10% too high or
too low. If no check of the function notices, the label names that
result, for example `its checks would miss small mistakes in table$se`.

- Without the known answers, it names the results that held four of the
  five missed mistakes. The fifth mistake was only 5%.
- In the packages from all our builds, 64 functions pass their checks.
  It names gaps in 8 of them, such as standard errors that no check
  compares with anything.
- This took about 6 seconds for most packages. It stops after about a
  minute, and packsmith says so if that was not enough.
- **A result that is not named can still be wrong.** Smaller mistakes,
  numbers that are shifted, and results in words or yes/no are not
  tried.

## Limits

- Forty requests are few, and each was built once. The same request can
  give another package the next time.
- The recalculations were written by an AI model too (Claude), not by a
  psychometrician.
- matched does not judge the method. An early version of a Rasch package
  matched another package that made the same questionable assumption.
  The plan states each method’s assumptions: read them before you say
  yes.

## All forty requests

The last column shows the label after the fixes, for the requests that
were repeated. A package with several functions is shown with its
weakest label.

|  | Request | Label | Recalculated | Comment | After fixes |
|:---|:---|:---|:---|:---|:---|
| 1 | Classical item analysis for a multiple-choice test: difficulty, upper-lower discrimination index and corrected point-biserial for each item, with a flag for weak items | failed | mostly right | Right with the usual 27% groups. Missing values when the groups are exactly half of the people. | matched |
| 2 | Distractor analysis: for each item, the proportion of students choosing each option by total score group, with a plot | matched | right |  |  |
| 3 | Standard error of measurement from the reliability of a test, and a confidence interval for each person’s true score | recovered | right |  |  |
| 4 | Split-half reliability averaged over many random splits, with the Spearman-Brown correction | recovered | right |  |  |
| 5 | Score a Likert questionnaire with reverse-coded items and subscales, prorate missing items, and report alpha for each subscale | matched | right |  |  |
| 6 | Norms table that converts raw scores to percentile ranks, z scores, T scores and stanines | recovered | right |  |  |
| 7 | Reliable change index for pre and post scores, classifying people as improved, unchanged or deteriorated | recovered | right |  |  |
| 8 | Test-retest reliability with the intraclass correlation and its confidence interval, plus a Bland-Altman plot | matched | right |  |  |
| 9 | Agreement between two raters: percent agreement, Cohen’s kappa and weighted kappa with confidence intervals | matched | right |  |  |
| 10 | Krippendorff’s alpha for several raters with missing ratings, with a bootstrap confidence interval | matched | right |  |  |
| 11 | Generalizability theory for a persons by raters by tasks design: variance components, and a D study for different numbers of raters and tasks | matched | right |  |  |
| 12 | Fit 1PL, 2PL and 3PL models to test data, compare them with AIC, BIC and likelihood ratio tests, and give the item parameters of the best one | recovered | right |  |  |
| 13 | Graded response model for Likert items, with item and test information plots | failed | right | The check compared estimates with the true values too strictly. | recovered |
| 14 | Score new respondents with EAP when I already have 2PL item parameters | failed | right | The check misread the function it compared with. | matched |
| 15 | Check local dependence with Yen’s Q3 and flag item pairs above a cutoff I choose | failed | other definition | Correlates standardized residuals. Yen defined Q3 with plain residuals. | matched |
| 16 | Infit and outfit mean squares for the items of a Rasch model, with flags for misfit | recovered | right |  |  |
| 17 | Simulate a computerized adaptive test with maximum information item selection and report the bias and RMSE of the ability estimates | failed | wrong | Stops with an error, also in its own example. | recovered |
| 18 | Mokken scale analysis with Loevinger’s H for each item and the whole scale | matched | right |  |  |
| 19 | Person fit with the standardized log-likelihood statistic lz for right/wrong items, flagging unusual respondents | failed | right | Right, but rounded to three decimals. The check compared more of them. | matched |
| 20 | Put two test forms with common items on the same 2PL scale with the Stocking-Lord method | failed | right | The check gave the other function items that the forms do not share. | matched |
| 21 | DIF with logistic regression, uniform and non-uniform, with the change in Nagelkerke R squared and a correction for multiple testing | matched | wrong | Returns only missing values. The check looked at nothing but the sample size. | matched |
| 22 | Measurement invariance across groups: configural, metric and scalar models, with the changes in CFI and RMSEA in one table | failed | right | The check compared plain fit indices with robust ones. | failed |
| 23 | Parallel analysis with polychoric correlations to decide on the number of factors, with a scree plot | failed | right | The check expected two runs of a random simulation to be equal. | unverified |
| 24 | Confirmatory factor analysis that reports the fit indices, standardized loadings, average variance extracted and composite reliability | recovered | right |  |  |
| 25 | Angoff standard setting: cut score from the judges’ ratings, its standard error, and how consistent each judge is | recovered | right |  |  |
| 26 | Classification accuracy for a cut score with Rudner’s method, from ability estimates and their standard errors | matched | right |  |  |
| 27 | ROC analysis for a screening questionnaire: AUC, the best cutoff by Youden’s index, and its sensitivity and specificity | recovered | right |  |  |
| 28 | Flag rapid guessing with a threshold of 10 percent of each item’s mean response time, and compute response time effort for each student | recovered | right |  |  |
| 29 | Cognitive diagnosis: fit a DINA model with my Q-matrix and report who has mastered which skill | failed | right | The tolerance of the check was ten times stricter than its author meant. | matched |
| 30 | Assemble a test form from an item bank: pick 20 items with the most information at a target ability while meeting content quotas | stopped |  | Stopped: the code did not use a function that the plan wanted to reuse. | recovered |
| 31 | A set of functions to perform unidimensionality tests on binary and ordinal response data | failed | half right | With binary items that measure one trait, parallel_unidim() found four or five factors. The other function, a test based on covariances given the sum score, was right. The repeat builds on psych and still finds too many factors in such data. | unverified |
| 32 | A function that simulates item responses based on a given IRT model | matched | right |  |  |
| 33 | A set of functions for performing automated scoring of short answer items and evaluating scoring accuracy | recovered | right |  |  |
| 34 | A function to design and implement a computerized adaptive testing simulation | matched | right |  |  |
| 35 | A package to model sequential process data | recovered | right |  |  |
| 36 | A package to run path models and report moderating and mediation results with bootstrapping | matched | right |  |  |
| 37 | A set of functions to perform data cleaning on item response data | recovered | right |  |  |
| 38 | A package to generate survey items automatically based on a user defined domain | stopped |  | Stopped by an error in packsmith. | recovered |
| 39 | A function to score item responses based on both accuracy and response time | stopped |  | Stopped by an error in packsmith. | recovered |
| 40 | A package to perform explanatory item response modeling for polytomous responses | failed | half right | Effects of person characteristics were right. An effect of an item characteristic came out as zero. Repeated five times: failed, unverified (twice) and stopped (twice). | failed |

Every result, package and recalculation is in
[`data-raw/thirty`](https://github.com/okanbulut/packsmith/tree/main/data-raw/thirty)
and
[`data-raw/ten`](https://github.com/okanbulut/packsmith/tree/main/data-raw/ten).
