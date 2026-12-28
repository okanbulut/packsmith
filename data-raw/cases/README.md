# Test cases for ten common methods

**Draft, written by AI. No psychometrician has reviewed these cases yet, and packsmith
does not use them.**

Each case has fixed data, the known answer and how it was reached, and how far a
calculation may be off. After the review, a package that packsmith builds for one of
these methods can be tested against them.

There are 22 cases for 10 methods. Each case was tested from both sides:

- 54 of 54 correct calculations agree with the answers
- 52 of 52 typical mistakes are caught

In 6 cases there is no answer by hand. There the answer is the one that independent
programs share, so their agreement was the condition and not the proof. These cases say so.

"Times the tolerance" says how clearly a mistake is caught: anything above 1 is caught.

To review: is the definition the one you would use, is each answer right, and which
mistakes are missing? There are also 14 numbered questions.

`Rscript data-raw/cases/check.R` tests all cases again and writes this page.

## Coefficient alpha

k / (k - 1) * (1 - sum of the item variances / variance of the total score), for k items.

[Data and code](cronbach_alpha.R). Source: Cronbach (1951), Psychometrika.

### Five people, three items, by hand

| i1 | i2 | i3 |
|---|---|---|
| 1 | 2 | 1 |
| 2 | 1 | 3 |
| 3 | 4 | 2 |
| 4 | 3 | 5 |
| 5 | 5 | 4 |

Answer:

- alpha: **0.8382** (within 0.001)

Each item has variance 2.5, together 7.5. The total scores are 4, 6, 9, 12 and 14 with variance 17. 3/2 * (1 - 7.5/17) = 0.8382.

Agree: own formula; psych::alpha; ltm::cronbach.alpha.

Caught:

- without the factor k / (k - 1) (280 times the tolerance off)
- variance of the mean score (5,300 times the tolerance off)

### Items with unequal variances, exact covariances

Answer:

- alpha: **0.7083** (within 0.001)

The variances add up to 1 + 1 + 4 + 9 = 15. The variance of the total is 15 + 2 * 0.5 * (1 + 2 + 3 + 2 + 3 + 6) = 32. 4/3 * (1 - 15/32) = 0.7083. Standardized alpha would be 4 * 0.5 / (1 + 3 * 0.5) = 0.8.

Agree: own formula; psych::alpha; ltm::cronbach.alpha.

Caught:

- standardized alpha (92 times the tolerance off)

### An item keyed the other way

| i1 | i2 | i3 |
|---|---|---|
| 1 | 2 | 5 |
| 2 | 1 | 3 |
| 3 | 4 | 4 |
| 4 | 3 | 1 |
| 5 | 5 | 2 |

Answer:

- alpha: **-0.375** (within 0.001)

i3 is the third item of the first case, reversed. The total scores are 8, 6, 11, 8 and 12 with variance 6. 3/2 * (1 - 7.5/6) = -0.375. A negative alpha is a result, not an error.

Agree: own formula; psych::alpha; ltm::cronbach.alpha.

Caught:

- reverses the item without saying so (1,200 times the tolerance off)
- sets negative values to 0 (380 times the tolerance off)

### Missing answers: only people who answered everything

| i1 | i2 | i3 |
|---|---|---|
| 1 | 2 | 1 |
| 2 | 1 | 3 |
| 3 | 4 | 2 |
| 4 | 3 | 5 |
| 5 | 5 | 4 |
| 5 | missing | 1 |
| missing | 1 | 4 |

Answer:

- alpha: **0.8382** (within 0.001)

The first five people are those of the first case, so alpha is the same.

Agree: own formula; psych::alpha, complete cases.

Caught:

- counts a missing answer as 0 (330 times the tolerance off)
- pairwise, without saying so (160 times the tolerance off)

### To keep in mind

- Alpha equals the reliability only if all items measure one trait equally well. Otherwise it is usually too low, and with correlated errors it can be too high.
- Raw and standardized alpha differ when items have different variances. Say which one is returned.
- A negative alpha usually means that an item was not reversed. Report it, and never reverse items silently.

### For the review

- **Question 1.** Should people with a missing answer be left out by default? The draft says yes. psych::alpha() uses all pairs instead.

## Coefficient omega

Omega total: variance of the total score that comes from the common factors, divided by all of its variance. With one factor: (sum of loadings)^2 / ((sum of loadings)^2 + sum of unique variances). Omega hierarchical counts only the general factor.

[Data and code](coefficient_omega.R). Source: McDonald (1999), Test Theory: A Unified Treatment.

### One factor with unequal loadings

Answer:

- omega: **0.7494** (within 0.002)

The loadings add up to 2.6, squared 6.76. The unique variances are 0.36, 0.51, 0.64 and 0.75, together 2.26. 6.76 / (6.76 + 2.26) = 0.7494. Alpha would be 0.7421.

Agree: own factor analysis; lavaan and semTools; MBESS::ci.reliability.

Caught:

- returns alpha (3.7 times the tolerance off)
- loadings of principal components (45 times the tolerance off)
- squares before adding up (160 times the tolerance off)

### A general factor and three groups of items

Answer:

- hierarchical: **0.734** (within 0.005)
- total: **0.8691** (within 0.005)

The general loadings add up to 5.04, squared 25.402. The specific loadings of the three groups add up to 0.915, 1.260 and 1.500, their squares to 4.675. The total score has variance 34.606. 25.402 / 34.606 = 0.7340 and (25.402 + 4.675) / 34.606 = 0.8691.

Agree: from the true loadings; psych::omega; second-order model in lavaan.

Caught:

- one factor for all items (20 times the tolerance off)
- total and hierarchical swapped (27 times the tolerance off)

### To keep in mind

- Say which omega is returned: total or hierarchical. They answer different questions.
- Omega total from one factor is right only if one factor fits. Otherwise the general factor alone accounts for less.
- With fewer than three groups of items, omega hierarchical needs an extra assumption.

### For the review

- **Question 2.** For items with few categories, should omega be based on polychoric correlations, or on the scores as they are? The draft has only continuous scores so far.

## Classical item analysis

Difficulty: proportion of right answers. Discrimination: correlation of the item with the total of the other items (corrected), or the proportion right in the upper group minus that in the lower group, with 27% of the people in each.

[Data and code](classical_item_analysis.R). Source: Kelley (1939), Journal of Educational Psychology, on the 27% groups.

### Ten people, five items, by hand

| i1 | i2 | i3 | i4 | i5 |
|---|---|---|---|---|
| 1 | 1 | 1 | 1 | 1 |
| 1 | 1 | 1 | 1 | 0 |
| 1 | 1 | 1 | 0 | 1 |
| 1 | 1 | 1 | 0 | 0 |
| 1 | 1 | 0 | 1 | 0 |
| 1 | 1 | 0 | 0 | 0 |
| 1 | 0 | 1 | 0 | 0 |
| 1 | 0 | 0 | 0 | 0 |
| 0 | 1 | 0 | 0 | 0 |
| 0 | 0 | 0 | 0 | 0 |

Answer:

- difficulty: **0.8, 0.7, 0.5, 0.3, 0.2** (within 0.001)
- corrected r: **0.4729, 0.4193, 0.5071, 0.4193, 0.4729** (within 0.001)
- upper minus lower: **0.6667, 0.6667, 1, 0.6667, 0.6667** (within 0.001)

For i3, the five people who were right have a mean of 2.6 on the other items, the others 1.4. The standard deviation of these scores is 1.1832 (divided by n). (2.6 - 1.4) * sqrt(0.5 * 0.5) / 1.1832 = 0.5071. 27% of ten people is 2.7, so three in each group: totals 5, 4, 4 against 1, 1, 0.

Agree: own formulas; psych::alpha and tables; CTT::itemAnalysis.

Caught:

- total still contains the item (240 times the tolerance off)
- halves instead of 27% groups (400 times the tolerance off)

### Missing answers, and an item that everyone gets right

| i1 | i2 | i3 | i4 |
|---|---|---|---|
| 1 | 1 | 1 | 1 |
| 1 | 1 | 1 | missing |
| 1 | 1 | 0 | 0 |
| 1 | 0 | 1 | 0 |
| 1 | 0 | 0 | 0 |
| 1 | missing | 0 | 1 |

Answer:

- difficulty: **1, 0.6, 0.5, 0.4** (within 0.001)
- corrected r of i1: **missing** (within 0.001)

Difficulty is the proportion among those who answered: 3 of 5 for i2 and 2 of 5 for i4. The correlation of i1 does not exist, because everyone has the same score. It is missing, not 0, and not an error.

Agree: own formulas; psych::describe.

Caught:

- counts missing answers as wrong (100 times the tolerance off)
- drops people with a missing answer (150 times the tolerance off)
- gives 0 for the correlation (a number where there should be none)

### To keep in mind

- Say whether the correlation is corrected. Without the correction it is too high, most of all in short tests.
- People with the same total score at the border of the 27% groups make the index depend on the order of the data. Include all of them, or say how ties are broken.
- In achievement tests an omitted answer often counts as wrong. That is a choice, so the plan has to state it.

### For the review

- **Question 3.** Should a missing answer count as wrong by default, or be left out? The draft leaves it out.
- **Question 4.** Are 27% the right default for the upper and lower groups? The draft says yes.

## Mantel-Haenszel DIF

People are matched on the total score, including the studied item. The common odds ratio is sum(A * D / N) / sum(B * C / N) over the scores, where A and B are the right and wrong answers of the reference group, C and D those of the focal group. ETS delta is -2.35 * log(odds ratio).

[Data and code](mantel_haenszel_dif.R). Source: Mantel and Haenszel (1959), Journal of the National Cancer Institute. Holland and Thayer (1988), in Test Validity, edited by Wainer and Braun.

### Three items, by hand

Answer:

- odds ratio: **2.8** (within 0.001)
- delta: **-2.4196** (within 0.001)
- chi squared corrected: **6.4414** (within 0.001)

Only scores 1 and 2 count. Score 1: reference 10 right and 20 wrong, focal 5 and 25. Score 2: 30 and 10 against 20 and 20. (10 * 25 / 60 + 30 * 20 / 80) / (20 * 5 / 60 + 10 * 20 / 80) = 11.667 / 4.167 = 2.8. Expected right answers of the reference group: 7.5 and 25, variances 2.8602 and 4.7468. (|40 - 32.5| - 0.5)^2 / 7.6070 = 6.4414. Without the correction of 0.5 it would be 7.3945.

Agree: own formulas; stats::mantelhaen.test; difR::difMH.

Caught:

- groups swapped (4,800 times the tolerance off)
- without matching (5,100 times the tolerance off)
- matching score without the item (4,600 times the tolerance off)
- no correction, without saying so (950 times the tolerance off)

### Groups of different ability, one item with DIF

Answer:

- odds ratio of the item with DIF: **2.562** (within 0.01)
- odds ratio of an item without DIF: **1.023** (within 0.01)

No calculation by hand: R itself and difR agree. The true odds ratios are exp(0.8) = 2.23 for i1 and 1 for i10, within sampling error.

Agree: stats::mantelhaen.test; difR::difMH.

Caught:

- without matching (140 times the tolerance off)
- groups swapped (220 times the tolerance off)

### To keep in mind

- State the direction. Here an odds ratio above 1, and a negative delta, mean that the item is harder for the focal group.
- The studied item belongs in the matching score, also when other items with DIF are removed from it (purification).
- Few people per score, or scores with only one group, carry no information. They must be left out without an error.
- The method finds uniform DIF. If an item favours one group at low and the other at high ability, the two can cancel out.

### For the review

- **Question 5.** Should the continuity correction be on by default, as in difR and in R itself? The draft says yes.
- **Question 6.** Should purification be on by default? The draft does without.

## Logistic regression DIF

Three logistic models of the answer to one item: total score; score and group; score, group and their product. Twice the difference of the log-likelihoods tests uniform DIF (model 2 against 1), non-uniform DIF (3 against 2) or both (3 against 1, 2 degrees of freedom). The effect size is the difference in Nagelkerke's R squared.

[Data and code](logistic_regression_dif.R). Source: Swaminathan and Rogers (1990), Journal of Educational Measurement. Jodoin and Gierl (2001), Applied Measurement in Education.

### Uniform DIF in item 1, non-uniform in item 2, none in item 3

Answer:

- uniform: **76.4705, 0.2164, 0.6842** (within 0.02)
- nonuniform: **0.0237, 28.8844, 1.5395** (within 0.02)
- r2 change both: **0.0612, 0.0243, 0.0018** (within 0.001)

No calculation by hand: R itself, a maximum likelihood search written for this and difR agree to four digits. Large values are expected for the uniform test of i1 and the non-uniform test of i2 only.

Agree: stats::glm; own maximum likelihood; difR::difLogistic.

Caught:

- tests both kinds at once and calls it uniform (1,400 times the tolerance off)
- Wald tests, without saying so (310 times the tolerance off)
- no matching on ability (1,000 times the tolerance off)

### To keep in mind

- Say which test is returned: uniform, non-uniform or both.
- With many people, tiny differences are significant. Report the change in R squared too.
- With non-uniform DIF, the test of uniform DIF alone can miss the item, as for i2 here.

### For the review

- **Question 7.** Which limits for the change in Nagelkerke's R squared should be the default: 0.035 and 0.07 (Jodoin and Gierl) or 0.13 and 0.26 (Zumbo and Thomas)? The draft checks the change itself, not the limits.

## Number of factors by parallel analysis

Compare the eigenvalues of the correlations with those of random data of the same size, and count from the first one until one is not larger. Here: eigenvalues of all the variance (principal components, Horn's rule), and the 95th percentile of the random ones.

[Data and code](number_of_factors.R). Source: Horn (1965), Psychometrika.

### One trait, eight binary items, four data sets

Answer:

- number: **1, 1, 1, 1** (within 0.5)

The data were made with one trait.

Agree: own parallel analysis; psych::fa.parallel, components.

Caught:

- factor eigenvalues of tetrachoric correlations (4 times the tolerance off)
- counts all larger ones, not only the first ones (8 times the tolerance off)

### One weak trait, twenty items

Answer:

- number: **1** (within 0.5)

The data were made with one trait. Several eigenvalues are larger than 1 by chance alone.

Agree: own parallel analysis; psych::fa.parallel, components.

Caught:

- eigenvalues larger than 1 (6 times the tolerance off)

### Two traits that correlate 0.3, ordinal items

Answer:

- number: **2** (within 0.5)

The data were made with two traits.

Agree: own parallel analysis; psych::fa.parallel, components.

Caught:

- counts the first eigenvalue that is not larger too (2 times the tolerance off)

### To keep in mind

- Comparing the eigenvalues of common factors, above all with tetrachoric correlations, often gives too many factors in binary data.
- Horn's rule can give too few when factors correlate highly or have few items.
- Results depend on random numbers. Near the border, two runs can differ.
- Eigenvalues larger than 1 is not parallel analysis and gives too many factors in long tests.

### For the review

- **Question 8.** Is Horn's rule on principal components the right default for binary and ordinal items, or do you prefer another variant? The draft uses it.

## Rasch model

The log odds of a right answer are ability minus difficulty. Difficulties are compared after setting their mean to 0.

[Data and code](rasch_model.R). Source: Rasch (1960), Probabilistic Models for Some Intelligence and Attainment Tests. Andersen (1970), Journal of the Royal Statistical Society B, on conditional estimation.

### Three items that fit the model perfectly

Answer:

- difficulty: **-0.6931, 0, 0.6931** (within 0.01)

Among people with one right answer, the chance that it is item i is exp(-b_i) divided by the sum over the items. Counts of 80, 40 and 20 therefore mean steps of log(2) = 0.6931. The groups with 0 and 3 and with 1 and 2 right answers are equally large, so a normal distribution of ability fits perfectly too.

Agree: eRm::RM (conditional); mirt (marginal); TAM::tam.mml (marginal).

Caught:

- joint estimation without correction (6.5 times the tolerance off)
- easiness instead of difficulty (140 times the tolerance off)
- log odds of the proportion right (22 times the tolerance off)

### A thousand people, ten items

Answer:

- difficulty: **-1.327, -1.174, -0.904, -0.313, -0.07, 0.112, 0.421, 0.692, 1.161, 1.401** (within 0.03)

No calculation by hand: conditional (eRm) and marginal estimates (mirt, TAM) differ by at most 0.005. All are within 0.18 of the true difficulties, as expected with a thousand people.

Agree: eRm::RM (conditional); mirt (marginal); TAM::tam.mml (marginal).

Caught:

- joint estimation without correction (5.3 times the tolerance off)
- divided by 1.7 (19 times the tolerance off)

### To keep in mind

- Programs fix the scale in different ways: the mean difficulty, the first item or the mean ability is 0. Compare only after setting the mean difficulty to 0.
- Some programs return easiness, which is difficulty with the sign changed.
- Joint maximum likelihood without a correction spreads the difficulties too far, by about k / (k - 1) for k items.
- People with no or all answers right have no finite maximum likelihood estimate of ability.

### For the review

- **Question 9.** Should conditional or marginal estimation be the default? The draft accepts both, because they agree within the tolerance.

## Two-parameter logistic model

The probability of a right answer is 1 / (1 + exp(-a * (theta - b))), with discrimination a and difficulty b, and without the constant 1.7. Ability has mean 0 and standard deviation 1.

[Data and code](two_parameter_logistic.R). Source: Birnbaum (1968), in Statistical Theories of Mental Test Scores, by Lord and Novick.

### One item: probability and information

Answer:

- probability: **0.0953, 0.5, 0.9047** (within 0.001)
- information: **0.1941, 0.5625, 0.1941** (within 0.001)

1 / (1 + exp(1.5 * 1.5)) = 0.0953. The information is a^2 * p * (1 - p), so 2.25 * 0.25 = 0.5625 at theta = b.

Agree: own formulas; mirt.

Caught:

- with the constant 1.7 (1,100 times the tolerance off)
- a * theta - b (62 times the tolerance off)
- information without squaring a (190 times the tolerance off)

### Ability of three people from known items (EAP)

| i1 | i2 | i3 | i4 |
|---|---|---|---|
| 1 | 1 | 0 | 0 |
| 1 | 1 | 1 | 1 |
| 0 | 0 | 0 | 0 |

Answer:

- eap: **0.1545, 1.3549, -1.0727** (within 0.005)
- sd: **0.6577, 0.683, 0.756** (within 0.005)

The items have a = 1, 1.5, 0.8, 2 and b = -1, 0, 0.5, 1. EAP is the mean, and SD the standard deviation, of the ability given the answers, with a standard normal prior. The integrals were calculated numerically with integrate(). catR agrees.

Agree: own integration; catR::eapEst.

Caught:

- maximum likelihood (590 times the tolerance off)
- most likely value (MAP) called EAP (15 times the tolerance off)

### Two thousand people, eight items

Answer:

- a: **0.686, 0.992, 1.046, 1.185, 1.396, 1.758, 0.943, 1.414** (within 0.05)
- b: **-1.47, 0.869, -0.371, 0.485, 0.024, -0.959, 1.576, 0.812** (within 0.05)

No calculation by hand: mirt and ltm differ by at most 0.001. All are within 0.14 of the true values, as expected with two thousand people.

Agree: mirt; ltm::ltm.

Caught:

- discrimination for the constant 1.7 (14 times the tolerance off)
- intercept instead of difficulty (61 times the tolerance off)
- Rasch model instead (12 times the tolerance off)

### To keep in mind

- Say whether the constant 1.7 is used. It changes a, not b.
- Many programs estimate the intercept d = -a * b. Convert it before calling it difficulty.
- With all or no answers right, maximum likelihood gives no finite ability. EAP does, but pulls it towards 0.
- The sign of a can turn around for the whole test. Check that most items have a positive a.

### For the review

- **Question 10.** Should the constant 1.7 be left out by default? The draft says yes.

## Graded response model

The probability of answering in category k or higher is 1 / (1 + exp(-a * (theta - b_k))). A category's probability is the difference between two neighbours. The thresholds b_k rise with k. No constant 1.7.

[Data and code](graded_response_model.R). Source: Samejima (1969), Psychometrika Monograph Supplement.

### Category probabilities of one item, by hand

Answer:

- probability: **0.1419, 0.2125, 0.4142, 0.2315** (within 0.001)

The probabilities of category 1, 2 and 3 or higher are 1 / (1 + exp(-1.8)) = 0.8581, 1 / (1 + exp(-0.6)) = 0.6457 and 1 / (1 + exp(1.2)) = 0.2315. The differences are 0.1419, 0.2125, 0.4142 and 0.2315, together 1.

Agree: own formula; catR::Pi.

Caught:

- formula of the partial credit model (100 times the tolerance off)
- highest category first (200 times the tolerance off)
- with the constant 1.7 (210 times the tolerance off)

### Fifteen hundred people, five items with four categories

Answer:

- a: **0.94, 1.044, 1.384, 1.891, 1.079** (within 0.05)
- first threshold: **-1.492, -1.277, -0.814, -0.975, -1.768** (within 0.05)
- second threshold: **-0.007, 0.152, 0.366, -0.008, -0.348** (within 0.05)
- third threshold: **1.433, 1.314, 1.289, 0.984, 1.158** (within 0.05)

No calculation by hand: mirt and ltm agree. All are within 0.16 of the true values, as expected with 1500 people.

Agree: mirt; ltm::grm.

Caught:

- generalized partial credit model (20 times the tolerance off)
- intercepts instead of thresholds (73 times the tolerance off)

### To keep in mind

- The graded response and the partial credit model give similar curves but other parameters. Do not compare thresholds between them.
- Categories that nobody chose shift the numbering of the thresholds. Report them.
- The lowest category may be coded 0 or 1. Both must give the same result.

### For the review

- **Question 11.** Should empty categories be merged with a warning, or stop with an error? The draft has no such case yet.

## Explanatory item response model for ordered answers

Partial credit model: the log odds of category k against k - 1 are ability plus a step k that all items share, plus the effects of person and item characteristics. Ability is normal around 0. Positive effects make higher answers more likely.

[Data and code](explanatory_irt.R). Source: Masters (1982), Psychometrika. De Boeck and Wilson (2004), Explanatory Item Response Models.

### One person and one item characteristic, three categories

Answer:

- wording: **0.7059** (within 0.02)
- group: **0.6028** (within 0.02)
- step: **0.6086, -0.5389** (within 0.02)
- sd of ability: **0.9704** (within 0.02)

No calculation by hand: a maximum likelihood search written for this and TAM agree to 0.0002. The effects are within 0.11 of the true values, as expected with 400 people.

Agree: own maximum likelihood; TAM::tam.mml with a design for the steps.

Caught:

- every item has steps of its own as well (35 times the tolerance off)
- cumulative instead of neighbouring categories (25 times the tolerance off)
- ignores that answers of a person belong together (49 times the tolerance off)
- effects on difficulty instead of easiness (68 times the tolerance off)

For you to decide:

- pairs of categories as separate answers (7.7 times the tolerance off)

### To keep in mind

- If every item has steps of its own, an item characteristic explains nothing that is left. The model must do without them, or treat items as random.
- State the direction: here a positive effect means easier, or more agreement.
- Say which categories are compared: neighbouring ones (partial credit) or all lower against all higher ones (graded).
- Items never fit their characteristics perfectly. Without a random effect for items, the standard errors of item effects are too small.

### For the review

- **Question 12.** A common shortcut splits each answer into pairs of neighbouring categories and fits a logistic mixed model to them. In this case it gives smaller effects (0.66 and 0.58 instead of 0.71 and 0.60) and a smaller spread of ability (0.82 instead of 0.97) than the full model. Should it count as right, as wrong, or as an approximation that has to be named? The draft leaves it open.
- **Question 13.** Should items get a random effect by default? The draft does without.
- **Question 14.** Should a positive effect mean an easier item? The draft says yes.

