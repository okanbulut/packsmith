# Test cases for ten common methods

**Draft, written by AI. packsmith uses these cases since 28 December 2026.** The author of packsmith
answered 14 open questions on 28 December 2026, and the cases follow the answers (see
"Decided" under each method). The numbers have not been confirmed one by one.

Each case has fixed data, the known answer and how it was reached, and how far a
calculation may be off. When a request needs one of these methods, packsmith gives the
definition to the AI that plans, writes and checks the package. Then it tests the
finished package with the cases. The answers are shown only to the author of the code,
and only after the package got one wrong.

There are 25 cases for 10 methods. Each case was tested from both sides:

- 61 of 61 correct calculations agree with the answers
- 62 of 62 typical mistakes are caught

In 9 cases there is no answer by hand. There the answer is the one that independent
programs share, so their agreement was the condition and not the proof. These cases say so.

"Times the tolerance" says how clearly a mistake is caught: anything above 1 is caught.

To review: is the definition the one you would use, is each answer right, and which
mistakes are missing?

`Rscript data-raw/cases/check.R` tests all cases again and writes this page.

## Coefficient alpha

k / (k - 1) * (1 - sum of the item variances / variance of the total score), for k items. The variance of the total is the sum of all variances and covariances. With missing answers, each of them uses everyone who gave the answers it needs.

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

- raw coefficient alpha, not standardized: **0.8382** (within 0.001)

Each item has variance 2.5, together 7.5. The total scores are 4, 6, 9, 12 and 14 with variance 17. 3/2 * (1 - 7.5/17) = 0.8382.

Agree: own formula; psych::alpha; ltm::cronbach.alpha.

Caught:

- without the factor k / (k - 1) (280 times the tolerance off)
- variance of the mean score (5,300 times the tolerance off)

### Items with unequal variances, exact covariances

Answer:

- raw coefficient alpha, not standardized: **0.7083** (within 0.001)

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

- raw coefficient alpha of the items as they are, without reversing any: **-0.375** (within 0.001)

i3 is the third item of the first case, reversed. The total scores are 8, 6, 11, 8 and 12 with variance 6. 3/2 * (1 - 7.5/6) = -0.375. A negative alpha is a result, not an error.

Agree: own formula; psych::alpha; ltm::cronbach.alpha.

Caught:

- reverses the item without saying so (1,200 times the tolerance off)
- sets negative values to 0 (380 times the tolerance off)

### Missing answers: everyone counts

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

- raw coefficient alpha, not standardized: **0.6756** (within 0.001)

Each variance uses everyone who answered the item, and each covariance everyone who answered both items. The variances are 8/3, 8/3 and 52/21, together 7.8095. The covariances are 2 (five people), 14/15 (six) and 4/15 (six), together 3.2. The variance of the total is 7.8095 + 2 * 3.2 = 14.2095. 3/2 * (1 - 7.8095/14.2095) = 0.6756.

Agree: own formula, pair by pair; psych::alpha.

Caught:

- leaves out people with a missing answer (160 times the tolerance off)
- leaves them out of the total only (ltm) (140 times the tolerance off)
- counts a missing answer as 0 (170 times the tolerance off)

### To keep in mind

- Alpha equals the reliability only if all items measure one trait equally well. Otherwise it is usually too low, and with correlated errors it can be too high.
- Packages disagree about missing answers: psych uses all pairs of answers, ltm takes the variance of the total score only from people without a missing answer. Say how many people had one, and what was done.
- Raw and standardized alpha differ when items have different variances. Say which one is returned.
- A negative alpha usually means that an item was not reversed. Report it, and never reverse items silently.

### Decided

- **1. Should people with a missing answer be left out by default?** No. The cases use all answers that exist, pair by pair, as psych::alpha() does.

## Coefficient omega

Omega total: variance of the total score that comes from the common factors, divided by all of its variance. With one factor: (sum of loadings)^2 / ((sum of loadings)^2 + sum of unique variances). Omega hierarchical counts only the general factor. For items with few categories, the package says whether it uses the scores as they are or polychoric correlations.

[Data and code](coefficient_omega.R). Source: McDonald (1999), Test Theory: A Unified Treatment.

### One factor with unequal loadings

Answer:

- omega total, from a model with one factor: **0.7494** (within 0.002)

The loadings add up to 2.6, squared 6.76. The unique variances are 0.36, 0.51, 0.64 and 0.75, together 2.26. 6.76 / (6.76 + 2.26) = 0.7494. Alpha would be 0.7421.

Agree: own factor analysis; lavaan and semTools; MBESS::ci.reliability.

Caught:

- returns alpha (3.7 times the tolerance off)
- loadings of principal components (45 times the tolerance off)
- squares before adding up (160 times the tolerance off)

### A general factor and three groups of items

Answer:

- omega hierarchical: the general factor alone: **0.734** (within 0.005)
- omega total: the general factor and the group factors: **0.8691** (within 0.005)

The general loadings add up to 5.04, squared 25.402. The specific loadings of the three groups add up to 0.915, 1.260 and 1.500, their squares to 4.675. The total score has variance 34.606. 25.402 / 34.606 = 0.7340 and (25.402 + 4.675) / 34.606 = 0.8691.

Agree: from the true loadings; psych::omega; second-order model in lavaan.

Caught:

- one factor for all items (20 times the tolerance off)
- total and hierarchical swapped (27 times the tolerance off)

### To keep in mind

- Say which omega is returned: total or hierarchical. They answer different questions.
- Omega total from one factor is right only if one factor fits. Otherwise the general factor alone accounts for less.
- With fewer than three groups of items, omega hierarchical needs an extra assumption.

### Decided

- **2. For items with few categories, should omega be based on polychoric correlations, or on the scores as they are?** No preference. Either will do, but the package has to say which one it uses.

## Classical item analysis

Difficulty: proportion of right answers. Discrimination: correlation of the item with the total of the other items (corrected), or the proportion right in the group with the highest totals minus that in the group with the lowest. How many people belong to these groups has no default: the person has to choose. Missing answers are left out.

[Data and code](classical_item_analysis.R). Source: Kelley (1939), Journal of Educational Psychology, on the 27% groups.

### Twenty people, five items, by hand

Answer:

- proportion right for each item: **0.8, 0.7, 0.5, 0.3, 0.2** (within 0.001)
- correlation of each item with the total of the other items: **0.4729, 0.4193, 0.5071, 0.4193, 0.4729** (within 0.001)
- for each item, proportion right in the group with the highest totals minus that in the group with the lowest, with 30% of the people in each group: **0.6667, 0.6667, 1, 0.6667, 0.6667** (within 0.001)

For i3, the ten people who were right have a mean of 2.6 on the other items, the others 1.4. The standard deviation of these scores is 1.1832 (divided by n). (2.6 - 1.4) * sqrt(0.5 * 0.5) / 1.1832 = 0.5071. 30% of twenty people is six in each group: totals 5, 5, 4, 4, 4, 4 against 1, 1, 1, 1, 0, 0. For i1 that is 6/6 - 2/6 = 0.667.

Agree: own formulas; psych::alpha and tables; CTT::itemAnalysis.

Caught:

- total still contains the item (240 times the tolerance off)
- always 27%, whatever was asked for (130 times the tolerance off)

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

- proportion right for each item, among those who answered it: **1, 0.6, 0.5, 0.4** (within 0.001)
- correlation of i1 with the total of the other items: **missing** (within 0.001)

Difficulty is the proportion among those who answered: 3 of 5 for i2 and 2 of 5 for i4. The correlation of i1 does not exist, because everyone has the same score. It is missing, not 0, and not an error.

Agree: own formulas; psych::describe.

Caught:

- counts missing answers as wrong (100 times the tolerance off)
- drops people with a missing answer (150 times the tolerance off)
- gives 0 for the correlation (missing where a number belongs, or the other way round)

### To keep in mind

- Say whether the correlation is corrected. Without the correction it is too high, most of all in short tests.
- People with the same total score at the border of the groups make the index depend on the order of the data. Include all of them, or say how ties are broken.
- The share of 27% goes back to Kelley (1939), but not everyone agrees with it. A package must ask for the share, and not pick one silently.
- In achievement tests an omitted answer often counts as wrong. Do that only if the person asks for it.

### Decided

- **3. Should a missing answer count as wrong by default, or be left out?** It is left out.
- **4. Are 27% the right default for the upper and lower groups?** No. There is no default that everyone would agree to, so the person has to choose.

## Mantel-Haenszel DIF

People are matched on the total score, including the studied item. The common odds ratio is sum(A * D / N) / sum(B * C / N) over the scores, where A and B are the right and wrong answers of the reference group, C and D those of the focal group. ETS delta is -2.35 * log(odds ratio). The test has the continuity correction. All items count for the total score: no purification unless asked for.

[Data and code](mantel_haenszel_dif.R). Source: Mantel and Haenszel (1959), Journal of the National Cancer Institute. Holland and Thayer (1988), in Test Validity, edited by Wainer and Braun.

### Three items, by hand

Answer:

- Mantel-Haenszel common odds ratio of the item named studied, above 1 if the item is easier for the reference group: **2.8** (within 0.001)
- ETS delta of that item, negative if it is harder for the focal group: **-2.4196** (within 0.001)
- Mantel-Haenszel chi-squared of that item, with the continuity correction: **6.4414** (within 0.001)

Only scores 1 and 2 count. Score 1: reference 10 right and 20 wrong, focal 5 and 25. Score 2: 30 and 10 against 20 and 20. (10 * 25 / 60 + 30 * 20 / 80) / (20 * 5 / 60 + 10 * 20 / 80) = 11.667 / 4.167 = 2.8. Expected right answers of the reference group: 7.5 and 25, variances 2.8602 and 4.7468. (|40 - 32.5| - 0.5)^2 / 7.6070 = 6.4414. Without the correction of 0.5 it would be 7.3945.

Agree: own formulas; stats::mantelhaen.test; difR::difMH.

Caught:

- groups swapped (4,800 times the tolerance off)
- without matching (5,100 times the tolerance off)
- matching score without the item (4,600 times the tolerance off)
- no correction, without saying so (950 times the tolerance off)

### Groups of different ability, one item with DIF

Answer:

- Mantel-Haenszel common odds ratio of items i1 and i10, above 1 if the item is easier for the reference group: **2.562, 1.023** (within 0.01)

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

### Decided

- **5. Should the continuity correction be on by default?** Yes.
- **6. Should purification be on by default?** No.

## Logistic regression DIF

Three logistic models of the answer to one item: total score; score and group; score, group and their product. Twice the difference of the log-likelihoods tests uniform DIF (model 2 against 1), non-uniform DIF (3 against 2) or both (3 against 1, 2 degrees of freedom). The effect size is the difference in Nagelkerke's R squared, for both kinds together. By the limits of Jodoin and Gierl it is negligible (A) below 0.035 or if the test is not significant, moderate (B) below 0.07, and large (C) from there.

[Data and code](logistic_regression_dif.R). Source: Swaminathan and Rogers (1990), Journal of Educational Measurement. Jodoin and Gierl (2001), Applied Measurement in Education.

### Uniform DIF in item 1, non-uniform in item 2, none in item 3

Answer:

- likelihood ratio chi-squared for uniform DIF in items i1, i2 and i3: adding the group to the total score: **76.4705, 0.2164, 0.6842** (within 0.02)
- likelihood ratio chi-squared for non-uniform DIF in these items: adding the product of total score and group to both: **0.0237, 28.8844, 1.5395** (within 0.02)
- change in Nagelkerke's R squared for these items, for both kinds of DIF together: **0.0612, 0.0243, 0.0018** (within 0.001)
- size of DIF for these items by the limits of Jodoin and Gierl: 1 for negligible (A), 2 for moderate (B), 3 for large (C): **2, 1, 1** (within 0.5)

No calculation by hand: R itself, a maximum likelihood search written for this and difR agree to four digits. Large values are expected for the uniform test of i1 and the non-uniform test of i2 only.

Agree: stats::glm; own maximum likelihood; difR::difLogistic.

Caught:

- tests both kinds at once and calls it uniform (1,400 times the tolerance off)
- Wald tests, without saying so (310 times the tolerance off)
- no matching on ability (1,000 times the tolerance off)
- limits of Zumbo and Thomas (0.13 and 0.26) (2 times the tolerance off)

### A large difference

Answer:

- change in Nagelkerke's R squared for item i1, for both kinds of DIF together: **0.1612** (within 0.001)
- size of DIF for i1 by the limits of Jodoin and Gierl: 1 for negligible (A), 2 for moderate (B), 3 for large (C): **3** (within 0.5)

No calculation by hand: R itself and difR agree. The change is above 0.07, so the difference is large (C). By the limits of Zumbo and Thomas it would be moderate.

Agree: stats::glm; difR::difLogistic.

Caught:

- limits of Zumbo and Thomas (0.13 and 0.26) (2 times the tolerance off)
- R squared of Cox and Snell (45 times the tolerance off)

### To keep in mind

- Say which test is returned: uniform, non-uniform or both.
- With many people, tiny differences are significant. Report the change in R squared too.
- With non-uniform DIF, the test of uniform DIF alone can miss the item, as for i2 here.

### Decided

- **7. Which limits for the change in Nagelkerke's R squared should be the default?** 0.035 and 0.07, by Jodoin and Gierl.

## Number of factors by parallel analysis

Compare the eigenvalues of the correlations with those of random data of the same size, and count from the first one until one is not larger. Here: eigenvalues of all the variance (principal components, Horn's rule), and the 95th percentile of the random ones.

[Data and code](number_of_factors.R). Source: Horn (1965), Psychometrika.

### One trait, eight binary items, four data sets

Answer:

- number of factors by parallel analysis for each of the four data sets: **1, 1, 1, 1** (within 0.5)

The data were made with one trait.

Agree: own parallel analysis; psych::fa.parallel, components.

Caught:

- factor eigenvalues of tetrachoric correlations (4 times the tolerance off)
- counts all larger ones, not only the first ones (8 times the tolerance off)

### One weak trait, twenty items

Answer:

- number of factors by parallel analysis: **1** (within 0.5)

The data were made with one trait. Several eigenvalues are larger than 1 by chance alone.

Agree: own parallel analysis; psych::fa.parallel, components.

Caught:

- eigenvalues larger than 1 (6 times the tolerance off)

### Two traits that correlate 0.3, ordinal items

Answer:

- number of factors by parallel analysis: **2** (within 0.5)

The data were made with two traits.

Agree: own parallel analysis; psych::fa.parallel, components.

Caught:

- counts the first eigenvalue that is not larger too (2 times the tolerance off)

### To keep in mind

- For binary and ordinal items no rule is accepted by everyone. Name the rule, say that it is one of several, and show the eigenvalues next to the number.
- Comparing the eigenvalues of common factors, above all with tetrachoric correlations, often gives too many factors in binary data.
- Horn's rule can give too few when factors correlate highly or have few items.
- Results depend on random numbers. Near the border, two runs can differ.
- Eigenvalues larger than 1 is not parallel analysis and gives too many factors in long tests.

### Decided

- **8. Is Horn's rule on principal components the right default for binary and ordinal items?** Perhaps not, but there is no other strong candidate. It stays until a better one is found.

## Rasch model

The log odds of a right answer are ability minus difficulty. Difficulties are compared after setting their mean to 0. Estimation is marginal (ability is normal) unless asked otherwise.

[Data and code](rasch_model.R). Source: Rasch (1960), Probabilistic Models for Some Intelligence and Attainment Tests. Andersen (1970), Journal of the Royal Statistical Society B, on conditional estimation.

### Three items that fit the model perfectly

Answer:

- difficulty of each item, after subtracting their mean: **-0.6931, 0, 0.6931** (within 0.01)

Among people with one right answer, the chance that it is item i is exp(-b_i) divided by the sum over the items. Counts of 80, 40 and 20 therefore mean steps of log(2) = 0.6931. The groups with 0 and 3 and with 1 and 2 right answers are equally large, so a normal distribution of ability fits perfectly too.

Agree: eRm::RM (conditional); mirt (marginal); TAM::tam.mml (marginal).

Caught:

- joint estimation without correction (6.5 times the tolerance off)
- easiness instead of difficulty (140 times the tolerance off)
- log odds of the proportion right (22 times the tolerance off)

### A thousand people, ten items

Answer:

- difficulty of each item, after subtracting their mean: **-1.325, -1.173, -0.904, -0.314, -0.071, 0.11, 0.42, 0.692, 1.163, 1.402** (within 0.03)

No calculation by hand: the marginal estimates of mirt and TAM agree to 0.0001. Conditional estimates (eRm) differ by at most 0.005, so they pass too. All are within 0.18 of the true difficulties, as expected with a thousand people.

Agree: eRm::RM (conditional); mirt (marginal); TAM::tam.mml (marginal).

Caught:

- joint estimation without correction (5.3 times the tolerance off)
- divided by 1.7 (19 times the tolerance off)

### To keep in mind

- Programs fix the scale in different ways: the mean difficulty, the first item or the mean ability is 0. Compare only after setting the mean difficulty to 0.
- Some programs return easiness, which is difficulty with the sign changed.
- Joint maximum likelihood without a correction spreads the difficulties too far, by about k / (k - 1) for k items.
- People with no or all answers right have no finite maximum likelihood estimate of ability.

### Decided

- **9. Should conditional or marginal estimation be the default?** Marginal.

## Two-parameter logistic model

The probability of a right answer is 1 / (1 + exp(-a * (theta - b))), with discrimination a and difficulty b, and without the constant 1.7. Ability has mean 0 and standard deviation 1.

[Data and code](two_parameter_logistic.R). Source: Birnbaum (1968), in Statistical Theories of Mental Test Scores, by Lord and Novick.

### One item: probability and information

Answer:

- probability of a right answer at each ability: **0.0953, 0.5, 0.9047** (within 0.001)
- information of the item at each ability: **0.1941, 0.5625, 0.1941** (within 0.001)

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

- ability of each person by EAP, with a standard normal prior: **0.1545, 1.3549, -1.0727** (within 0.005)
- standard deviation of the posterior distribution of each person: **0.6577, 0.683, 0.756** (within 0.005)

The items have a = 1, 1.5, 0.8, 2 and b = -1, 0, 0.5, 1. EAP is the mean, and SD the standard deviation, of the ability given the answers, with a standard normal prior. The integrals were calculated numerically with integrate(). catR agrees.

Agree: own integration; catR::eapEst.

Caught:

- maximum likelihood (590 times the tolerance off)
- most likely value (MAP) called EAP (15 times the tolerance off)

### Two thousand people, eight items

Answer:

- discrimination of each item: **0.686, 0.992, 1.046, 1.185, 1.396, 1.758, 0.943, 1.414** (within 0.05)
- difficulty of each item, not the intercept: **-1.47, 0.869, -0.371, 0.485, 0.024, -0.959, 1.576, 0.812** (within 0.05)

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

### Decided

- **10. Should the constant 1.7 be left out by default?** Yes.

## Graded response model

The probability of answering in category k or higher is 1 / (1 + exp(-a * (theta - b_k))). A category's probability is the difference between two neighbours. The thresholds b_k rise with k. No constant 1.7. Categories of an item that nobody chose are merged: the others are renumbered without a gap, with a warning.

[Data and code](graded_response_model.R). Source: Samejima (1969), Psychometrika Monograph Supplement.

### Category probabilities of one item, by hand

Answer:

- probability of each of the four categories, from the lowest to the highest: **0.1419, 0.2125, 0.4142, 0.2315** (within 0.001)

The probabilities of category 1, 2 and 3 or higher are 1 / (1 + exp(-1.8)) = 0.8581, 1 / (1 + exp(-0.6)) = 0.6457 and 1 / (1 + exp(1.2)) = 0.2315. The differences are 0.1419, 0.2125, 0.4142 and 0.2315, together 1.

Agree: own formula; catR::Pi.

Caught:

- formula of the partial credit model (100 times the tolerance off)
- highest category first (200 times the tolerance off)
- with the constant 1.7 (210 times the tolerance off)

### Fifteen hundred people, five items with four categories

Answer:

- discrimination of each item: **0.94, 1.044, 1.384, 1.891, 1.079** (within 0.05)
- first threshold of each item: **-1.492, -1.277, -0.814, -0.975, -1.768** (within 0.05)
- second threshold of each item: **-0.007, 0.152, 0.366, -0.008, -0.348** (within 0.05)
- third threshold of each item: **1.433, 1.314, 1.289, 0.984, 1.158** (within 0.05)

No calculation by hand: mirt and ltm agree. All are within 0.16 of the true values, as expected with 1500 people.

Agree: mirt; ltm::grm.

Caught:

- generalized partial credit model (20 times the tolerance off)
- intercepts instead of thresholds (73 times the tolerance off)

### A category that nobody chose

Answer:

- discrimination of each item: **0.943, 1.02, 1.364, 1.911, 1.081** (within 0.05)
- first threshold of each item: **-1.488, -1.296, -0.822, -0.97, -1.765** (within 0.05)
- second threshold of each item: **-0.006, 0.159, 0.369, -0.008, -0.348** (within 0.05)
- third threshold of each item, and a missing value where an item has only two: **1.43, missing, 1.301, 0.98, 1.155** (within 0.05)
- and a warning

No calculation by hand: mirt and ltm agree after i2 is renumbered from 0, 1, 3 to 0, 1, 2. i2 then has two thresholds, close to its first two in the second case. The package has to warn.

Agree: renumbered, then mirt; renumbered, then ltm::grm.

Caught:

- renumbered without a warning (no warning)
- leaves a gap at the second threshold (missing where a number belongs, or the other way round)
- leaves out the item (missing where a number belongs, or the other way round)

### To keep in mind

- The graded response and the partial credit model give similar curves but other parameters. Do not compare thresholds between them.
- After categories are renumbered, the thresholds have new meanings. The warning has to name the items and the categories.
- The lowest category may be coded 0 or 1. Both must give the same result.

### Decided

- **11. Should empty categories be merged with a warning, or stop with an error?** Merged with a warning: the categories that were chosen are renumbered without a gap.

## Explanatory item response model for ordered answers

Partial credit model: the log odds of category k against k - 1 are ability plus a step k that all items share, plus the effects of person and item characteristics. Ability is normal around 0. Positive effects make higher answers more likely, as in lme4 and eirm. Items get no random effect unless asked for.

[Data and code](explanatory_irt.R). Source: Masters (1982), Psychometrika. De Boeck and Wilson (2004), Explanatory Item Response Models.

### One person and one item characteristic, three categories

Answer:

- effect of wording, positive if it makes higher answers more likely: **0.7059** (within 0.02)
- effect of group, positive if it makes higher answers more likely: **0.6028** (within 0.02)
- step from 0 to 1: the log odds of 1 against 0 when ability, group and wording are 0: **0.6086** (within 0.02)
- step from 1 to 2, in the same way: **-0.5389** (within 0.02)
- standard deviation of ability: **0.9704** (within 0.02)

No calculation by hand: a maximum likelihood search written for this and TAM agree to 0.0002. The effects are within 0.11 of the true values, as expected with 400 people.

Agree: own maximum likelihood; TAM::tam.mml with a design for the steps.

Caught:

- pairs of categories, without calling it an approximation (7.7 times the tolerance off)
- every item has steps of its own as well (35 times the tolerance off)
- cumulative instead of neighbouring categories (25 times the tolerance off)
- ignores that answers of a person belong together (49 times the tolerance off)
- effects on difficulty instead of easiness (68 times the tolerance off)

### The same data, with the approximation by pairs of categories

Answer:

- effect of wording, positive if it makes higher answers more likely: **0.6577** (within 0.025)
- effect of group, positive if it makes higher answers more likely: **0.5764** (within 0.025)
- step from 0 to 1: the log odds of 1 against 0 when ability, group and wording are 0: **0.5185** (within 0.025)
- step from 1 to 2, in the same way: **-0.4646** (within 0.025)
- standard deviation of ability: **0.8156** (within 0.025)

No calculation by hand: a maximum likelihood search written for this and lme4 agree to 0.0001. The faster calculation that lme4 uses by default (Laplace) differs by up to 0.021. All effects are smaller than in the first case, which has the full model.

Agree: own maximum likelihood; lme4::glmer; lme4::glmer with its default (Laplace).

Caught:

- effects on difficulty instead of easiness (53 times the tolerance off)
- steps compared with all lower categories (23 times the tolerance off)

### To keep in mind

- Pairs of neighbouring categories in a logistic mixed model are an approximation. A package that uses them has to say so in its documentation and with its results.
- If every item has steps of its own, an item characteristic explains nothing that is left. The model must do without them, or treat items as random.
- State the direction: here a positive effect means easier, or more agreement.
- Say which categories are compared: neighbouring ones (partial credit) or all lower against all higher ones (graded).
- Items never fit their characteristics perfectly. Without a random effect for items, the standard errors of item effects are too small.

### Decided

- **12. Pairs of neighbouring categories in a logistic mixed model give smaller effects than the full model. Do they count as right, as wrong, or as an approximation?** As an approximation that has to be named. The second case has its numbers.
- **13. Should items get a random effect by default?** No.
- **14. Should a positive effect mean an easier item?** Yes, if the model is estimated as in eirm or lme4.

