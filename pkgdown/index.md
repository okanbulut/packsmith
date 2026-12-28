<div class="opening">
<div>
<div class="headline" role="heading" aria-level="1">R packages, made to order</div>
<p>Describe a psychometric analysis in plain language, and packsmith builds a customized package on demand. It reuses what fits from 587 packages on CRAN, writes the rest, and checks the numbers.</p>
</div>
<div id="smith"><img src="logo.svg" alt="packsmith"></div>
</div>
<script src="smith.js" defer></script>

## You say what you want

```r
make_package("Flag careless survey respondents using long-string,
              Mahalanobis distance and response time, with a plot")
```

## You see a plan before anything is written

This is part of the plan packsmith made for that request:

```
Reusing:
  careless::longstring (for flag_responses())
  stats::mahalanobis (for flag_responses())
  ...
Writing:
  flag_responses(): Flag respondents using their longest
      identical-response run, squared Mahalanobis distance, and
      completion time. Long strings depend on item order; Mahalanobis
      flags assume numeric items and an approximately
      multivariate-normal response distribution ...
Missing data:
  flag_responses(): Missing responses break long strings; a row with no
      observed responses has an NA long-string index ...
Checked by:
  flag_responses(): compared with psych::outlier() ...
```

Say yes, ask for changes, or stop.

## Two minutes later you have a package

<figure class="made">
<img src="survey-vigil.png" alt="Three panels showing each respondent's longest response run, squared Mahalanobis distance and completion time, with cutoffs as dashed lines and flagged respondents in red">
<figcaption>Drawn by the package from that request, on simulated answers from 200 people. Flagged respondents are red. It caught all 12 who answered carelessly, and also flagged 3 who did not.</figcaption>
</figure>

Every function comes with help pages, tests and a label that says how far its
numbers were confirmed:

<ul class="results">
<li><code>flag_responses()</code> <span class="evidence matched">matched</span> agrees with an independent existing function</li>
<li><code>plot_flags()</code> <span class="evidence recovered">recovered</span> finds the known answers</li>
</ul>

[How numbers are checked](articles/checks.html) explains the labels.
[Tests](articles/tests.html) shows how often they were right.

## You keep it or drop it

```r
try_package("SurveyVigil")    # use it without installing it
keep_package("SurveyVigil")   # install it, and let later packages build on it
drop_package("SurveyVigil")   # delete it
```

## Install

```r
install.packages("remotes")
remotes::install_github("okanbulut/packsmith")
```

[Get started](articles/start.html) takes you from there to your first package.
Building the knowledge base is free. Making a package needs an AI model and cost
3 to 19 cents in our tests.

This is an early version. [Help test it](articles/testers.html) with a request of
your own.
