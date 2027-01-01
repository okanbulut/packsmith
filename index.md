R packages, made to order

Describe a psychometric analysis in plain language, and packsmith builds
a customized package on demand. It reuses what fits from 587 packages on
CRAN, writes the rest, and checks the numbers.

![packsmith](logo.svg)

## You say what you want

``` r

make_package("Flag careless survey respondents using long-string,
              Mahalanobis distance and response time, with a plot")
```

## You see a plan before anything is written

This is part of the plan packsmith made for that request:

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

Say yes, ask for changes, or stop.

## Two minutes later you have a package

![Three panels showing each respondent's longest response run, squared
Mahalanobis distance and completion time, with cutoffs as dashed lines
and flagged respondents in red](survey-vigil.png)

Drawn by the package from that request, on simulated answers from 200
people. Flagged respondents are red. It caught all 12 who answered
carelessly, and also flagged 3 who did not.

Every function comes with help pages, tests and a label that says how
far its numbers were confirmed:

- `flag_responses()` matched agrees with an independent existing
  function
- `plot_flags()` recovered finds the known answers

[How numbers are
checked](https://www.okanbulut.com/packsmith/articles/checks.md)
explains the labels.
[Tests](https://www.okanbulut.com/packsmith/articles/tests.md) shows how
often they were right.

## You keep it or drop it

``` r

try_package("SurveyVigil")    # use it without installing it
keep_package("SurveyVigil")   # install it, and let later packages build on it
drop_package("SurveyVigil")   # delete it
```

## Install

``` r

install.packages("remotes")
remotes::install_github("okanbulut/packsmith")
```

[Get started](https://www.okanbulut.com/packsmith/articles/start.md)
takes you from there to your first package. Building the knowledge base
is free. Making a package needs an AI model and cost 3 to 19 cents in
our tests.

This is an early version. [Help test
it](https://www.okanbulut.com/packsmith/articles/testers.md) with a
request of your own.
