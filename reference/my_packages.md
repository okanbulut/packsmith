# The packages you have made

The packages you have made

## Usage

``` r
my_packages()
```

## Value

A data frame with each package's `name`, `title`, `status` (`draft`,
`kept`, or `unfinished` if the build was stopped), the `evidence` behind
each function's numbers, when it was `created`, and its `version`. A
kept package with a changed version that you have not kept yet is listed
twice. See
[`make_package()`](https://www.okanbulut.com/packsmith/reference/make_package.md)
for what the evidence labels mean.
