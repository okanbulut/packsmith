# Try, keep or drop a package you made

`try_package()` loads a draft so that you can use it, without adding it
to your R library. `keep_package()` installs it like any other package
and adds it to your knowledge base, so that later packages can build on
it. `drop_package()` deletes it. To go back to the version before a
change, use
[`undo_change()`](https://www.okanbulut.com/packsmith/reference/change_package.md)
instead.

## Usage

``` r
try_package(name)

keep_package(name, force = FALSE)

drop_package(name, ask = TRUE)
```

## Arguments

- name:

  The package's name, as shown by
  [`my_packages()`](https://www.okanbulut.com/packsmith/reference/my_packages.md).

- force:

  Keep the package even though a check failed.

- ask:

  Whether to ask before deleting a package that you kept, or one with
  earlier versions. Other drafts are dropped without asking.

## Value

The package's name, invisibly.

## Examples

``` r
if (FALSE) { # \dontrun{
try_package("carelessflags")
keep_package("carelessflags")
} # }
```
