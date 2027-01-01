# Build the psychometric knowledge base

Reads CRAN's package index and the help pages of every psychometric
package, links functions to the psychometric methods they implement, and
stores the result in one file. Needs internet access, but no AI key. Run
it again at any time to refresh; packages you kept are carried over.

## Usage

``` r
kb_build(path = kb_path())
```

## Arguments

- path:

  Where to store the knowledge base.

## Value

The path, invisibly.

## Details

The file also holds what every CRAN package needs: other packages, the
version of R, and programs such as JAGS. Which functions other packages
call comes with packsmith, because reading the source code of thousands
of packages takes long.

## Examples

``` r
if (FALSE) { # \dontrun{
kb_build()
kb_search("differential item functioning")
} # }
```
