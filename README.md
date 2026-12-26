# packsmith

Describe the analysis you need and get a tested R package, built on what
psychometric packages on CRAN already do.

> `packsmith` is a working name, and this is an early version.

## The knowledge base

| | |
|---|---|
| CRAN packages indexed | 26,204 |
| Psychometric packages read in full | 587 |
| Help topics | 20,058 (15,100 document functions) |
| Psychometric methods | 119 in 17 areas |
| Links between functions and methods | about 11,400 |
| File size | 120 MB |
| Time to build | under 2 minutes |

Measured on 2026-12-26. On 22 test questions with known good answers, a right
answer was in the top 10 for 21. Run `data-raw/search-check.R` to repeat this.

```r
packsmith::kb_build()   # once; needs internet, no AI key
packsmith::kb_search("differential item functioning")
```
