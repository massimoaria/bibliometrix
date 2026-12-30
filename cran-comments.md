## Submission

This is a patch release (5.6.0 was published on 2026-11-30). It makes the package
work with the next major release of igraph (3.0.0), with which 5.6.0 fails
`R CMD check`, as reported by the igraph maintainers
(https://github.com/massimoaria/bibliometrix/issues/759), and it removes an import
deprecated in Matrix 1.7-7.

It also fixes the error in `biblioAnalysis()` that makes the CRAN checks of
bibliolatam fail.

## Test environments

* local macOS (arm64), R 4.6.2, with igraph 2.3.4 and with the development
  version of igraph (2.99.99.9064)
* win-builder, R-devel

## R CMD check results

0 errors | 0 warnings | 0 notes locally.

win-builder (R-devel) gives 1 NOTE about two possibly invalid URLs. Both are valid
and answer in a browser; the servers reject automated requests:

* https://api.crossref.org/works (status 429, Too Many Requests)
* https://www.cochranelibrary.com/ (status 419)

## Reverse dependencies

We checked the 5 reverse dependencies (bibliolatam, bibliometrixData,
dimensionsR, pubmedR, PWIR) with this version: no new problems. The tests of
bibliolatam, which fail with 5.6.0, now pass.
