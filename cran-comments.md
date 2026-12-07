## Test environments
* macos-latest (release), on GitHub, R 4.6.2
* windows-latest (release), on GitHub, R 4.6.2
* ubuntu-latest (devel), on GitHub, R-devel (2026-12-05 r91033)
* ubuntu-latest (release), on GitHub, R 4.6.2
* ubuntu-latest (oldrel-1), on GitHub, R 4.5.3

## R CMD check results
0 errors | 0 warnings | 0 notes on all of the test environments above
(`R CMD check --as-cran --no-manual`).

## Change notes
This release (0.2.1) is a bug fix for the test ERROR currently shown on the CRAN check
results page for 0.2.0 (r-devel-linux-x86_64-fedora-gcc, and the M1mac additional issue).

- `initialize_startr()` passed its `packages` argument to `librarian::shelf()`, which uses
  non-standard evaluation. When `packages` was left at its default (`c()`, i.e. `NULL`),
  `librarian::shelf()` treated the bare symbol as a package name and tried to install a
  package literally called "packages". During checks this fell through to `BiocManager`,
  which errored on R-devel because of a Bioconductor/R version mismatch.
  `initialize_startr()` now only calls `librarian::shelf()` when there are packages to
  install, so the tests no longer attempt any package installation. A regression test
  has been added.

See NEWS.md for full details.
