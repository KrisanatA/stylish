## Test environments

* local macOS (aarch64), R 4.6.1
* GitHub Actions:
  * macOS-latest (release)
  * windows-latest (release)
  * ubuntu-latest (devel, release, oldrel-1)

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Notes

The macOS builder (mac.r-project.org) failed at "checking package
dependencies", listing every dependency (cli, pillar, rlang, S7, tibble,
vctrs) as not available, although all have current macOS binaries on
CRAN. The GitHub Actions macOS check passes.
