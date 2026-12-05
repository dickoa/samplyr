## R CMD check results

0 errors | 0 warnings | 1 note

* checking CRAN incoming feasibility ... NOTE
  New submission

  The same NOTE reports the `BugReports` URL as possibly invalid and
  suggests appending `/issues` to it. The package is hosted on GitLab,
  whose issue tracker is served at `/-/work_items`. The suggested path is
  the GitHub convention and is not one GitLab serves. The URL is correct
  as given.

  The README links its CRAN badge to
  `https://CRAN.R-project.org/package=samplyr`, which returns 404 until
  the package is published.

  The NOTE also lists possibly misspelled words in DESCRIPTION. All are
  correct: Burkina Faso is a country, Deville and Tille (spelled with an
  acute accent in DESCRIPTION) are the authors of the balanced-sampling
  method the package implements, and "composable" is used in its ordinary
  sense.

## Test environments

* Local: Arch Linux, R 4.6.2 Patched (2026-10-30 r90804)
* GitLab CI: rocker/r-ver (R-release), rocker/r-devel (R-devel)
* GitHub Actions: macOS-latest (R-release)
* GitHub Actions: windows-latest (R-release)
* GitHub Actions: ubuntu-latest (R-release, R-devel, R-oldrel-1)

## Dependencies

`samplyr` imports `sondage` (selection algorithms) and `svyplan` (sample
size and precision planning). It requires `sondage (>= 0.17.0)` and
`svyplan (>= 0.30.0)`.

## Downstream dependencies

None (new package).
