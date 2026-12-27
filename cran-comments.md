## R CMD check results

0 errors | 0 warnings | 0 notes

* This is a new CRAN submission.

## Test environments

* Local / Linux: Ubuntu 24.04, R 4.3.3
* GitHub Actions:
  * ubuntu-latest (R-devel, R-release, R-oldrel-1)
  * macos-latest (R-release)
  * windows-latest (R-release)
* win-builder (R-devel) — run `devtools::check_win_devel()` before uploading

## Notes for CRAN reviewers

* `ggplot2` is listed in `Depends` rather than `Imports`, and `ggsaveR::ggsave()`
  intentionally masks `ggplot2::ggsave()`. The sole purpose of `ggsaveR` is to
  act as a drop-in replacement for `ggplot2::ggsave()` configured via global
  options so existing analysis scripts require no changes; attaching `ggplot2`
  ensures that `ggsaveR::ggsave()` remains active regardless of the order in
  which `library(ggplot2)` and `library(ggsaveR)` are called. With no `ggsaveR.*`
  options set, `ggsaveR::ggsave()` behaves like `ggplot2::ggsave()`.
