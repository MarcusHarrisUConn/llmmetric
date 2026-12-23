## R CMD check results

Checked across the following environments:

- **Local macOS (`aarch64-apple-darwin23`, R 4.6.1)**:
  - `_R_CHECK_FORCE_SUGGESTS_=false _R_CHECK_CRAN_INCOMING_REMOTE_=true _R_CHECK_LIMIT_CORES_=true R CMD check --as-cran` (including PDF manual, `README.md`/`NEWS.md` URI checks, and all 5 vignettes): **0 errors | 0 warnings | 1 note** (`New submission` only; plus optional local HTML Tidy / `V8` environment skip note).
- **GitHub Actions 5-platform CI matrix** (`windows-latest` release, `macos-latest` release, `ubuntu-latest` devel / release / oldrel-1): **0 errors | 0 warnings | 0 notes** across all 5 platforms.

## Test, Coverage, Spelling & URL Verification

- `devtools::test()`: all unit tests, branch-coverage tests, adversarial security tests, peer red-team regression tests (`test-peer-redteam.R`), v0.7.0 multi-rater IRR / budget optimizer / subgroup PPI++ / Shiny studio tests (`test-v070-features.R`), numerical edge-case tests, and Monte Carlo coverage proofs pass with 0 failures, 0 warnings, and 0 skips.
- `covr::package_coverage()`: > 90% line coverage across the package.
- `spelling::spell_check_package()`: 0 misspellings (domain terminology maintained in `inst/WORDLIST`).
- `urlchecker::url_check()`: 0 issues across source and built tarball (package, README, citation, and vignette URLs).
- Optional suggested packages (`shiny`, `bslib`) are strictly guarded via `rlang::check_installed()` and verified under `_R_CHECK_FORCE_SUGGESTS_=false`.
- All examples, tests, and 5 executable vignettes run completely offline without network access, write only to `tempdir()` with full cleanup, respect `<= 2` CPU cores, and leave global RNG/options state untouched via `withr::local_seed()` / `withr::with_seed()` (zero `.GlobalEnv` modifications).

## Downstream dependencies

This is a new submission (version 0.7.0); there are no reverse dependencies.
