## R CMD check results

Checked across the following environments:

- **Local macOS (`aarch64-apple-darwin23`, R 4.6.1)**:
  - `rcmdcheck::rcmdcheck()` (full check including PDF manual and all 5 vignettes): **0 errors | 0 warnings | 0 notes**.
  - `rcmdcheck::rcmdcheck(args = c("--no-manual", "--as-cran"), env = c("_R_CHECK_CRAN_INCOMING_REMOTE_" = "true", "_R_CHECK_LIMIT_CORES_" = "true"))`: **0 errors | 0 warnings | 1 note** (`New submission` only).
- **GitHub Actions 5-platform CI matrix** (`windows-latest` release, `macos-latest` release, `ubuntu-latest` devel / release / oldrel-1): **0 errors | 0 warnings | 0 notes** across all 5 platforms.

## Test, Coverage, Spelling & URL Verification

- `devtools::test()`: all 734 unit tests, branch-coverage tests, adversarial security tests, peer red-team regression tests (`test-peer-redteam.R`), numerical edge-case tests, and Monte Carlo coverage proofs (standard PPI++, clustered/multilevel PPI++, active Horvitz-Thompson IPW-PPI++, and cross-fitted non-linear calibration) pass with 0 failures, 0 warnings, and 0 skips on macOS, Ubuntu (`devel`, `release`, `oldrel-1`), and Windows (`release`).
- `covr::package_coverage()`: > 92% line coverage across the package.
- `spelling::spell_check_package()`: 0 misspellings (domain terminology maintained in `inst/WORDLIST`).
- `urlchecker::url_check()`: 0 issues (PASS across all package, README, citation, and vignette URLs).
- All examples, tests, and 5 executable vignettes run completely offline without network access, write only to `tempdir()` with full cleanup, respect `<= 2` CPU cores, and leave global RNG/options state untouched.

## Downstream dependencies

This is a new submission (version 0.6.0); there are no reverse dependencies.
