# Changelog

## llmmetric 0.7.0

### New Features

- **Nominal, Ordinal, Interval, and Ratio Inter-Rater Reliability
  ([`irr_agreement()`](https://marcusharrisphd.com/llmmetric/reference/irr_agreement.md),
  [`autoplot.llm_irr_agreement()`](https://marcusharrisphd.com/llmmetric/reference/autoplot.llm_irr_agreement.md)):**
  Added a pure-R multi-rater agreement suite computing exact
  coincidence-matrix Krippendorff’s alpha across all four measurement
  scales with arbitrary missing raters, Gwet’s AC1 (nominal) and
  weighted AC2 (ordinal, interval, ratio) robust to the high-prevalence
  kappa paradox, pairwise percent agreement, Fleiss’s kappa on
  complete/balanced subsets, and optional
  [`withr::with_seed()`](https://withr.r-lib.org/reference/with_seed.html)
  item-cluster bootstrap confidence intervals.
- **Joint Cost-Reliability Budget Optimizer
  ([`optimize_coding_budget()`](https://marcusharrisphd.com/llmmetric/reference/optimize_coding_budget.md),
  [`autoplot.llm_budget_plan()`](https://marcusharrisphd.com/llmmetric/reference/autoplot.llm_budget_plan.md)):**
  Couples G-theory D-study reliability projections with PPI++ asymptotic
  variance to trace the Pareto frontier across
  `(n_prompts, n_models, n_human)` allocations under a fixed grant
  budget and recommend the allocation maximizing effective downstream
  sample size.
- **Subgroup PPI++ Mean Comparisons
  ([`ppi_compare_groups()`](https://marcusharrisphd.com/llmmetric/reference/ppi_compare_groups.md),
  [`autoplot.llm_ppi_subgroup()`](https://marcusharrisphd.com/llmmetric/reference/autoplot.llm_ppi_subgroup.md)):**
  Estimates group-stratified PPI / PPI++ means with group-specific
  rectifiers and optimal tuning weights alongside formal pairwise
  difference-in-means contrasts (with Welch-Satterthwaite small-sample
  df, Benjamini-Hochberg multiplicity adjustment, and an
  inverse-variance weighted omnibus Wald test) accounting for
  differential LLM bias across subgroups.
- **Interactive Psychometric AI & PPI++ Studio
  ([`llmmetric_app()`](https://marcusharrisphd.com/llmmetric/reference/llmmetric_app.md),
  [`run_llmmetric_app()`](https://marcusharrisphd.com/llmmetric/reference/run_llmmetric_app.md),
  `inst/shiny/app/app.R`):** Added an optional `bslib`/Shiny studio
  (`shiny` and `bslib` in `Suggests:` only, guarded via
  [`rlang::check_installed()`](https://rlang.r-lib.org/reference/is_installed.html))
  featuring a Gold/Amber/Indigo `zephyr` theme, prominent Light/Dark
  toggle with adaptive `ggplot2` plots, built-in `ema_coded` + CSV
  upload support, and four interactive tabs (G-Study & D-Study, PPI++
  vs. Naive Inference, Subgroup Fairness & DPF, and Budget & Sample-Size
  Planner).

------------------------------------------------------------------------

## llmmetric 0.6.0

### Ecosystem Branding, Live PDF CI & CRAN Finalization

- **Fail-Fast Live PDF Publishing (`.github/workflows/pkgdown.yaml`):**
  Added `r-lib/actions/setup-tinytex@v2` and fail-fast `R CMD Rd2pdf` +
  [`rmarkdown::render()`](https://pkgs.rstudio.com/rmarkdown/reference/render.html)
  build checks for `docs/llmmetric-manual.pdf` and
  `docs/llmmetric-guide.pdf` in the `pkgdown` deployment workflow so
  live PDF links never 404.
- **Hex Logo, Live CI Badges & Suite Cross-Links (`README.md`,
  `man/figures/logo.png`):** Added the `llmmetric` hex logo (integrated
  cleanly into `pkgdown`), live GitHub Actions (`R-CMD-check`,
  `pkgdown`) and MIT license badges, and the Quantitative Research Suite
  cross-reference table linking all six sibling packages.
- **CRAN Reviewer Metadata Polish (`DESCRIPTION`, `inst/CITATION`,
  `cran-comments.md`):** Expanded `Title` cleanly to
  `"Psychometric Validation for Large Language Model Coding"`, updated
  `inst/guides/llmmetric-guide.Rmd` and `inst/CITATION` for `0.6.0`, and
  verified zero URL issues (`urlchecker::url_check()`), zero spelling
  errors, \> 92% line coverage, and clean remote `--as-cran` checks.

------------------------------------------------------------------------

## llmmetric 0.5.2

- **CI Test Portability (`tests/testthat/test-schema-cache.R`):**
  Removed
  [`httr2::req_dry_run()`](https://httr2.r-lib.org/reference/req_dry_run.html)
  (which required undeclared `httpuv`) in favor of inspecting
  [`httr2::req_body_json()`](https://httr2.r-lib.org/reference/req_body.html)’s
  serialized payload directly via
  [`jsonlite::toJSON()`](https://rdrr.io/pkg/jsonlite/man/fromJSON.html).

------------------------------------------------------------------------

## llmmetric 0.5.1

### JSON Schema & Structured Output Fixes

- **Single-Field JSON Schema Array Serialization
  ([`as_json_schema()`](https://marcusharrisphd.com/llmmetric/reference/as_json_schema.md)):**
  Wrapped `required` and `enum` in `I(as.character(...))` so
  `httr2::req_body_json(..., auto_unbox = TRUE)` and
  `jsonlite::toJSON(..., auto_unbox = TRUE)` always serialize
  `"required": ["score"]` (and `"required": []` / `"enum": [...]`) as
  JSON arrays rather than bare strings when a schema has a single
  required field, fixing HTTP 400 rejections on live Ollama `/api/chat`
  and OpenAI Structured Outputs endpoints.

### Cross-Platform & Windows Compatibility Fixes

- **Windows Path & Symlink Containment (`is_symlink_path()`,
  `resolve_safe_cache_path()`,
  [`coding_cache()`](https://marcusharrisphd.com/llmmetric/reference/coding_cache.md)):**
  Added `canonical_path_key()` normalizing backslashes, trailing
  slashes, and Windows case-insensitive drive paths, plus a canonical
  [`normalizePath()`](https://rdrr.io/r/base/normalizePath.html)
  fallback in `is_symlink_path()` so Windows NTFS file symlinks (where
  [`Sys.readlink()`](https://rdrr.io/r/base/Sys.readlink.html) may
  return `""`) and trailing-slash symlink directories are detected
  reliably without false positives on Windows 8.3 short paths
  (`RUNNER~1`) or macOS `/var` temp directories. Also rejects symlinked
  `dir` upfront in `coding_cache("disk", dir = ...)`.
- **Cross-Platform Permissions & Atomic Writes
  (`restrict_file_permissions()`,
  [`cache_set()`](https://marcusharrisphd.com/llmmetric/reference/cache_operations.md),
  [`code_texts()`](https://marcusharrisphd.com/llmmetric/reference/code_texts.md)):**
  Applied `0600` file permissions (`use_umask = FALSE`) exclusively on
  POSIX platforms (avoiding Windows
  [`Sys.chmod()`](https://rdrr.io/r/base/files2.html) quirks), placed
  disk cache temporary files inside `dirname(path)`, and suppressed
  fallback [`file.rename()`](https://rdrr.io/r/base/files.html)
  overwrite warnings on Windows.
- **Portable Symlink Tests (`tests/testthat/test-peer-redteam.R`):**
  Isolated symlink security regression tests with an OS-availability
  guard ([`file.symlink()`](https://rdrr.io/r/base/files.html)),
  accepted both symlink-rejection and path-escape error messages across
  platforms, and added direct unit tests for Windows path
  canonicalization and symlinked checkpoints/cache directories.

------------------------------------------------------------------------

## llmmetric 0.5.0

### Security Hardening (Independent Peer Red-Team Audit Remediation)

- **Eliminated `cli` Glue Injection / RCE & Secret Exfiltration
  ([`backend_openai()`](https://marcusharrisphd.com/llmmetric/reference/backend_openai.md),
  [`backend_ollama()`](https://marcusharrisphd.com/llmmetric/reference/backend_ollama.md)):**
  Replaced dynamic [`paste0()`](https://rdrr.io/r/base/paste.html) error
  strings passed into
  [`cli::cli_abort()`](https://cli.r-lib.org/reference/cli_abort.html)
  with safe variable interpolation (`"{safe_msg}"`), eliminating
  arbitrary `{...}` glue execution and API-key exfiltration from
  adversarial HTTP/transport error bodies.
- **Single-Pass Prompt Template Rendering
  (`render_prompt_template()`):** Rewrote template substitution to scan
  placeholders exclusively in the original template string in a single
  pass, preventing untrusted text containing `{ssn}`, `{patient_name}`,
  or `{human_score}` from triggering second-order substitution of
  adjacent data-frame columns.
- **Sealed Custom HTTP Headers
  (`backend_openai(extra_headers = ...)`):** All `extra_headers` values
  are now stored inside the non-serialized session secret vault
  (`llm_redacted_secret`) and scrubbed from error messages alongside
  `api_key`.
- **Disk Cache & Checkpoint Hardening (`resolve_safe_cache_path()`,
  [`cache_set()`](https://marcusharrisphd.com/llmmetric/reference/cache_operations.md),
  [`code_texts()`](https://marcusharrisphd.com/llmmetric/reference/code_texts.md)):**
  Blocked symlink escapes in disk cache directories/entries and
  checkpoint files, enforced `0600` owner-only permissions on written
  cache/checkpoint files, ensured `keep_raw = FALSE` omits raw model
  outputs from persisted disk caches and checkpoints, rejected directory
  paths as `checkpoint_file`, and verified atomic write success.
- **Markdown/HTML & LaTeX Escaping
  ([`format_apa_table()`](https://marcusharrisphd.com/llmmetric/reference/format_apa_table.md)):**
  Escaped `|`, `<`, `>`, and newlines in Markdown tables (preventing
  column breakouts and raw HTML/XSS injection) and escaped `{`, `}`,
  `~`, `\`, and newlines cleanly in LaTeX tables.
- **Strict Untrusted JSON & IPv6 URL Validation
  (`extract_json_payload()`, `validate_endpoint_url()`):** Rejected
  multi-object payloads inside raw or fenced responses, prevented
  unmatched prose double quotes from breaking balanced JSON extraction,
  filtered `\x7f` DEL bytes, and enforced `[1, 65535]` port range
  validation on bracketed IPv6 hosts.

### Statistical Accuracy, Boundary Guards & Interop Improvements

- **Cross-Fitted Non-Linear Calibration
  ([`ppi_calibrated()`](https://marcusharrisphd.com/llmmetric/reference/ppi_calibrated.md)):**
  Replaced internal model-frame names with collision-proof identifiers
  (fixing overwrites when covariates are named `y` or `b_1`, and
  supporting non-syntactic column names), eliminated held-out `val_df`
  leakage into unlabeled predictions by determining active fold
  covariates strictly from training folds, and added upfront domain
  validation for `calibrator = "logistic"` and canonical GLM families.
- **Horvitz-Thompson Positivity & Effective Sample Size
  ([`select_validation_sample()`](https://marcusharrisphd.com/llmmetric/reference/select_validation_sample.md),
  [`ppi_mean()`](https://marcusharrisphd.com/llmmetric/reference/ppi_mean.md),
  [`ppi_lm()`](https://marcusharrisphd.com/llmmetric/reference/ppi_lm.md)):**
  Enforced `n >= H` positivity in stratified sampling (preventing
  $`\pi_i = 0`$ and `Inf` weights), rejected non-finite/zero weights
  across all corpus rows in IPW-PPI, and enforced Kish effective
  sample-size checks (`n_eff >= 2` / `n_eff > p`) with effective-df `t`
  inference to prevent zero-SE collapse under extreme weights.
- **Numeric Ordinal Ordering & IRR Guards
  ([`human_irr()`](https://marcusharrisphd.com/llmmetric/reference/human_irr.md),
  [`calibration_metrics()`](https://marcusharrisphd.com/llmmetric/reference/calibration_metrics.md)):**
  Fixed lexicographic sorting on numeric ordinal scales (e.g., `1:10`
  now sorts numerically rather than `"1", "10", "2", ...`), validated
  `>= 2` distinct active non-NA raters after `na.rm` filtering, and
  required `>= 2` overlapping multi-rated units in continuous
  [`human_irr()`](https://marcusharrisphd.com/llmmetric/reference/human_irr.md).
- **Proportion PPI & [`confint()`](https://rdrr.io/r/stats/confint.html)
  Parity
  ([`ppi_proportion()`](https://marcusharrisphd.com/llmmetric/reference/ppi_proportion.md)):**
  Prevented inverted clamped CIs (`pmin(pmax(..., 0), 1)` on both
  endpoints), validated continuous probability inputs in `[0, 1]`, and
  added `confint.llm_ppi_proportion()` honoring `simultaneous` and
  `clamp_ci`.
- **Calibrated `pred_map` Alignment & GLM Domain Checks
  ([`ppi_lm()`](https://marcusharrisphd.com/llmmetric/reference/ppi_lm.md),
  [`ppi_glm()`](https://marcusharrisphd.com/llmmetric/reference/ppi_glm.md)):**
  Jointly harmonized categorical factor levels across human labeled,
  surrogate labeled, and surrogate unlabeled splits by exact column
  name, and enforced `[0, 1]`
  ([`binomial()`](https://rdrr.io/r/stats/family.html)) and `>= 0`
  ([`poisson()`](https://rdrr.io/r/stats/family.html)) domain
  constraints.
- **Clustered & Multilevel Inference
  ([`ppi_clustered()`](https://marcusharrisphd.com/llmmetric/reference/ppi_clustered.md),
  [`ppi_lmer()`](https://marcusharrisphd.com/llmmetric/reference/ppi_lmer.md)):**
  Enforced `n > p`, aligned overlapping-cluster CR1 scaling and
  Welch-Satterthwaite effective cluster degrees of freedom (so
  `lambda = 0` matches `human_only` identically), and explicitly
  rejected unsupported multiple random-effect or random-slope formulas
  in
  [`ppi_lmer()`](https://marcusharrisphd.com/llmmetric/reference/ppi_lmer.md).
- **Schema, Drift, D-Study & Cross-Package Interop
  ([`validate_coded_output()`](https://marcusharrisphd.com/llmmetric/reference/validate_coded_output.md),
  [`check_drift()`](https://marcusharrisphd.com/llmmetric/reference/check_drift.md),
  [`d_study()`](https://marcusharrisphd.com/llmmetric/reference/d_study.md),
  [`g_study()`](https://marcusharrisphd.com/llmmetric/reference/g_study.md),
  [`backend_custom()`](https://marcusharrisphd.com/llmmetric/reference/backend_custom.md)):**
  Accepted `NA_character_` on `nullable = TRUE` fields and native R
  `factor` values under default `coerce = FALSE`; added upfront
  `na.rm = FALSE` error in
  [`check_drift()`](https://marcusharrisphd.com/llmmetric/reference/check_drift.md)
  and [`is.finite()`](https://rdrr.io/r/base/is.finite.html) checks on
  [`d_study()`](https://marcusharrisphd.com/llmmetric/reference/d_study.md)
  `grid`/`costs`; expanded `g_study(facets = NULL)` auto-detection to
  include `prompt_id`, `seed`, and `pass_id` (seamless
  `airgapllm::consensus_passes()` interop); and stripped dot-prefixed
  metadata columns from 1-row data frames returned by
  [`backend_custom()`](https://marcusharrisphd.com/llmmetric/reference/backend_custom.md).

------------------------------------------------------------------------

## llmmetric 0.4.0

### New Features

- **Stratified & Active Validation Sampling
  ([`select_validation_sample()`](https://marcusharrisphd.com/llmmetric/reference/select_validation_sample.md)):**
  Draws reproducible human-validation subsets under simple random
  (`"simple"`), subgroup-stratified (`"stratified"` with
  `"proportional"`, `"equal"`, or `"neyman"` allocation), score-based
  Neyman (`"neyman"`), score-quantile (`"quantile"`), and whole-cluster
  (`"cluster"`) designs, returning exact inclusion probabilities
  $`\pi_i \in (0, 1]`$ and Horvitz-Thompson weights $`w_i = 1 / \pi_i`$
  without mutating global `.Random.seed`.
- **Horvitz-Thompson Active / IPW-PPI
  ([`ppi_mean()`](https://marcusharrisphd.com/llmmetric/reference/ppi_mean.md),
  [`ppi_lm()`](https://marcusharrisphd.com/llmmetric/reference/ppi_lm.md)):**
  Added `weights` and `inclusion_prob` parameters implementing exact
  Active/IPW-PPI++ (Zrnic & Candès, 2024) with Hájek weight
  normalization, optimal IPW power-tuning
  $`\hat{\lambda}^*_{\text{IPW}}`$, and valid IPW sandwich SEs,
  preserving nominal ~95% CI coverage under unequal-probability
  stratified validation sampling (verified via Monte Carlo simulation
  tests).
- **Cross-Fitted Non-Linear Calibration
  ([`ppi_calibrated()`](https://marcusharrisphd.com/llmmetric/reference/ppi_calibrated.md)):**
  Handles ceiling/floor compression, S-curve saturation, and
  covariate-dependent non-linear LLM distortion via strict $`K`$-fold
  cross-fitted natural cubic splines
  ([`splines::ns()`](https://rdrr.io/r/splines/ns.html)), polynomial
  bases, logistic splines, or custom R calibration functions, with
  fold-weighted unlabeled aggregation, out-of-fold calibration
  diagnostics (`$calibration_diagnostics`), and 4-way
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  &
  [`format_apa_table()`](https://marcusharrisphd.com/llmmetric/reference/format_apa_table.md)
  comparisons (`ppi++_calibrated`, `ppi++_uncalibrated`, `human_only`,
  `naive_llm`).
- **Custom R Callable Backend Adapter
  ([`backend_custom()`](https://marcusharrisphd.com/llmmetric/reference/backend_custom.md)):**
  Zero-dependency adapter wrapping any local R function `fn(request)`
  (e.g., offline `airgapllm` pipelines, local Python/C++ model wrappers,
  or custom scorers) directly into
  [`code_texts()`](https://marcusharrisphd.com/llmmetric/reference/code_texts.md)
  with full JSON schema validation, retry handling, content-addressed
  caching, and resumable checkpointing.

### Bug Fixes & Coverage Hardening

- **`covr`-Driven Latent Bug Audit:** Drove overall line coverage from
  83.9% to \> 92% via targeted branch tests and fixed three latent
  edge-case bugs uncovered during the audit:
  - Fixed polynomial basis formula construction in
    `dpf_test(poly_degree >= 2)` where `I(t_c^1)` collided with
    `t_c:group` interaction terms, causing `NA` conditional slopes.
  - Preserved column/row `dimnames` across SVD pseudo-inverse fallbacks
    in `safe_solve()` and `vcov_cluster_fit()`.
  - Added constant-outcome early-return protection in
    `fit_prompt_group_interaction()` to prevent spurious `summary.lm`
    warnings on zero-variance ratings.

### Documentation & Vignettes

- Added 5th executable vignette: `stratified-and-nonlinear-ppi` covering
  [`select_validation_sample()`](https://marcusharrisphd.com/llmmetric/reference/select_validation_sample.md),
  active IPW-PPI,
  [`ppi_calibrated()`](https://marcusharrisphd.com/llmmetric/reference/ppi_calibrated.md),
  and
  [`backend_custom()`](https://marcusharrisphd.com/llmmetric/reference/backend_custom.md).
- Updated the standalone Psychometric AI & PPI Methods Guide
  (`docs/llmmetric-guide.pdf`) and `pkgdown` reference site for version
  `0.4.0`.

------------------------------------------------------------------------

## llmmetric 0.3.0

### New Features & Workflow Hardening

- **Categorical & Multi-Class Prevalence PPI
  ([`ppi_proportion()`](https://marcusharrisphd.com/llmmetric/reference/ppi_proportion.md)):**
  Estimates population class prevalences with per-category optimal PPI++
  weights, full joint $`K \times K`$ covariance matrices, marginal or
  Bonferroni-adjusted simultaneous confidence intervals, and support for
  discrete labels, binary probabilities, or multi-class
  predicted-probability columns.
- **Human Inter-Rater Reliability Ceiling
  ([`human_irr()`](https://marcusharrisphd.com/llmmetric/reference/human_irr.md) +
  [`autoplot.llm_human_irr()`](https://marcusharrisphd.com/llmmetric/reference/autoplot.llm_human_irr.md)):**
  Computes human-vs-human reliability across two or more annotators in
  wide or long format (continuous $`\mathrm{ICC}(A,1)`$,
  $`\mathrm{ICC}(A,k)`$, $`\mathrm{ICC}(C,1)`$, $`\mathrm{ICC}(C,k)`$
  with automatic REML handling for unbalanced ratings, pairwise
  $`r/\rho`$/RMSE, plus categorical/ordinal percent agreement, Cohen’s
  $`\kappa`$, Fleiss’s $`\kappa`$ with analytic SE/CI, and multi-rater
  Krippendorff’s $`\alpha`$) and benchmarks LLM calibration directly
  against the human ceiling.
- **Resumable Checkpointed Batch Coding
  ([`code_texts()`](https://marcusharrisphd.com/llmmetric/reference/code_texts.md)):**
  Added atomic `checkpoint_file` persistence (`checkpoint_every`) and
  `on_error = c("warn_na", "stop")` partial-failure recovery reporting
  `$failed_indices`, `$failed_units`, and `$resumed_count`, ensuring
  mid-batch API rate limits or timeouts never discard completed cells.
- **Publication-Ready APA Tables
  ([`format_apa_table()`](https://marcusharrisphd.com/llmmetric/reference/format_apa_table.md)):**
  Formats Markdown, tibble, and LaTeX `booktabs` APA 7th-edition
  comparison tables contrasting Naive LLM, Human-Only, and PPI / PPI++
  estimates, SEs, 95% CIs, APA-formatted p-values, and
  variance-reduction gains (plus support for
  [`g_study()`](https://marcusharrisphd.com/llmmetric/reference/g_study.md),
  [`dpf_test()`](https://marcusharrisphd.com/llmmetric/reference/dpf_test.md),
  and
  [`human_irr()`](https://marcusharrisphd.com/llmmetric/reference/human_irr.md)).
- **Complex Formula & Factor-Level Alignment:** Hardened
  `build_ppi_model_matrices()` for interaction formulas
  (`y ~ x1 * x2 + factor(group) + I(x1^2)`), automatic factor/character
  alignment across labeled and unlabeled splits, clear warnings when
  unlabeled data contain unseen factor levels, and actionable errors on
  single-level constant factor predictors.

### Documentation, Vignettes & CRAN Readiness

- Expanded to 4 executable vignettes: `getting-started`,
  `ppi-coverage-proof`, `dpf-and-fairness`, and
  `designing-validation-studies`.
- Added `inst/CITATION`, runnable
  `inst/examples/ema_psychometric_workflow.R`,
  `inst/guides/llmmetric-guide.Rmd`, `inst/WORDLIST`,
  `cran-comments.md`, `_pkgdown.yml`, and GitHub Actions workflows
  (`.github/workflows/R-CMD-check.yaml`,
  `.github/workflows/pkgdown.yaml`).
- Verified 0 misspellings via `spelling::spell_check_package()` and
  `0 errors | 0 warnings | 0 notes` under full `R CMD check` (including
  PDF manual) and `--as-cran`.

------------------------------------------------------------------------

## llmmetric 0.2.0

### Security Hardening

- Added centralized `R/security.R` and `R/validate.R` modules and
  documented full red-team audit findings in `SECURITY.md`.
- **URL & Header Hardening:**
  [`backend_openai()`](https://marcusharrisphd.com/llmmetric/reference/backend_openai.md)
  and
  [`backend_ollama()`](https://marcusharrisphd.com/llmmetric/reference/backend_ollama.md)
  strictly enforce `http://`/`https://` schemes, valid hosts/ports, zero
  control/whitespace characters, zero embedded URL credentials
  (`user:pass@`), and CRLF-safe HTTP headers.
- **Zero-Leak API Secret Vault:**
  [`backend_openai()`](https://marcusharrisphd.com/llmmetric/reference/backend_openai.md)
  stores API keys in a non-serialized session-scoped internal vault
  (`llm_redacted_secret`). Raw keys never appear in
  [`print()`](https://rdrr.io/r/base/print.html),
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`str()`](https://rdrr.io/r/utils/str.html),
  [`dput()`](https://rdrr.io/r/base/dput.html),
  [`saveRDS()`](https://rdrr.io/r/base/readRDS.html) files,
  [`cache_key()`](https://marcusharrisphd.com/llmmetric/reference/cache_key.md),
  or error messages (`redact_secrets()` scrubs keys and Bearer tokens).
- **Bounded Responses & Jittered Backoff:** Added configurable
  `max_response_bytes` enforcement (default 1 MiB) and bounded jittered
  exponential backoff (without mutating `.Random.seed`).
- **Hardened Untrusted JSON Extraction:**
  [`validate_coded_output()`](https://marcusharrisphd.com/llmmetric/reference/validate_coded_output.md)
  rejects duplicate JSON keys (key-smuggling defense), ambiguous
  multi-block/multi-object prompt-injected payloads, oversized
  responses, control bytes, non-finite numeric strings (`"NaN"`,
  `"Inf"`, `"-Infinity"`), and unsafe numeric magnitudes, while cleanly
  extracting single unambiguous fenced or prose-wrapped JSON objects.
- **Atomic & Integrity-Checked Disk Cache:** `coding_cache("disk")`
  strictly rejects path traversal keys, writes atomically via
  temp-file + [`file.rename()`](https://rdrr.io/r/base/files.html),
  wraps entries in a SHA-256 checksummed integrity envelope, and
  automatically evicts corrupted or tampered cache files cleanly
  (tracked via `cache_stats()$evictions`).

### New Features

- Added exported validation sample-size and power planners
  [`ppi_sample_size()`](https://marcusharrisphd.com/llmmetric/reference/ppi_sample_size.md)
  and
  [`ppi_power()`](https://marcusharrisphd.com/llmmetric/reference/ppi_power.md),
  plus
  [`autoplot.llm_ppi_power()`](https://marcusharrisphd.com/llmmetric/reference/autoplot.llm_ppi_power.md),
  enabling researchers to size human validation subsets for target
  standard errors or two-sided statistical power from either direct
  `(sd, r)` parameters or pilot `llm_ppi` / `llm_calibration` objects.

### Statistical & Numerical Accuracy Fixes

- **Collinearity / Rank Deficiency:**
  [`ppi_lm()`](https://marcusharrisphd.com/llmmetric/reference/ppi_lm.md),
  [`ppi_glm()`](https://marcusharrisphd.com/llmmetric/reference/ppi_glm.md),
  [`ppi_clustered()`](https://marcusharrisphd.com/llmmetric/reference/ppi_clustered.md),
  and
  [`ppi_lmer()`](https://marcusharrisphd.com/llmmetric/reference/ppi_lmer.md)
  detect rank-deficient design matrices via QR pivoting, warn clearly,
  drop aliased columns during fitting, and return `NA` for aliased terms
  while preserving exact estimates and valid SEs for all identifiable
  parameters.
- **Binomial GLM Separation Protection:**
  [`ppi_glm()`](https://marcusharrisphd.com/llmmetric/reference/ppi_glm.md)
  caps Newton steps, detects quasi-complete separation / Hessian
  collapse (`separation_detected = TRUE`), emits a clear diagnostic
  warning, and prevents artificial sandwich SE collapse.
- **Optimal Power-Tuning Robustness:**
  [`ppi_mean()`](https://marcusharrisphd.com/llmmetric/reference/ppi_mean.md),
  [`ppi_lm()`](https://marcusharrisphd.com/llmmetric/reference/ppi_lm.md),
  [`ppi_glm()`](https://marcusharrisphd.com/llmmetric/reference/ppi_glm.md),
  and
  [`ppi_lmer()`](https://marcusharrisphd.com/llmmetric/reference/ppi_lmer.md)
  compute optimal $`\hat{\lambda}^*`$ using the exact separate-sample
  denominator `V_tilde_L + (n/N) * V_tilde_U`, remaining finite and
  well-behaved under constant, zero-variance, heteroskedastic, or
  perfect LLM predictions.
- **Small Validation Sample Guard:** Added finite-sample `t` reference
  degrees of freedom and informative diagnostic warnings when labeled
  validation size `n` is small.
- **Constant/Zero-Variance Psychometric Guards:**
  [`g_study()`](https://marcusharrisphd.com/llmmetric/reference/g_study.md),
  [`d_study()`](https://marcusharrisphd.com/llmmetric/reference/d_study.md),
  [`calibration_metrics()`](https://marcusharrisphd.com/llmmetric/reference/calibration_metrics.md),
  [`check_drift()`](https://marcusharrisphd.com/llmmetric/reference/check_drift.md),
  and
  [`dpf_test()`](https://marcusharrisphd.com/llmmetric/reference/dpf_test.md)
  now handle constant zero-variance ratings and single-class categorical
  ratings cleanly without fabricating numerical-dust reliability or
  emitting spurious `lm` warnings.

------------------------------------------------------------------------

## llmmetric 0.1.0

- Initial CRAN-grade release of `llmmetric`:
  - Multi-facet structured coding engine
    ([`coding_schema()`](https://marcusharrisphd.com/llmmetric/reference/coding_schema.md),
    [`coding_design()`](https://marcusharrisphd.com/llmmetric/reference/coding_design.md),
    [`code_texts()`](https://marcusharrisphd.com/llmmetric/reference/code_texts.md),
    [`aggregate_scores()`](https://marcusharrisphd.com/llmmetric/reference/aggregate_scores.md),
    [`coding_cache()`](https://marcusharrisphd.com/llmmetric/reference/coding_cache.md),
    [`backend_mock()`](https://marcusharrisphd.com/llmmetric/reference/backend_mock.md),
    [`backend_openai()`](https://marcusharrisphd.com/llmmetric/reference/backend_openai.md),
    [`backend_ollama()`](https://marcusharrisphd.com/llmmetric/reference/backend_ollama.md),
    [`simulate_coding_study()`](https://marcusharrisphd.com/llmmetric/reference/simulate_coding_study.md)).
  - LLM Psychometrics & Generalizability Suite
    ([`g_study()`](https://marcusharrisphd.com/llmmetric/reference/g_study.md),
    [`d_study()`](https://marcusharrisphd.com/llmmetric/reference/d_study.md),
    [`calibration_metrics()`](https://marcusharrisphd.com/llmmetric/reference/calibration_metrics.md),
    [`check_drift()`](https://marcusharrisphd.com/llmmetric/reference/check_drift.md)).
  - Differential Prompt Functioning & Fairness Diagnostics
    ([`dpf_test()`](https://marcusharrisphd.com/llmmetric/reference/dpf_test.md)).
  - Error-Corrected Downstream Inference
    ([`ppi_mean()`](https://marcusharrisphd.com/llmmetric/reference/ppi_mean.md),
    [`ppi_lm()`](https://marcusharrisphd.com/llmmetric/reference/ppi_lm.md),
    [`ppi_glm()`](https://marcusharrisphd.com/llmmetric/reference/ppi_glm.md),
    [`ppi_clustered()`](https://marcusharrisphd.com/llmmetric/reference/ppi_clustered.md),
    [`ppi_lmer()`](https://marcusharrisphd.com/llmmetric/reference/ppi_lmer.md)).
  - Publication-ready
    [`ggplot2::autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
    S3 methods, built-in `ema_coded` dataset, and Monte Carlo coverage
    proof vignette.
