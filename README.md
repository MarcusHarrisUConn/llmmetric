# llmmetric <a href="https://marcusharrisphd.com/llmmetric/"><img src="man/figures/logo.png" align="right" height="139" alt="llmmetric hex logo" /></a>

<!-- badges: start -->
[![R-CMD-check](https://github.com/MarcusHarrisUConn/llmmetric/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/MarcusHarrisUConn/llmmetric/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://github.com/MarcusHarrisUConn/llmmetric/actions/workflows/pkgdown.yaml/badge.svg)](https://github.com/MarcusHarrisUConn/llmmetric/actions/workflows/pkgdown.yaml)
[![License: MIT](https://img.shields.io/badge/License-MIT-264653.svg)](https://marcusharrisphd.com/llmmetric/LICENSE-text.html)
<!-- badges: end -->

> **Psychometric reliability, measurement invariance, and error-corrected statistical inference for LLM-coded research data in R.**

Researchers across psychology, education, sociology, management, and health sciences increasingly use large language models (LLMs) to code open-ended survey responses, therapy transcripts, interviews, and ecological momentary assessment (EMA) diaries into quantitative variables. Treating LLM outputs as error-free gold-standard measurements ignores prompt sensitivity, model drift, subgroup bias, and measurement error, invalidating standard errors, confidence intervals, and *p*-values in downstream analyses.

`llmmetric` bridges modern AI annotation pipelines and formal psychometric & statistical theory by treating **LLMs explicitly as fallible measurement instruments**.

---

## Core Capabilities

| Pillar | Functions | What It Solves |
| :--- | :--- | :--- |
| **1. Multi-Facet Structured Coding Engine** | `coding_schema()`, `schema_field()`, `as_json_schema()`, `validate_coded_output()`, `coding_cache()`, `coding_design()`, `code_texts()`, `aggregate_scores()`, `backend_openai()`, `backend_ollama()`, `backend_custom()`, `backend_mock()` | Reproducible crossed coding (`unit × prompt × model × temperature × replicate`) with strict hardened JSON validation, resumable atomic checkpointing (`checkpoint_file`), SHA-256 integrity-checked memory/disk caching, zero-leak credential handling, and pluggable cloud, local, custom R callable, or deterministic mock backends. |
| **2. LLM Psychometrics & Generalizability** | `g_study()`, `d_study()`, `calibration_metrics()`, `human_irr()`, `irr_agreement()`, `check_drift()` | Crossed multi-facet Generalizability Theory variance decomposition (REML & balanced ANOVA), $E\rho^2$ and $\Phi$ coefficients, cost-aware D-study reliability projections, calibration vs. human gold standards (ICC, CCC, $\kappa$, Krippendorff's $\alpha$), human inter-rater reliability ceilings, multi-rater nominal/ordinal/interval/ratio agreement (Krippendorff's $\alpha$, Gwet's AC1/AC2, Fleiss's $\kappa$ with bootstrap CIs), and temporal/version drift testing. |
| **3. Differential Prompt Functioning (DPF)** | `dpf_test()`, `ppi_compare_groups()` | Uniform and non-uniform subgroup measurement invariance tests conditional on human gold standards (OLS & logistic DIF frameworks), unit-clustered sandwich inference, per-prompt FDR screening, `prompt × group` interaction tests, and group-stratified PPI++ subgroup mean comparisons. |
| **4. Error-Corrected Inference & Planning** | `select_validation_sample()`, `ppi_mean()`, `ppi_proportion()`, `ppi_lm()`, `ppi_glm()`, `ppi_calibrated()`, `ppi_clustered()`, `ppi_lmer()`, `optimize_coding_budget()`, `ppi_sample_size()`, `ppi_power()`, `format_apa_table()` | Stratified/Neyman/quantile/cluster validation sampling, Prediction-Powered Inference (`lambda = 1`), optimal power-tuned PPI++ (`lambda = "auto"`), Horvitz-Thompson active IPW-PPI, $K$-fold cross-fitted non-linear calibration (`splines::ns()`), multi-class prevalences, clustered/multilevel GLS PPI++, joint cost-reliability grant-budget Pareto optimization, sample-size/power planning, and APA 7th-edition tables. |
| **5. Diagnostics & Interactive Studio** | `autoplot()` methods, `llmmetric_app()`, `run_llmmetric_app()` | Clean `ggplot2` diagnostics for variance decompositions, D-study curves, multi-rater agreement, calibration curves, human ceilings, drift trajectories, DPF subgroup curves, subgroup PPI++ contrasts, budget Pareto frontiers, and an optional Light/Dark `bslib`/Shiny interactive studio. |

---

## Installation

```r
# Install from CRAN (when available)
install.packages("llmmetric")

# Or install the development version from GitHub
# install.packages("remotes")
remotes::install_github("MarcusHarrisUConn/llmmetric")
```

---

## Quickstart

### 1. Generalizability Study & Cost-Aware Decision Study

```r
library(llmmetric)
data(ema_coded)

# Decompose variance across unit, prompt, model, interactions, and residual
g <- g_study(ema_coded, score_col = "llm_score", facets = c("prompt", "model"))
g
autoplot(g)

# How many prompts and models are needed to hit G >= 0.90?
d <- d_study(g, grid = list(prompt = 1:8, model = 1:4), target = 0.90)
d
autoplot(d)
```

### 2. Calibration, Human Inter-Rater Ceiling & Differential Prompt Functioning

```r
unit_df <- aggregate_scores(ema_coded, score_col = "llm_score")

# Evaluate calibration against human gold-standard ratings
cal <- calibration_metrics(unit_df, pred_col = "llm_score", truth_col = "human_score")
cal
autoplot(cal)

# Audit uniform/non-uniform subgroup bias across prompts (unit-clustered Wald tests)
dpf <- dpf_test(
  ema_coded,
  score_col = "llm_score",
  truth_col = "human_score",
  group_col = "group",
  prompt_col = "prompt",
  id_col = "unit_id"
)
dpf
autoplot(dpf, type = "curves")
```

### 3. Error-Corrected Inference (PPI++ / `ppi_lmer`), Planning & APA Tables

```r
# Multilevel random-intercept PPI++ accounting for participant clustering
fit_ml <- ppi_lmer(human_score ~ x + group + (1 | cluster), data = unit_df, pred_col = "llm_score")
format_apa_table(fit_ml, include_intercept = FALSE)
autoplot(fit_ml, true_values = c(x = 1.1, groupgroup_b = 0.5))

# Size the human validation subset for a 2,000-entry follow-up study
ppi_sample_size(target_se = 0.06, n_total = 2000, pilot = fit_ml, term = "x")
```

---

## Documentation, Vignettes & Reference Website

- **Website:** <https://marcusharrisphd.com/llmmetric/>
- `vignette("getting-started", package = "llmmetric")`: End-to-end psychometric coding, G/D-study, DPF, drift, and PPI++ workflow.
- `vignette("ppi-coverage-proof", package = "llmmetric")`: Monte Carlo simulation proof showing nominal 95% CI coverage for PPI / PPI++ / `ppi_lmer` where naive LLM regressions fail.
- `vignette("dpf-and-fairness", package = "llmmetric")`: Differential Prompt Functioning, multi-group invariance, human inter-rater ceilings (`human_irr()`), and bias mitigation.
- `vignette("designing-validation-studies", package = "llmmetric")`: Cost-aware D-studies, `ppi_sample_size()` & `ppi_power()`, `ppi_proportion()`, checkpointed batch coding, and APA reporting tables.
- `vignette("stratified-and-nonlinear-ppi", package = "llmmetric")`: Stratified & Neyman validation sampling (`select_validation_sample()`), Horvitz-Thompson active IPW-PPI, cross-fitted non-linear calibration (`ppi_calibrated()`), and custom offline scorers (`backend_custom()`).
- [Architecture](https://marcusharrisphd.com/llmmetric/ARCHITECTURE.html) & [Security](https://marcusharrisphd.com/llmmetric/SECURITY.html): Formal statistical derivations, architecture, and security audit.

---

## Quantitative Research Suite

| Package | Role | Website |
| :--- | :--- | :--- |
| `specshiny` | Interactive simulation-based power, specification, and multiverse design | <https://marcusharrisphd.com/specshiny/> |
| `airgapllm` | Verifiably offline local LLM workflows with PII redaction and IRB/HIPAA packets | <https://marcusharrisphd.com/airgapllm/> |
| **`llmmetric`** | **Psychometric validation, DPF invariance, and Prediction-Powered Inference for LLM coding** | **<https://marcusharrisphd.com/llmmetric/>** |
| `statci` | Statistical verification, calibration, and manuscript auditing | <https://marcusharrisphd.com/statci/> |
| `slurmpilot` | Reproducible Slurm HPC simulation orchestration, monitoring, and artifact gathering | <https://marcusharrisphd.com/slurmpilot/> |
| `rcapsule` | Reproducibility capsules, SBOMs, and multi-target containerization | <https://marcusharrisphd.com/rcapsule/> |

## License

MIT © Marcus Harris
