# Joint Cost-Reliability Budget Optimizer for LLM Coding and PPI++ Validation

Computes the joint Pareto frontier across multi-facet LLM coding
allocations `(n_prompts, n_models)` and human validation sample size
`n_human` under a fixed research grant budget (`total_budget`). Couples
Generalizability Theory D-study reliability projections (`Erho^2`) with
Prediction-Powered Inference (PPI++) asymptotic variance to find the
allocation that maximizes effective downstream sample size (minimizes
relative variance) while respecting cost and reliability constraints.

## Usage

``` r
optimize_coding_budget(
  g_study,
  total_budget,
  cost_per_llm_call,
  cost_per_human_label,
  n_total_units,
  r2_llm = 0.65,
  min_human = 30L,
  max_prompts = 5L,
  max_models = 3L,
  target_g = 0.8
)
```

## Arguments

- g_study:

  An `"llm_g_study"` object returned by
  [`g_study()`](https://marcusharrisphd.com/llmmetric/reference/g_study.md).

- total_budget:

  Positive total grant budget (same currency unit as `cost_per_llm_call`
  and `cost_per_human_label`).

- cost_per_llm_call:

  Non-negative cost per single LLM API/inference call (one unit scored
  by one prompt and one model).

- cost_per_human_label:

  Positive cost per human gold-standard annotation.

- n_total_units:

  Positive integer total number of corpus units `M` to score with the
  LLM.

- r2_llm:

  Baseline squared human-LLM correlation \\R^2 \in (0, 1)\\ at the
  observed G-study design. Default `0.65`.

- min_human:

  Minimum acceptable human validation sample size. Default `30L`.

- max_prompts:

  Maximum number of prompts to evaluate (`1:max_prompts`). Default `5L`.

- max_models:

  Maximum number of models to evaluate (`1:max_models`). Default `3L`.

- target_g:

  Minimum target Generalizability coefficient \\E\rho^2\\ in `(0, 1)`.
  Default `0.80`.

## Value

An S3 object of class `"llm_budget_plan"` containing:

- `grid`: tibble of all evaluated `(n_prompts, n_models, n_human)`
  designs with costs, projected `g_coef`, `phi_coef`, `r2_projected`,
  `relative_var`, `relative_se`, `effective_n`, `precision_gain`,
  `meets_target_g`, `feasible`, and `pareto_optimal`.

- `pareto_frontier`: subset of feasible Pareto-optimal allocations
  (non-dominated in `(g_coef, effective_n)`).

- `recommended`: 1-row tibble of the recommended optimal allocation (or
  empty tibble if no allocation is feasible within `total_budget`).

- `human_only_n`: number of human labels affordable if 100% of
  `total_budget` were spent on human labeling alone.

- `params`: list of input budget and design parameters.

## Details

For each candidate design `(n_prompts, n_models)`, the projected LLM
reliability \\G(n_p, n_m)\\ scales baseline human-LLM predictive
accuracy via Spearman-Brown disattenuation \\R^2(n_p, n_m) =
\min(0.9999,\\ r^2\_{\mathrm{llm}} \cdot G(n_p, n_m) /
G\_{\mathrm{obs}})\\. Spending
`n_total_units * n_prompts * n_models * cost_per_llm_call` on LLM coding
leaves
`n_human = floor((total_budget - llm_cost) / cost_per_human_label)`
human validation annotations (capped at `n_total_units`), yielding PPI++
relative variance \\V\_{\mathrm{PPI++}} = \frac{1}{n_h}\left(1 -
R^2(n_p, n_m)\frac{M - n_h}{M}\right)\\ and effective sample size
\\n\_{\mathrm{eff}} = 1 / V\_{\mathrm{PPI++}}\\.

## Examples

``` r
data(ema_coded)
g <- g_study(ema_coded, score_col = "llm_score", facets = c("prompt", "model"))
plan <- optimize_coding_budget(
  g,
  total_budget = 2500,
  cost_per_llm_call = 0.02,
  cost_per_human_label = 5,
  n_total_units = 2000,
  r2_llm = 0.72,
  target_g = 0.85
)
plan
#> 
#> ── Joint Cost-Reliability Coding Budget Plan 
#> Budget: 2500.00 | Corpus M = 2000 | LLM call = 0.0200 | Human label = 5.00
#> Human-only baseline: n = 500 | Target G >= 0.85 | Feasible designs: 15/15
#> Recommended: 2 prompt(s) x 2 model(s), n_human = 468 (LLM cost 160.00 + human
#> cost 2340.00 = 2500.00)
#> Projected: G = 0.935 | R^2 = 0.708 | Effective n = 1022.4 (2.04x human-only
#> precision)
#> Pareto-optimal allocations:
#> # A tibble: 7 × 8
#>   n_prompts n_models n_human total_cost g_coef r2_projected effective_n
#>       <int>    <int>   <int>      <dbl>  <dbl>        <dbl>       <dbl>
#> 1         2        2     468       2500  0.935        0.708       1022.
#> 2         3        2     452       2500  0.951        0.72        1021.
#> 3         4        2     436       2500  0.960        0.726       1009.
#> 4         3        3     428       2500  0.961        0.727        999.
#> 5         5        2     420       2500  0.965        0.730        992.
#> 6         4        3     404       2500  0.968        0.733        973.
#> 7         5        3     380       2500  0.972        0.736        941.
#> # ℹ 1 more variable: meets_target_g <lgl>
```
