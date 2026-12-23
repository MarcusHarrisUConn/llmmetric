# Plot Joint Cost-Reliability Budget Pareto Frontier

Visualizes candidate LLM-coding and human-validation allocations across
projected Generalizability (\\E\rho^2\\) and PPI++ effective sample size
(`effective_n`), highlighting the Pareto frontier, target reliability
threshold, human-only baseline, and optimal recommended allocation.

## Usage

``` r
# S3 method for class 'llm_budget_plan'
autoplot(object, ...)
```

## Arguments

- object:

  An `"llm_budget_plan"` object returned by
  [`optimize_coding_budget()`](https://marcusharrisphd.com/llmmetric/reference/optimize_coding_budget.md).

- ...:

  Unused; included for S3 consistency.

## Value

A
[`ggplot2::ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)
object.

## Examples

``` r
data(ema_coded)
g <- g_study(ema_coded, score_col = "llm_score", facets = c("prompt", "model"))
plan <- optimize_coding_budget(
  g, total_budget = 2500, cost_per_llm_call = 0.02,
  cost_per_human_label = 5, n_total_units = 2000
)
autoplot(plan)
```
