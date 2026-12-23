# Build the Interactive llmmetric Psychometric AI & PPI++ Studio

Constructs a `bslib`/Shiny web application for interactive exploration
of Generalizability Theory
([`g_study()`](https://marcusharrisphd.com/llmmetric/reference/g_study.md),
[`d_study()`](https://marcusharrisphd.com/llmmetric/reference/d_study.md)),
multi-rater agreement
([`irr_agreement()`](https://marcusharrisphd.com/llmmetric/reference/irr_agreement.md)),
Prediction-Powered Inference
([`ppi_lm()`](https://marcusharrisphd.com/llmmetric/reference/ppi_lm.md),
[`ppi_mean()`](https://marcusharrisphd.com/llmmetric/reference/ppi_mean.md),
[`ppi_calibrated()`](https://marcusharrisphd.com/llmmetric/reference/ppi_calibrated.md)),
Differential Prompt Functioning
([`dpf_test()`](https://marcusharrisphd.com/llmmetric/reference/dpf_test.md)),
subgroup PPI++ comparisons
([`ppi_compare_groups()`](https://marcusharrisphd.com/llmmetric/reference/ppi_compare_groups.md)),
and joint cost-reliability budget optimization
([`optimize_coding_budget()`](https://marcusharrisphd.com/llmmetric/reference/optimize_coding_budget.md)).
Loads the built-in
[ema_coded](https://marcusharrisphd.com/llmmetric/reference/ema_coded.md)
dataset by default and supports optional CSV upload plus a live
Light/Dark mode toggle with adaptive `ggplot2` diagnostics.

## Usage

``` r
llmmetric_app(data = NULL)
```

## Arguments

- data:

  Optional `data.frame` (or `llm_coded_data`) to load in place of the
  built-in
  [ema_coded](https://marcusharrisphd.com/llmmetric/reference/ema_coded.md)
  dataset.

## Value

A `"shiny.appobj"` object suitable for
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html) or
interactive inspection without blocking.

## Details

Requires optional suggested packages `shiny` and `bslib`.

## Examples

``` r
if (requireNamespace("shiny", quietly = TRUE) &&
    requireNamespace("bslib", quietly = TRUE)) {
  app <- llmmetric_app()
  class(app)
}
#> [1] "shiny.appobj"
```
