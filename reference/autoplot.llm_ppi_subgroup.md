# Plot Subgroup PPI++ Means and Pairwise Contrasts

Visualizes either subgroup mean estimates (`type = "groups"`) or
pairwise difference-in-means contrasts (`type = "contrasts"`) comparing
Naive LLM, Human-Only, and subgroup-stratified PPI / PPI++ confidence
intervals.

## Usage

``` r
# S3 method for class 'llm_ppi_subgroup'
autoplot(object, type = c("groups", "contrasts"), ...)
```

## Arguments

- object:

  An `"llm_ppi_subgroup"` object returned by
  [`ppi_compare_groups()`](https://marcusharrisphd.com/llmmetric/reference/ppi_compare_groups.md).

- type:

  Plot type: `"groups"` (default) or `"contrasts"`.

- ...:

  Unused; included for S3 consistency.

## Value

A
[`ggplot2::ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)
object.

## Examples

``` r
data(ema_coded)
agg <- aggregate_scores(ema_coded, score_col = "llm_score")
cmp <- ppi_compare_groups(agg, group_col = "group")
autoplot(cmp, type = "groups")

autoplot(cmp, type = "contrasts")
```
