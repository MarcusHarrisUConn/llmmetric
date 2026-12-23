# Subgroup Prediction-Powered Inference (PPI++) Mean Comparisons

Estimates group-specific population means and formal pairwise
difference-in-means contrasts across demographic or experimental
subgroups using group-stratified Prediction-Powered Inference (`"ppi++"`
or `"ppi"`). Fitting separate rectifiers and optimal power-tuning
weights \\\hat{\lambda}\_g^\*\\ within each subgroup explicitly accounts
for differential LLM bias, calibration attenuation, and heteroskedastic
coding error across groups (Differential Prompt Functioning), avoiding
the bias of naive LLM group comparisons while outperforming human-only
subgroup means.

## Usage

``` r
ppi_compare_groups(
  data,
  group_col,
  truth_col = "human_score",
  pred_col = "llm_score",
  unlabeled = NULL,
  method = c("ppi++", "ppi"),
  conf_level = 0.95
)
```

## Arguments

- data:

  A `data.frame` (or `llm_coded_data`) containing `group_col`,
  `truth_col`, and `pred_col`. When `unlabeled = NULL`, rows with
  non-missing `truth_col` form the labeled validation set and rows with
  `is.na(truth_col)` form the unlabeled set.

- group_col:

  Name of the categorical/factor column defining subgroups.

- truth_col:

  Name of the numeric human gold-standard outcome column. Default
  `"human_score"`.

- pred_col:

  Name of the numeric LLM prediction column. Default `"llm_score"`.

- unlabeled:

  Optional separate `data.frame` of unlabeled observations containing
  `group_col` and `pred_col`.

- method:

  Estimation method: `"ppi++"` (default, group-specific optimal
  power-tuning) or `"ppi"` (fixed `lambda = 1` per group).

- conf_level:

  Confidence level in `(0.5, 1)` for group and contrast CIs. Default
  `0.95`.

## Value

An S3 object of class `"llm_ppi_subgroup"` containing:

- `group_estimates`: tidy tibble of group-specific PPI/PPI++ means, SEs,
  CIs, optimal `lambda`, `n_labeled`, and `n_unlabeled`.

- `contrasts`: tidy tibble of pairwise group differences
  (`group_2 - group_1`) with SE, test statistic, `df`, `p_value`,
  Benjamini-Hochberg `p_adj`, and CIs.

- `benchmarks`: group-level comparison of PPI/PPI++, human-only, and
  naive LLM estimates.

- `contrast_benchmarks`: pairwise contrast comparison across PPI/PPI++,
  human-only, and naive LLM methods.

- `omnibus_test`: list with inverse-variance weighted Wald chi-square
  test of equal group means (`statistic`, `df`, `p_value`).

- `group_col`, `truth_col`, `pred_col`, `method`, `conf_level`,
  `groups`.

## Examples

``` r
data(ema_coded)
agg <- aggregate_scores(ema_coded, score_col = "llm_score")
cmp <- ppi_compare_groups(
  agg,
  group_col = "group",
  truth_col = "human_score",
  pred_col = "llm_score"
)
cmp
#> 
#> ── Subgroup Prediction-Powered Inference (ppi++) 
#> Group column: "group" (2 groups) | CI: 95% | Omnibus Wald chi2(1) = 6.00, p =
#> 0.0143
#> Group-specific PPI estimates:
#> # A tibble: 2 × 8
#>   group   estimate std_error conf_low conf_high lambda n_labeled n_unlabeled
#>   <chr>      <dbl>     <dbl>    <dbl>     <dbl>  <dbl>     <int>       <int>
#> 1 group_a     2.47     0.192     2.10      2.85  0.532        28          30
#> 2 group_b     3.12     0.180     2.77      3.47  0.706        22          40
#> Pairwise group contrasts:
#> # A tibble: 1 × 7
#>   contrast          estimate std_error statistic p_value conf_low conf_high
#>   <chr>                <dbl>     <dbl>     <dbl>   <dbl>    <dbl>     <dbl>
#> 1 group_b - group_a    0.645     0.264      2.45  0.0143    0.129      1.16
```
