# Nominal, Ordinal, Interval, and Ratio Inter-Rater Reliability Suite

Computes chance-corrected multi-rater inter-rater reliability metrics
from long-format rating tables with arbitrary missing ratings per item:

- **Krippendorff's alpha** across `"nominal"`, `"ordinal"`,
  `"interval"`, and `"ratio"` measurement levels via exact
  coincidence-matrix algebra (Krippendorff, 2011).

- **Gwet's AC1 / AC2** (AC1 for nominal scales; weighted AC2 for
  ordinal, interval, and ratio scales), which remains robust under the
  high-prevalence paradox where Cohen's and Fleiss's kappa collapse
  despite high observed agreement (Gwet, 2008).

- **Pairwise percent agreement** (exact and weighted) and **Fleiss's
  kappa** on complete/balanced rating subsets when available.

- Optional nonparametric item-cluster bootstrap standard errors and
  percentile confidence intervals (`n_boot > 0L`) evaluated safely with
  [`withr::with_seed()`](https://withr.r-lib.org/reference/with_seed.html)
  without mutating global RNG state.

## Usage

``` r
irr_agreement(
  data,
  item_col,
  rater_col,
  score_col,
  level = c("nominal", "ordinal", "interval", "ratio"),
  n_boot = 0L,
  conf_level = 0.95,
  seed = NULL
)
```

## Arguments

- data:

  A `data.frame` (or `llm_coded_data` object) in long format with one
  row per `(item, rater)` rating.

- item_col:

  Name of the column identifying rated items or units.

- rater_col:

  Name of the column identifying raters (e.g., human coders, prompts, or
  models).

- score_col:

  Name of the column containing assigned categories or numeric scores.

- level:

  Measurement level determining the disagreement metric and Gwet
  weighting scheme: `"nominal"` (default), `"ordinal"`, `"interval"`, or
  `"ratio"`.

- n_boot:

  Non-negative integer number of item-level bootstrap replicates for
  confidence intervals. Default `0L` (point estimates only).

- conf_level:

  Confidence level in `(0.5, 1)` for bootstrap confidence intervals.
  Default `0.95`.

- seed:

  Optional integer seed for reproducible bootstrap resampling (applied
  via
  [`withr::with_seed()`](https://withr.r-lib.org/reference/with_seed.html)).

## Value

An S3 object of class `"llm_irr_agreement"` containing:

- `metrics`: tidy
  [`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
  of `metric`, `label`, `estimate`, `boot_se`, `conf_low`, and
  `conf_high`.

- `krippendorff_alpha`, `gwet_ac`, `gwet_type`, `percent_agreement`,
  `weighted_agreement`, `fleiss_kappa`: scalar summary statistics.

- `level`, `n_items`, `n_pairable_items`, `n_complete_items`,
  `n_raters`, `n_ratings`, `n_categories`, `missing_rate`, `n_boot`,
  `conf_level`.

- `coincidence_matrix`: observed Krippendorff coincidence matrix.

- `category_prevalence`: named numeric vector of marginal category
  shares.

## Examples

``` r
ratings <- tibble::tibble(
  item = rep(paste0("doc_", 1:12), each = 3),
  rater = rep(c("r1", "r2", "r3"), times = 12),
  label = c(
    "pos", "pos", "pos",  "pos", "pos", "pos",
    "neg", "neg", "neg",  "pos", "pos", "neg",
    "neu", "neu", "neu",  "pos", "pos", "pos",
    "neg", "neg", "neu",  "pos", "pos", "pos",
    "pos", "pos", "pos",  "neu", "neu", "neu",
    "neg", "neg", "neg",  "pos", "pos", "pos"
  )
)
res <- irr_agreement(ratings, "item", "rater", "label", level = "nominal")
res
#> 
#> ── Inter-Rater Reliability Agreement (nominal) 
#> Items: 12/12 pairable (12 complete) | Raters: 3 | Categories: 3 | Missingness:
#> 0.0%
#> Krippendorff's alpha = 0.817 | Gwet's AC1 = 0.842 | Agreement = 0.889 |
#> Fleiss's kappa = 0.812
#> # A tibble: 4 × 6
#>   metric             label                   estimate boot_se conf_low conf_high
#>   <chr>              <chr>                      <dbl>   <dbl>    <dbl>     <dbl>
#> 1 krippendorff_alpha Krippendorff's alpha (…    0.817      NA       NA        NA
#> 2 gwet_ac1           Gwet's AC1                 0.842      NA       NA        NA
#> 3 percent_agreement  Percent agreement          0.889      NA       NA        NA
#> 4 fleiss_kappa       Fleiss's kappa             0.812      NA       NA        NA
```
