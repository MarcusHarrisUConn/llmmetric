# Plot Inter-Rater Reliability Agreement Summary

Visualizes Krippendorff's alpha, Gwet's AC1/AC2, percent agreement, and
Fleiss's kappa with reference reliability thresholds (`0.67` tentative
and `0.80` good) and optional bootstrap confidence intervals.

## Usage

``` r
# S3 method for class 'llm_irr_agreement'
autoplot(object, ...)
```

## Arguments

- object:

  An `"llm_irr_agreement"` object returned by
  [`irr_agreement()`](https://marcusharrisphd.com/llmmetric/reference/irr_agreement.md).

- ...:

  Unused; included for S3 consistency.

## Value

A
[`ggplot2::ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)
object.

## Examples

``` r
ratings <- tibble::tibble(
  item = rep(paste0("d", 1:10), each = 3),
  rater = rep(c("r1", "r2", "r3"), times = 10),
  label = rep(c("a", "b", "a", "a", "b"), each = 6)
)
res <- irr_agreement(ratings, "item", "rater", "label")
autoplot(res)
```
