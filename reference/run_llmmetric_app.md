# Launch the Interactive llmmetric Psychometric AI & PPI++ Studio

Launches
[`llmmetric_app()`](https://marcusharrisphd.com/llmmetric/reference/llmmetric_app.md)
in a browser (or returns the `"shiny.appobj"` directly without blocking
when `launch = FALSE`). Requires optional suggested packages `shiny` and
`bslib`.

## Usage

``` r
run_llmmetric_app(
  launch.browser = interactive(),
  port = NULL,
  launch = TRUE,
  ...
)
```

## Arguments

- launch.browser:

  Logical; open the studio in a web browser when `launch = TRUE`.
  Defaults to
  [`interactive()`](https://rdrr.io/r/base/interactive.html).

- port:

  Optional integer port number passed to
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html).

- launch:

  Logical; if `TRUE` (default), launches the Shiny server via
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html). If
  `FALSE`, returns the `"shiny.appobj"` cleanly without starting a
  blocking event loop.

- ...:

  Additional arguments passed to
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html) when
  `launch = TRUE`.

## Value

When `launch = FALSE`, returns a `"shiny.appobj"`. When `launch = TRUE`,
runs the Shiny application via
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html).

## Examples

``` r
if (requireNamespace("shiny", quietly = TRUE) &&
    requireNamespace("bslib", quietly = TRUE)) {
  app <- run_llmmetric_app(launch = FALSE)
  inherits(app, "shiny.appobj")
}
#> [1] TRUE
```
