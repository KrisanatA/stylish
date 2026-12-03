
<!-- README.md is generated from README.Rmd. Please edit that file -->

# stylish

<!-- badges: start -->

[![R-CMD-check](https://github.com/KrisanatA/stylish/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/KrisanatA/stylish/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

stylish attaches cell-level formatting and notes to any vector. A styled
vector carries each element’s font, alignment, fill, borders and note
threads alongside its values, yet still behaves like the underlying
data: you can do arithmetic on it, summarise it, fit models to it, and
subset, combine or sort it without losing any element’s styles. It is
built on S7, and works in tibbles and dplyr pipelines.

## Installation

stylish is in development and not on CRAN. Install the development
version with:

``` r
# install.packages("pak")
pak::pak("KrisanatA/stylish")
```

## Example

Wrap a vector with `new_style()`, giving styles for the whole vector or
one per element.

``` r
library(stylish)

x <- new_style(
  c(12.1, 13.4, 99),
  font = list(bold = c(FALSE, FALSE, TRUE)),
  cell = list(fill = c(NA, NA, "yellow")),
  note = c(NA, NA, "Sensor fault?")
)
x
#> <stylish[dbl][3]>
#> [1] 12.1  13.4  99.0*
#> # Notes:
#> #   [3] Sensor fault?
```

Styled vectors compute like the data, and styles follow the elements.

``` r
x * 2
#> <stylish[dbl][3]>
#> [1]  24.2   26.8  198.0*
#> # Notes:
#> #   [3] Sensor fault?
mean(x)
#> [1] 41.5
x[3]
#> <stylish[dbl][1]>
#> [1] 99*
#> # Notes:
#> #   [1] Sensor fault?
style(x)$cell$fill
#> [1] NA        NA        "#FFFF00"
```

`add_style()` changes some styles and keeps the rest.

``` r
add_style(x, font = list(italic = TRUE))
#> <stylish[dbl][3]>
#> [1] 12.1  13.4  99.0*
#> # Notes:
#> #   [3] Sensor fault?
```

See `vignette("stylish")` for a full introduction.
