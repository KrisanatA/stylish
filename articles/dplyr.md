# Computing and working with data frames

``` r

library(stylish)
```

Styled vectors compute like their data, and work as columns of tibbles
and data frames. This article shows how styles behave in computations
and dplyr verbs.

``` r

x <- new_style(
  c(12.1, 13.4, 99),
  font = list(family = "Calibri", bold = c(FALSE, FALSE, TRUE)),
  cell = list(fill = c(NA, NA, "yellow")),
  note = c(NA, NA, "Sensor fault?")
)
```

## Computing with styled vectors

A styled vector behaves like its data. Arithmetic, maths, summaries and
model fitting all work.

``` r

x * 2
#> <stylish[dbl][3]>
#> [1]  24.2   26.8  198.0*
#> # Notes:
#> #   [3] Sensor fault?
mean(x)
#> [1] 41.5
range(x)
#> [1] 12.1 99.0
```

The styles of the result depend on the operands.

- With two styled operands, styles that match are kept and styles that
  differ are dropped.
- With a styled and a plain operand, the styled operand’s styles are
  kept.
- Comparisons and logical operators return plain logical vectors, since
  they ask a question about the data.

``` r

red_bold <- new_style(1:2, font = list(color = "red", bold = TRUE))
red_italic <- new_style(1:2, font = list(color = "red", italic = TRUE))

style(red_bold + red_italic)$font[c("color", "bold", "italic")]
#> $color
#> [1] "#FF0000" "#FF0000"
#> 
#> $bold
#> [1] NA NA
#> 
#> $italic
#> [1] NA NA
style(red_bold + 1)$font$bold
#> [1] TRUE TRUE
red_bold > 1
#> [1] FALSE  TRUE
```

## Styled columns in tibbles and dplyr

In a tibble, a styled column is shown with the column type marked by
`~`, such as `<dbl~>`. Styles are drawn in the cells in a colour-capable
console. Because styles travel with the elements, dplyr verbs keep them
with their rows.

``` r

library(dplyr)

df <- tibble(
  id = 1:4,
  value = new_style(
    c(1.5, 2, 3.2, 4),
    cell = list(fill = c("red", NA, "blue", NA)),
    note = c("low", NA, NA, "high")
  )
)
df
#> # A tibble: 4 × 2
#>      id value 
#>   <int> <dbl~>
#> 1     1 1.5*  
#> 2     2 2     
#> 3     3 3.2   
#> 4     4 4  *
```

``` r

big <- df |> filter(value > 2) |> arrange(desc(value))
big
#> # A tibble: 2 × 2
#>      id value 
#>   <int> <dbl~>
#> 1     4 4  *  
#> 2     3 3.2
style(big$value)$cell$fill
#> [1] NA        "#0000FF"
bind_rows(df, df[1, ])
#> # A tibble: 5 × 2
#>      id value 
#>   <int> <dbl~>
#> 1     1 1.5*  
#> 2     2 2     
#> 3     3 3.2   
#> 4     4 4  *  
#> 5     1 1.5*
```

Equality, ordering and grouping use the data alone, so styles never
split groups or change a sort:
[`arrange()`](https://dplyr.tidyverse.org/reference/arrange.html) orders
numbers, text, factors and dates as it would without styles.

## Conditional styling

To style only the values that meet a condition, give
[`if_else()`](https://dplyr.tidyverse.org/reference/if_else.html) a
styled version of the column for `true` and the column itself for
`false`.
[`add_style()`](https://krisanata.github.io/stylish/reference/add_style.md)
adds the new styles and keeps the existing ones, such as the fills and
notes above.

``` r

df <- df |>
  mutate(value = if_else(value > 2, add_style(value, font = list(bold = TRUE)), value))
df
#> # A tibble: 4 × 2
#>      id value 
#>   <int> <dbl~>
#> 1     1 1.5*  
#> 2     2 2     
#> 3     3 3.2   
#> 4     4 4  *
df$value$font$bold
#> [1]   NA   NA TRUE TRUE
df$value$cell$fill
#> [1] "#FF0000" NA        "#0000FF" NA
```

For more than two cases, use
[`case_when()`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html),
with `.default` for the values to leave as they are.

``` r

temps <- tibble(
  city = c("Hobart", "Melbourne", "Sydney", "Darwin"),
  max_temp = new_style(c(8.5, 17.2, 24.9, 33.1))
)
temps <- temps |>
  mutate(max_temp = case_when(
    max_temp < 10 ~ add_style(max_temp, cell = list(fill = "lightblue")),
    max_temp > 30 ~ add_style(max_temp, cell = list(fill = "tomato"), font = list(bold = TRUE)),
    .default = max_temp
  ))
temps
#> # A tibble: 4 × 2
#>   city      max_temp
#>   <chr>     <dbl~>  
#> 1 Hobart     8.5    
#> 2 Melbourne 17.2    
#> 3 Sydney    24.9    
#> 4 Darwin    33.1
temps$max_temp$cell$fill
#> [1] "#ADD8E6" NA        NA        "#FF6347"
```

The column doesn’t need to be styled first:
[`add_style()`](https://krisanata.github.io/stylish/reference/add_style.md)
turns a plain vector into a styled one, and
[`if_else()`](https://dplyr.tidyverse.org/reference/if_else.html)
combines it with the plain values, which are left unstyled.

``` r

plain <- tibble(x = c(4, 12, 7)) |>
  mutate(x = if_else(x > 5, add_style(x, font = list(color = "red")), x))
plain$x$font$color
#> [1] NA        "#FF0000" "#FF0000"
```

Use [`if_else()`](https://dplyr.tidyverse.org/reference/if_else.html) or
[`case_when()`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)
rather than base [`ifelse()`](https://rdrr.io/r/base/ifelse.html).
[`ifelse()`](https://rdrr.io/r/base/ifelse.html) builds its result from
the condition, which is a plain logical vector, so it drops the styles.

``` r

ifelse(df$value > 2, add_style(df$value, font = list(italic = TRUE)), df$value)
#> [1] 1.5 2.0 3.2 4.0
```

## Filtering by style

Styles can be used in conditions too, through
[`style()`](https://krisanata.github.io/stylish/reference/style.md) or
the `$` shortcuts.

``` r

df |> filter(value$font$bold)
#> # A tibble: 2 × 2
#>      id value 
#>   <int> <dbl~>
#> 1     3 3.2   
#> 2     4 4  *
```

Unset styles are `NA`, and
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html) drops
rows where the condition is `NA`. So `!value$font$bold` keeps only the
values set to `FALSE`. To keep the unset values as well, use `%in%`.

``` r

df |> filter(!value$font$bold)
#> # A tibble: 0 × 2
#> # ℹ 2 variables: id <int>, value <dbl~>
df |> filter(!value$font$bold %in% TRUE)
#> # A tibble: 2 × 2
#>      id value 
#>   <int> <dbl~>
#> 1     1 1.5*  
#> 2     2 2
```
