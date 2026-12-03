# Getting started with stylish

``` r

library(stylish)
```

stylish attaches formatting and notes to the values of a vector, the way
a spreadsheet cell has a font, a fill, borders and a note. The styles
stay with each value as you subset, combine, sort and compute.

## Styled vectors

[`new_style()`](https://krisanata.github.io/stylish/reference/new_style.md)
wraps any vector (numbers, text, factors, dates) in a `stylish` vector.
Each style is either length 1, which is recycled to every element, or
has one value per element, with `NA` for unset.

``` r

x <- new_style(
  c(12.1, 13.4, 99),
  font = list(family = "Calibri", bold = c(FALSE, FALSE, TRUE)),
  cell = list(fill = c(NA, NA, "yellow")),
  note = c(NA, NA, "Sensor fault?")
)
x
#> <stylish[dbl][3]>
#> [1] 12.1  13.4  99.0*
#> # Notes:
#> #   [3] Sensor fault?
```

In a colour-capable console the values are drawn with their styles: font
colour, fill, bold, italic, underlines and strikethrough, and alignment
as padding. Borders are kept but not drawn. Elements with a note are
marked with `*`, and the notes are listed below. See [how styles are
printed](https://krisanata.github.io/stylish/articles/styles.html#how-styles-are-printed)
for the details.

Other kinds of data work the same way, and keep their own behaviour.

``` r

new_style(as.Date("2026-12-03") + 0:1, cell = list(fill = "lightblue"))
#> <stylish[date][2]>
#> [1] 2026-12-03 2026-12-04
new_style(factor(c("low", "high")), font = list(italic = TRUE))
#> <stylish[fct][2]>
#> [1] low  high
```

Use
[`is_stylish()`](https://krisanata.github.io/stylish/reference/style.md)
to test for a styled vector, and
[`unstyle()`](https://krisanata.github.io/stylish/reference/style.md) to
get the bare data back.

``` r

is_stylish(x)
#> [1] TRUE
unstyle(x)
#> [1] 12.1 13.4 99.0
```

## Changing styles

[`style()`](https://krisanata.github.io/stylish/reference/style.md)
returns every style, and `$` reads and changes them.
[`add_style()`](https://krisanata.github.io/stylish/reference/add_style.md)
sets some styles and keeps the rest.

``` r

x$font$bold
#> [1] FALSE FALSE  TRUE
x$cell$fill <- "lightblue"
add_style(x, font = list(italic = TRUE))
#> <stylish[dbl][3]>
#> [1] 12.1  13.4  99.0*
#> # Notes:
#> #   [3] Sensor fault?
```

## Styled columns

A styled vector computes like its data, and keeps each value’s style
through dplyr verbs.

``` r

library(dplyr)

df <- tibble(id = 1:3, value = x)
df |> arrange(desc(value))
#> # A tibble: 3 × 2
#>      id value 
#>   <int> <dbl~>
#> 1     3 99  * 
#> 2     2 13.4  
#> 3     1 12.1
mean(df$value)
#> [1] 41.5
```

## Learn more

- [Setting and changing
  styles](https://krisanata.github.io/stylish/articles/styles.html): the
  style hierarchy, setting and changing styles, and other styles.
- [Notes and
  threads](https://krisanata.github.io/stylish/articles/notes.html):
  notes, threads and replies.
- [Computing and working with data
  frames](https://krisanata.github.io/stylish/articles/dplyr.html):
  computing with styled vectors, and conditional styling in tibbles.
- [Extending
  stylish](https://krisanata.github.io/stylish/articles/extending.html):
  custom rules for combining styles, with S7 subclasses.
