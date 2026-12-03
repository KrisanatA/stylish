# Add styles to a vector

`add_style()` sets the styles it is given and keeps every other style of
`x`, while
[`new_style()`](https://krisanata.github.io/stylish/reference/new_style.md)
replaces them all. For example,
`add_style(x, cell = list(fill = "yellow"))` fills the cells and keeps
the font, borders and notes of `x`. A plain vector becomes a
[stylish](https://krisanata.github.io/stylish/reference/new_style.md)
one.

## Usage

``` r
add_style(x, font = list(), cell = list(), note = NULL, other = list())
```

## Arguments

- x:

  A vector.

- font:

  A list of font styles for the value (see below).

- cell:

  A list of styles for the cell: `fill`, `align` and `border` (see
  below).

- note:

  Notes: a character vector (one note per element, `NA` for none), or a
  list with one element per element of `x`, each `NULL` (none), a
  string, or a data frame of a note thread with a `text` column and
  optionally `author` and `time`.

- other:

  A named list of any other styles (e.g. `list(locked = TRUE)`), which
  are kept with the data but not validated or shown.

## Value

A `stylish` vector.

## Details

Styles are given as in
[`new_style()`](https://krisanata.github.io/stylish/reference/new_style.md),
and only the properties named are changed:
`cell = list(border = list(style = "thin"))` sets the line style of
every side and keeps their colours. Each value replaces the old one in
every element (`NA` unsets it), with length 1 recycled. The result is
validated like
[`new_style()`](https://krisanata.github.io/stylish/reference/new_style.md).

To style some elements only, combine with
[`dplyr::if_else()`](https://dplyr.tidyverse.org/reference/if_else.html)
or
[`dplyr::case_when()`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html).
Base [`ifelse()`](https://rdrr.io/r/base/ifelse.html) drops the styles,
as it builds its result from the (plain) condition.

## See also

[`new_style()`](https://krisanata.github.io/stylish/reference/new_style.md)
to replace every style,
[`style()`](https://krisanata.github.io/stylish/reference/style.md) to
change a single style.

## Examples

``` r
x <- new_style(c(3, 8, 1, 6), font = list(bold = c(TRUE, FALSE, FALSE, TRUE)))
y <- add_style(x, cell = list(fill = "yellow"))
y$font$bold
#> [1]  TRUE FALSE FALSE  TRUE
y$cell$fill
#> [1] "#FFFF00" "#FFFF00" "#FFFF00" "#FFFF00"

# highlight the values above 5
dplyr::if_else(x > 5, add_style(x, cell = list(fill = "yellow")), x)
#> <stylish[dbl][4]>
#> [1] 3 8 1 6
```
