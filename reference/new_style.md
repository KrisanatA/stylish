# Styled vectors

`new_style()` wraps a vector with styles: the font of each value, the
cell around it (fill, alignment, borders) and notes. The result is a
`stylish` vector that behaves like the data in computations, and keeps
each element's style through subsetting, combining, sorting and data
frame verbs.

## Usage

``` r
new_style(x, font = list(), cell = list(), note = NULL, other = list())
```

## Arguments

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

- x:

  A vector.

## Value

A `stylish` vector.

## Details

Every style is given per element: a value of length 1 is used for every
element, otherwise give one value per element (`NA` for unset).

## Standard styles

Styles are grouped by what they describe:

- `font`: `family` (e.g. `"Calibri"`), `size` (points), `bold`,
  `italic`, `strike` (logical), `underline` (`"none"`, `"single"`,
  `"double"`, `"single_accounting"`, `"double_accounting"`; `TRUE` means
  `"single"`), `vert_align` (`"baseline"`, `"superscript"`,
  `"subscript"`), `color`.

- `cell$fill`: the fill colour of the cell.

- `cell$align`: `horizontal` (`"general"`, `"left"`, `"center"`,
  `"right"`, `"fill"`, `"justify"`, `"center_continuous"`,
  `"distributed"`), `vertical` (`"top"`, `"center"`, `"bottom"`,
  `"justify"`, `"distributed"`).

- `cell$border`: `left`, `right`, `top` and `bottom`, each a list of
  `style` (`"none"`, `"thin"`, `"medium"`, `"thick"`, `"dashed"`,
  `"dotted"`, `"double"`, `"hair"`, ...) and `color`. A `style` or
  `color` given directly in `border` applies to all four sides, and a
  side's own values override it.

Colours are `"#RRGGBB"` strings or R colour names (e.g. `"red"`), and
are stored as `"#RRGGBB"`.

## See also

[`style()`](https://krisanata.github.io/stylish/reference/style.md) to
get and change styles,
[`unstyle()`](https://krisanata.github.io/stylish/reference/style.md) to
remove them,
[`reply()`](https://krisanata.github.io/stylish/reference/reply.md) to
reply to notes.

## Examples

``` r
x <- new_style(
  c(12.1, 13.4, 99),
  font = list(family = "Calibri", size = 11, bold = c(FALSE, FALSE, TRUE)),
  cell = list(
    fill = c(NA, NA, "yellow"),
    align = list(horizontal = "center"),
    border = list(bottom = list(style = "double"))
  ),
  note = c(NA, NA, "Sensor fault?")
)
x
#> <stylish[dbl][3]>
#> [1] 12.1  13.4  99.0*
#> # Notes:
#> #   [3] Sensor fault?
x * 2
#> <stylish[dbl][3]>
#> [1]  24.2   26.8  198.0*
#> # Notes:
#> #   [3] Sensor fault?
x$font$bold
#> [1] FALSE FALSE  TRUE
x$cell$border$bottom$style
#> [1] "double" "double" "double"
x$note
#> <note[3]>
#> [1] <none>        <none>        Sensor fault?
```
