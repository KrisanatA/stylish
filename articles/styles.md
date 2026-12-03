# Setting and changing styles

``` r

library(stylish)
```

This article covers what styles there are, and how to read and change
them. See [Getting
started](https://krisanata.github.io/stylish/articles/stylish.md) for an
introduction.

``` r

x <- new_style(
  c(12.1, 13.4, 99),
  font = list(family = "Calibri", bold = c(FALSE, FALSE, TRUE)),
  cell = list(fill = c(NA, NA, "yellow")),
  note = c(NA, NA, "Sensor fault?")
)
```

## The style hierarchy

Styles are grouped by what they describe: the `font` of the value, and
the `cell` around it, whose `align` and `border` are groups of their own
(`x$font$bold`, `x$cell$align$horizontal`).
[`style()`](https://krisanata.github.io/stylish/reference/style.md)
returns every style as a nested list, with one value per element at each
level.

| Group | Style | Values |
|:---|:---|:---|
| `font` | `family` | Font name, e.g. `"Calibri"` |
|  | `size` | Size in points |
|  | `bold`, `italic`, `strike` | `TRUE` or `FALSE` |
|  | `underline` | `"none"`, `"single"`, `"double"`, `"single_accounting"`, `"double_accounting"` (`TRUE` means `"single"`) |
|  | `vert_align` | `"baseline"`, `"superscript"`, `"subscript"` |
|  | `color` | Colour |
| `cell` | `fill` | Colour |
| `cell$align` | `horizontal` | `"general"`, `"left"`, `"center"`, `"right"`, `"fill"`, `"justify"`, `"center_continuous"`, `"distributed"` |
|  | `vertical` | `"top"`, `"center"`, `"bottom"`, `"justify"`, `"distributed"` |
| `cell$border` | `left`, `right`, `top`, `bottom` | Each with a `style` (`"none"`, `"thin"`, `"medium"`, `"thick"`, `"dashed"`, `"dotted"`, `"double"`, `"hair"`, …) and a `color` |
| `note` |  | A string per element, or note threads (see [notes and threads](https://krisanata.github.io/stylish/articles/notes.md)) |
| `other` |  | Any extra styles, not validated |

Colours are `"#RRGGBB"` strings or R colour names, and are stored as
`"#RRGGBB"`. Anything else is rejected with an error that names the
offending style.

``` r

style(x)$font$bold
#> [1] FALSE FALSE  TRUE
style(x)$cell$fill
#> [1] NA        NA        "#FFFF00"
```

Borders can be given once for all four sides, with per-side overrides.

``` r

b <- new_style(
  c(5, 3, 8),
  cell = list(border = list(style = "thin", bottom = list(style = "double")))
)
style(b)$cell$border$left$style
#> [1] "thin" "thin" "thin"
style(b)$cell$border$bottom$style
#> [1] "double" "double" "double"
```

## Changing styles

Modify a style in place with `style(x)$... <- value`. The new value is
validated and recycled like in
[`new_style()`](https://krisanata.github.io/stylish/reference/new_style.md).

``` r

y <- new_style(1:3)
style(y)$cell$fill <- c("red", NA, NA)
style(y)$font$bold <- TRUE
style(y)$cell$fill
#> [1] "#FF0000" NA        NA
style(y)$font$bold
#> [1] TRUE TRUE TRUE
```

`x$font`, `x$cell`, `x$note` and `x$other` are shortcuts for
`style(x)$font` and so on, both to read and to change styles. They
recycle and validate in the same way. The S7 properties `x@font`,
`x@cell`, `x@note` and `x@other` hold the same values, but assigning
through `@` doesn’t recycle, so prefer `$` for changes.

``` r

y$font$italic <- TRUE
y$font$italic
#> [1] TRUE TRUE TRUE
y@cell$fill
#> [1] "#FF0000" NA        NA
```

Assigning to a plain vector turns it into a styled one, and assigning
the whole list replaces all styles.

``` r

z <- 1:3
style(z)$note <- "checked"
z
#> <stylish[int][3]>
#> [1] 1* 2* 3*
#> # Notes:
#> #   [1] checked
#> #   [2] checked
#> #   [3] checked
```

To set several styles at once and keep the others, use
[`add_style()`](https://krisanata.github.io/stylish/reference/add_style.md).
It takes the same arguments as
[`new_style()`](https://krisanata.github.io/stylish/reference/new_style.md),
but changes only the properties it is given, where
[`new_style()`](https://krisanata.github.io/stylish/reference/new_style.md)
replaces every style.

``` r

y2 <- add_style(y, cell = list(fill = "yellow", border = list(style = "thin")))
y2$cell$fill
#> [1] "#FFFF00" "#FFFF00" "#FFFF00"
y2$font$bold
#> [1] TRUE TRUE TRUE
```

Styles follow the elements through subsetting,
[`c()`](https://rdrr.io/r/base/c.html),
[`rep()`](https://rdrr.io/r/base/rep.html),
[`rev()`](https://rdrr.io/r/base/rev.html) and
[`unique()`](https://rdrr.io/r/base/unique.html), and `[<-` with a
styled value copies its styles.

``` r

style(x[c(3, 1)])$cell$fill
#> [1] "#FFFF00" NA
style(c(x, y))$cell$fill
#> [1] NA        NA        "#FFFF00" "#FF0000" NA        NA
```

## How styles are printed

In a colour-capable console, and on this website, values are printed
with the styles that draw attention to them: colour, fill, emphasis and
notes. Borders are aesthetic, so they are kept but not drawn. Some other
styles can’t be shown on a console line.

| Style | Printed as |
|:---|:---|
| `font$color`, `bold`, `italic`, `strike` | As set. Black text without a fill keeps the console’s colour, to stay readable on dark backgrounds. |
| `font$underline` | `"single"` and `"double"` underline the value. `"single_accounting"` and `"double_accounting"` underline the whole cell. |
| `cell$fill` | The background of the whole cell. |
| `cell$align$horizontal` | Padding. `"fill"` repeats the value across the cell, `"center_continuous"` and `"distributed"` are centred, and `"justify"` is left-aligned. `"general"` aligns numbers, dates and times to the right and text to the left. |
| `note` | A `*` after the value, and the notes listed below the values. |
| `cell$border` | Not drawn. Borders are layout rather than meaning, and a bottom border drawn as an underline would look like an underlined font. |
| `font$family`, `size`, `vert_align`; `cell$align$vertical` | Not drawn, as a console line can’t show them. |

Styles that aren’t drawn are still kept with the values, so other
outputs (such as a spreadsheet) can use them.

``` r

p <- new_style(
  c(1250.5, -80, 99.95),
  font = list(underline = c("double_accounting", NA, "single"), color = c(NA, "red", NA)),
  cell = list(fill = c(NA, NA, "yellow")),
  note = c(NA, "Refund", NA)
)
p
#> <stylish[dbl][3]>
#> [1] 1250.50   -80.00*   99.95 
#> # Notes:
#> #   [2] Refund
```

A double underline needs a terminal that supports it, and otherwise
shows as a single one, as it does on this website. In a tibble, values
are formatted as pillar formats the data (for example, numbers line up
on their decimal point), and the styles are applied on top.

``` r

tibble::tibble(id = 1:3, amount = p)
#> # A tibble: 3 × 2
#>      id amount 
#>   <int> <dbl~> 
#> 1     1 1250.  
#> 2     2  -80  *
#> 3     3  100.0
```

## Other styles

The `other` argument holds any styles beyond the standard ones, such as
`locked` or `merged`. They are kept through subsetting and combining,
and compared like any other style, but are not validated or shown.

``` r

w <- new_style(1:3, other = list(locked = c(TRUE, TRUE, FALSE)))
style(w)$other$locked
#> [1]  TRUE  TRUE FALSE
style(w[2:3])$other$locked
#> [1]  TRUE FALSE
style(c(w, 4L))$other$locked
#> [1]  TRUE  TRUE FALSE    NA
```
