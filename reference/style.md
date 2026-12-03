# Get, set and remove styles

`style()` returns the styles of a vector as a list of `font`, `cell`,
`note` and `other`, with one value per element at every level (see
[`new_style()`](https://krisanata.github.io/stylish/reference/new_style.md)).
Vectors without styles have every style unset.

## Usage

``` r
style(x)

style(x) <- value

unstyle(x)

is_stylish(x)

# S3 method for class 'stylish'
x$name

# S3 method for class 'stylish'
x$name <- value
```

## Arguments

- x:

  A vector.

- value:

  A list of styles: `font`, `cell`, `note` and `other`.

- name:

  A part of the style: `font`, `cell`, `note` or `other`.

## Value

`style()`: a list. `style<-`: a stylish vector. `unstyle()`: the data.
`is_stylish()`: `TRUE` or `FALSE`.

## Details

`style<-` replaces the styles, validating them as
[`new_style()`](https://krisanata.github.io/stylish/reference/new_style.md)
does, and turns a plain vector into a
[stylish](https://krisanata.github.io/stylish/reference/new_style.md)
one. Change a single style with e.g. `style(x)$cell$fill <- "red"`.

`x$font`, `x$cell`, `x$note` and `x$other` are shortcuts for
`style(x)$font` and so on, both to get and to set:
`x$cell$fill <- "red"` recycles and validates like `style<-`.

`unstyle()` returns the data without its styles.

## Examples

``` r
x <- new_style(1:3, font = list(bold = TRUE))
style(x)$font$bold
#> [1] TRUE TRUE TRUE

style(x)$cell$fill <- c("red", NA, NA)
x$font$italic <- TRUE
style(x)$note <- "checked"
x
#> <stylish[int][3]>
#> [1] 1* 2* 3*
#> # Notes:
#> #   [1] checked
#> #   [2] checked
#> #   [3] checked

unstyle(x)
#> [1] 1 2 3
```
