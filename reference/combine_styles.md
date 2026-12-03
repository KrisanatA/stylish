# Combine the styles of two operands

`combine_styles()` is the S7 generic giving the styles of the result of
an operation such as `x + y`. It dispatches on both operands. For two
[stylish](https://krisanata.github.io/stylish/reference/new_style.md)
vectors, styles that match (element by element) are kept and those that
differ are dropped. For a stylish vector and any other value, the
stylish vector's styles are kept.

## Usage

``` r
combine_styles(x, y, ...)
```

## Arguments

- x, y:

  The operands, recycled to a common size `n`.

- ...:

  Unused, for extensions.

## Value

A style list (see
[`style()`](https://krisanata.github.io/stylish/reference/style.md)) for
`n` elements.

## Details

Methods for subclasses of `stylish` can be added with
[`S7::method()`](https://rconsortium.github.io/S7/reference/method.html).

## Examples

``` r
x <- new_style(1:2, font = list(color = "red", bold = TRUE))
y <- new_style(1:2, font = list(color = "red", italic = TRUE))
(x + y)$font[c("color", "bold", "italic")]
#> $color
#> [1] "#FF0000" "#FF0000"
#> 
#> $bold
#> [1] NA NA
#> 
#> $italic
#> [1] NA NA
#> 
```
