# Extending stylish

``` r

library(stylish)
```

stylish is built on S7. How styles combine in operations is decided by
an S7 generic, so subclasses of `stylish` can change it.

## Combining styles

[`combine_styles()`](https://krisanata.github.io/stylish/reference/combine_styles.md)
is the S7 generic that decides the styles of an operation’s result. It
dispatches on both operands, and stylish provides methods for two styled
operands (keep matching) and for a styled and a plain operand (keep the
styled one). Add a method for your own subclass of `stylish` with
[`S7::method()`](https://rconsortium.github.io/S7/reference/method.html).

``` r

library(S7)

# a subclass that tags the result of arithmetic in `other`
tagged <- new_class("tagged", parent = stylish)

method(combine_styles, list(tagged, tagged)) <- function(x, y, ...) {
  s <- style(x)
  s$other$op <- rep("computed", length(unstyle(x)))
  s
}

t1 <- tagged(c(1, 2), font = list(bold = TRUE))
style(t1 + t1)$other$op
#> [1] "computed" "computed"
```
