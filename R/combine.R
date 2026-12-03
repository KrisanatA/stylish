#' @include stylish.R
NULL

# Arithmetic and other operations ----------------------------------------------
#
# Operations work on the data. The result's styles come from
# combine_styles(), an S7 generic dispatching on both operands, so how styles
# combine can be defined for stylish x stylish, stylish x other and
# other x stylish (and extended by subclasses):
#
# * stylish x stylish: element by element, styles that match are kept and
#   styles that differ are dropped (e.g. red & bold + red & italic is red).
# * stylish x anything else: the stylish operand's styles are kept.
#
# Comparisons (==, <, ...) and logical operators (&, |, !) return plain
# logical vectors: they are questions about the data, not new styled values.

#' Combine the styles of two operands
#'
#' `combine_styles()` is the S7 generic giving the styles of the result of
#' an operation such as `x + y`. It dispatches on both operands. For two
#' [stylish][new_style] vectors, styles that match (element by element)
#' are kept and those that differ are dropped. For a stylish vector and any
#' other value, the stylish vector's styles are kept.
#'
#' Methods for subclasses of `stylish` can be added with [S7::method()].
#'
#' @param x,y The operands, recycled to a common size `n`.
#' @param ... Unused, for extensions.
#' @return A style list (see [style()]) for `n` elements.
#' @examples
#' x <- new_style(1:2, aes = list(font = list(color = "red", bold = TRUE)))
#' y <- new_style(1:2, aes = list(font = list(color = "red", italic = TRUE)))
#' style(x + y)$aes$font[c("color", "bold", "italic")]
#' @export
combine_styles <- new_generic("combine_styles", c("x", "y"))

method(combine_styles, list(stylish, stylish)) <- function(x, y, ...) {
  map2_leaves(style(x), style(y), keep_matching)
}

method(combine_styles, list(stylish, class_any)) <- function(x, y, ...) {
  style(x)
}

method(combine_styles, list(class_any, stylish)) <- function(x, y, ...) {
  style(y)
}

# Element by element: the value where both agree, unset where they differ.
keep_matching <- function(x, y) {
  if (is.null(x) || is.null(y)) {
    proto <- x %||% y
    return(vctrs::vec_init(proto, vctrs::vec_size(proto)))
  }
  same <- vctrs::vec_equal(x, y, na_equal = TRUE)
  if (is.list(x)) {
    # note threads: kept when identical
    same <- mapply(identical, vctrs::vec_data(x), vctrs::vec_data(y))
  }
  vctrs::vec_assign(x, !same, vctrs::vec_init(x, sum(!same)))
}

recycle_stylish <- function(x, n) {
  if (vctrs::vec_size(unstyle(x)) == n) x else x[rep_len(seq_along(unstyle(x)), n)]
}

#' @export
Ops.stylish <- function(e1, e2) {
  unary <- nargs() == 1L
  v1 <- unstyle(e1)
  v2 <- if (unary) NULL else unstyle(e2)
  value <- if (unary) get(.Generic)(v1) else get(.Generic)(v1, v2)
  if (.Generic %in% c("==", "!=", "<", ">", "<=", ">=", "&", "|", "!")) {
    return(value)
  }
  n <- vctrs::vec_size(value)
  if (unary) {
    return(new_stylish(value, style(recycle_stylish(e1, n)), like = e1))
  }
  if (is_stylish(e1)) e1 <- recycle_stylish(e1, n)
  if (is_stylish(e2)) e2 <- recycle_stylish(e2, n)
  new_stylish(value, combine_styles(e1, e2), like = if (is_stylish(e1)) e1 else e2)
}

# Let Ops.stylish handle stylish operands even when the other operand has
# its own Ops method (e.g. a stylish date minus a plain date).
#' @exportS3Method base::chooseOpsMethod
chooseOpsMethod.stylish <- function(x, y, mx, my, cl, reverse) TRUE

#' @export
Math.stylish <- function(x, ...) {
  value <- get(.Generic)(unstyle(x), ...)
  if (vctrs::vec_size(value) != vctrs::vec_size(unstyle(x))) {
    return(value)
  }
  new_stylish(value, style(x), like = x)
}

#' @export
Summary.stylish <- function(..., na.rm = FALSE) {
  args <- lapply(list(...), unstyle)
  do.call(.Generic, c(args, na.rm = na.rm))
}

#' @export
mean.stylish <- function(x, ...) {
  mean(unstyle(x), ...)
}

#' @exportS3Method stats::median
median.stylish <- function(x, na.rm = FALSE, ...) {
  stats::median(unstyle(x), na.rm = na.rm, ...)
}

#' @exportS3Method stats::quantile
quantile.stylish <- function(x, ...) {
  stats::quantile(unstyle(x), ...)
}

#' @export
summary.stylish <- function(object, ...) {
  summary(unstyle(object), ...)
}
