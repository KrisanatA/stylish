# vctrs support ------------------------------------------------------------------
#
# vctrs (and so tibble and dplyr) sees a stylish vector through its proxy: a
# data frame with the data in column `data` and the styles in column
# `style`, a data frame nested like the style list (groups become data frame
# columns). Slicing, combining and reordering the proxy keeps every element's
# style with its value. Equality, ordering and grouping use the data alone.

#' @export
vec_proxy.stylish <- function(x, ...) {
  data <- unstyle(x)
  n <- vctrs::vec_size(data)
  vctrs::new_data_frame(list(data = data, style = style_to_df(style(x), n)), n = n)
}

#' @export
vec_restore.stylish <- function(x, to, ...) {
  new_stylish(x$data, df_to_style(x$style), like = to)
}

#' @export
vec_proxy_equal.stylish <- function(x, ...) {
  vctrs::vec_proxy_equal(unstyle(x))
}

#' @export
vec_proxy_compare.stylish <- function(x, ...) {
  vctrs::vec_proxy_compare(unstyle(x))
}

#' @export
vec_proxy_order.stylish <- function(x, ...) {
  vctrs::vec_proxy_order(unstyle(x))
}

#' @export
vec_ptype2.stylish.stylish <- function(x, y, ...) {
  data <- vctrs::vec_ptype2(unstyle(x), unstyle(y), ...)
  style <- combine_rows(list(slice_style(style(x), 0L), slice_style(style(y), 0L)), c(0L, 0L))
  new_stylish(data, style, like = x)
}

#' @export
vec_cast.stylish.stylish <- function(x, to, ...) {
  data <- vctrs::vec_cast(unstyle(x), unstyle(to), ...)
  n <- vctrs::vec_size(data)
  # add the styles `to` has and `x` lacks (from `other`), unset
  style <- map2_leaves(style(to), style(x), function(proto, leaf) {
    leaf %||% vctrs::vec_init(proto, n)
  })
  new_stylish(data, style, like = to)
}

#' @export
vec_ptype_full.stylish <- function(x, ...) {
  paste0("stylish<", vctrs::vec_ptype_full(unstyle(x)), ">")
}

# A style list as nested data frames with `n` rows, and back.
style_to_df <- function(style, n) {
  if (is_group(style)) {
    cols <- lapply(style, style_to_df, n = n)
    names(cols) <- names(style)
    return(vctrs::new_data_frame(cols, n = n))
  }
  style
}

df_to_style <- function(df) {
  # groups are plain data frames; leaves never are
  if (identical(class(df), "data.frame")) {
    out <- lapply(unclass(df), df_to_style)
    attr(out, "row.names") <- NULL
    return(out)
  }
  df
}

# Stylish and plain vectors combine to stylish: the plain values get unset
# styles. Registered in .onLoad() for the common data types, both ways round.
ptype2_stylish_plain <- function(x, y, ...) {
  data <- vctrs::vec_ptype2(unstyle(x), unstyle(y), ...)
  like <- if (is_stylish(x)) x else y
  new_stylish(data, slice_style(style(like), 0L), like = like)
}

cast_plain_to_stylish <- function(x, to, ...) {
  data <- vctrs::vec_cast(x, unstyle(to), ...)
  n <- vctrs::vec_size(data)
  new_stylish(data, map_leaves(style(to), function(proto) vctrs::vec_init(proto, n)), like = to)
}

stylish_plain_types <- c("logical", "integer", "double", "character", "factor", "Date", "POSIXct")

register_vctrs_methods <- function() {
  for (type in stylish_plain_types) {
    registerS3method("vec_ptype2", paste0("stylish.", type), ptype2_stylish_plain, envir = asNamespace("vctrs"))
    registerS3method("vec_ptype2", paste0(type, ".stylish"), ptype2_stylish_plain, envir = asNamespace("vctrs"))
    registerS3method("vec_cast", paste0("stylish.", type), cast_plain_to_stylish, envir = asNamespace("vctrs"))
  }
}
