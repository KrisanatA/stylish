# The stylish class --------------------------------------------------------------
#
# A stylish vector wraps the data: the object *is* the data (any vector:
# numbers, text, factors, dates, ...) with its styles as S7 properties.
# Its class is c("stylish", <the data's own classes>, "S7_object"), so
# methods for the data (format.Date, levels(), as.character.factor, lm(),
# ...) keep working, and the data's attributes are kept.
#
# The properties are the four parts of a style (see R/schema.R):
#   @font   how the value's text is drawn: family, size, bold, ...
#   @cell   the box around it: fill, align, border
#   @note   a stylish_note vector of note threads
#   @other  any other styles, unvalidated
# Each is stored as an attribute of the same name. Internally the code works
# on the style list that style() gathers from them, and new_stylish() splits
# it back.

# The parent of the S7 class: an S3 class whose "constructor" accepts any
# vector, so the stylish class can wrap data of any type. The class is
# replaced by the data's own classes in new_stylish().
stylish_data <- new_S3_class("stylish_data", constructor = function(.data) .data)

#' @rdname new_style
#' @usage NULL
#' @export
stylish <- new_class(
  "stylish",
  parent = stylish_data,
  package = NULL,
  properties = list(
    font = new_property(class_list, validator = function(value) {
      check_part_names(value, "font")
    }),
    cell = new_property(class_list, validator = function(value) {
      check_part_names(value, "cell")
    }),
    note = new_S3_class("stylish_note"),
    other = class_list
  ),
  constructor = function(.data = logical(), font = list(), cell = list(),
                         note = NULL, other = list()) {
    .data <- unstyle(.data)
    style <- as_style(
      list(font = font, cell = cell, note = note, other = other),
      vctrs::vec_size(.data)
    )
    # marked as the S3 parent for new_object(); the data's own classes are
    # restored below
    parent <- structure(.data, class = c("stylish_data", oldClass(.data)))
    obj <- new_object(
      parent,
      font = style$font, cell = style$cell, note = style$note, other = style$other
    )
    class(obj) <- c("stylish", oldClass(.data), "S7_object")
    obj
  },
  validator = function(self) {
    n <- vctrs::vec_size(unstyle(self))
    sizes <- unlist(map_leaves(style(self), vctrs::vec_size))
    bad <- names(sizes)[sizes != n]
    if (length(bad) > 0L) {
      paste0("Every style must have one value per element (", n, "), ",
             "not ", paste(gsub(".", "$", bad, fixed = TRUE), collapse = ", "), ". ",
             "Use `style(x)$... <- value` to recycle a single value.")
    }
  }
)

style_parts <- c("font", "cell", "note", "other")

# The standard properties or groups of a part, as the property validators
# check them.
check_part_names <- function(value, part) {
  expected <- names(style_schema()[[part]])
  if (!identical(names(value), expected)) {
    paste0("must have ", paste(expected, collapse = ", "), ".")
  }
}

# A stylish vector of `data` with a complete `style` (as made by as_style()).
# Builds the object directly (as new_object() would, without the
# validator), as it is called for every subset and operation.
# `like` is a stylish vector whose S7 class (e.g. a subclass of stylish) the
# result keeps.
new_stylish <- function(data, style, like = NULL) {
  data <- unstyle(data)
  if (!is_stylish(like)) {
    like <- stylish_prototype()
  }
  cls <- class(like)
  prefix <- cls[seq_len(match("stylish", cls))]
  # S7's own attributes (which differ between S7 versions)
  s7 <- s7_attributes(like)
  for (nm in names(s7)) {
    attr(data, nm) <- s7[[nm]]
  }
  for (part in style_parts) {
    attr(data, part) <- style[[part]]
  }
  class(data) <- c(prefix, oldClass(data), "S7_object")
  data
}

s7_attributes <- function(x) {
  a <- attributes(x)
  a[grepl("^_?S7_", names(a))]
}

# A stylish vector made by the S7 constructor, to copy S7's attributes from.
stylish_prototype <- local({
  proto <- NULL
  function() {
    if (is.null(proto)) proto <<- stylish()
    proto
  }
})

#' Styled vectors
#'
#' `new_style()` wraps a vector with styles: the font of each value, the
#' cell around it (fill, alignment, borders) and notes. The result
#' is a `stylish` vector that behaves like the data in computations, and
#' keeps each element's style through subsetting, combining, sorting and
#' data frame verbs.
#'
#' Every style is given per element: a value of length 1 is used for every
#' element, otherwise give one value per element (`NA` for unset).
#'
#' @section Standard styles:
#' Styles are grouped by what they describe:
#'
#' * `font`: `family` (e.g. `"Calibri"`), `size` (points), `bold`,
#'   `italic`, `strike` (logical), `underline` (`"none"`, `"single"`,
#'   `"double"`, `"single_accounting"`, `"double_accounting"`; `TRUE` means
#'   `"single"`), `vert_align` (`"baseline"`, `"superscript"`,
#'   `"subscript"`), `color`.
#' * `cell$fill`: the fill colour of the cell.
#' * `cell$align`: `horizontal` (`"general"`, `"left"`, `"center"`,
#'   `"right"`, `"fill"`, `"justify"`, `"center_continuous"`,
#'   `"distributed"`), `vertical` (`"top"`, `"center"`, `"bottom"`,
#'   `"justify"`, `"distributed"`).
#' * `cell$border`: `left`, `right`, `top` and `bottom`, each a list of
#'   `style` (`"none"`, `"thin"`, `"medium"`, `"thick"`, `"dashed"`,
#'   `"dotted"`, `"double"`, `"hair"`, ...) and `color`. A `style` or
#'   `color` given directly in `border` applies to all four sides, and a
#'   side's own values override it.
#'
#' Colours are `"#RRGGBB"` strings or R colour names (e.g. `"red"`), and are
#' stored as `"#RRGGBB"`.
#'
#' @param x A vector.
#' @param font A list of font styles for the value (see below).
#' @param cell A list of styles for the cell: `fill`, `align` and `border`
#'   (see below).
#' @param note Notes: a character vector (one note per element,
#'   `NA` for none), or a list with one element per element of `x`, each
#'   `NULL` (none), a string, or a data frame of a note thread with a
#'   `text` column and optionally `author` and `time`.
#' @param other A named list of any other styles (e.g. `list(locked =
#'   TRUE)`), which are kept with the data but not validated or shown.
#' @return A `stylish` vector.
#' @seealso [style()] to get and change styles, [unstyle()] to remove them,
#'   [reply()] to reply to notes.
#' @examples
#' x <- new_style(
#'   c(12.1, 13.4, 99),
#'   font = list(family = "Calibri", size = 11, bold = c(FALSE, FALSE, TRUE)),
#'   cell = list(
#'     fill = c(NA, NA, "yellow"),
#'     align = list(horizontal = "center"),
#'     border = list(bottom = list(style = "double"))
#'   ),
#'   note = c(NA, NA, "Sensor fault?")
#' )
#' x
#' x * 2
#' x$font$bold
#' x$cell$border$bottom$style
#' x$note
#' @export
new_style <- function(x, font = list(), cell = list(), note = NULL, other = list()) {
  style <- list(font = font, cell = cell, note = note, other = other)
  new_stylish(x, as_style(style, vctrs::vec_size(x)))
}

#' Add styles to a vector
#'
#' `add_style()` sets the styles it is given and keeps every other style of
#' `x`, while [new_style()] replaces them all. For example,
#' `add_style(x, cell = list(fill = "yellow"))` fills the cells and keeps
#' the font, borders and notes of `x`. A plain vector becomes a
#' [stylish][new_style] one.
#'
#' Styles are given as in [new_style()], and only the properties named are
#' changed: `cell = list(border = list(style = "thin"))` sets the line style
#' of every side and keeps their colours. Each value replaces the old one in
#' every element (`NA` unsets it), with length 1 recycled. The result is
#' validated like [new_style()].
#'
#' To style some elements only, combine with [dplyr::if_else()] or
#' [dplyr::case_when()]. Base [ifelse()] drops the styles, as it builds
#' its result from the (plain) condition.
#'
#' @inheritParams new_style
#' @return A `stylish` vector.
#' @seealso [new_style()] to replace every style, [style()] to change a
#'   single style.
#' @examples
#' x <- new_style(c(3, 8, 1, 6), font = list(bold = c(TRUE, FALSE, FALSE, TRUE)))
#' y <- add_style(x, cell = list(fill = "yellow"))
#' y$font$bold
#' y$cell$fill
#'
#' @examplesIf requireNamespace("dplyr", quietly = TRUE)
#' # highlight the values above 5
#' dplyr::if_else(x > 5, add_style(x, cell = list(fill = "yellow")), x)
#' @export
add_style <- function(x, font = list(), cell = list(), note = NULL, other = list()) {
  call <- rlang::current_env()
  old <- style(x)
  new <- old
  if (!is.null(note)) {
    new$note <- note
  }
  # a border style or colour for every side is set on each side
  if (is_group(cell) && !is.null(cell$border)) {
    cell$border <- expand_border(cell$border, call = call)
  }
  new$font <- modify_style(old$font, font, "font", call)
  new$cell <- modify_style(old$cell, cell, "cell", call)
  new$other <- modify_style(old$other, other, "other", call)
  new_stylish(x, as_style(new, vctrs::vec_size(unstyle(x)), call = call), like = x)
}

# `old` with the leaves given in `new` replaced, recursing into groups.
modify_style <- function(old, new, path, call) {
  if (is.null(new)) {
    return(old)
  }
  if (!is_group(new) || !is_group(old)) {
    return(new)
  }
  check_named_list(new, path, call = call)
  for (nm in names(new)) {
    old[[nm]] <- modify_style(old[[nm]], new[[nm]], paste0(path, "$", nm), call)
  }
  old
}

#' Get, set and remove styles
#'
#' `style()` returns the styles of a vector as a list of `font`, `cell`,
#' `note` and `other`, with one value per element at every level (see
#' [new_style()]). Vectors without styles have every style unset.
#'
#' `style<-` replaces the styles, validating them as [new_style()] does, and
#' turns a plain vector into a [stylish][new_style] one. Change a single
#' style with e.g. `style(x)$cell$fill <- "red"`.
#'
#' `x$font`, `x$cell`, `x$note` and `x$other` are shortcuts for
#' `style(x)$font` and so on, both to get and to set: `x$cell$fill <- "red"`
#' recycles and validates like `style<-`.
#'
#' `unstyle()` returns the data without its styles.
#'
#' @param x A vector.
#' @param value A list of styles: `font`, `cell`, `note` and `other`.
#' @return `style()`: a list. `style<-`: a stylish vector. `unstyle()`: the
#'   data. `is_stylish()`: `TRUE` or `FALSE`.
#' @examples
#' x <- new_style(1:3, font = list(bold = TRUE))
#' style(x)$font$bold
#'
#' style(x)$cell$fill <- c("red", NA, NA)
#' x$font$italic <- TRUE
#' style(x)$note <- "checked"
#' x
#'
#' unstyle(x)
#' @export
style <- function(x) {
  if (is_stylish(x)) {
    return(list(font = x@font, cell = x@cell, note = x@note, other = x@other))
  }
  as_style(list(), vctrs::vec_size(x))
}

#' @rdname style
#' @export
`style<-` <- function(x, value) {
  # report errors as from `style<-` without deparsing the whole value
  call <- quote(`style<-`(x, value))
  new_stylish(x, as_style(value, vctrs::vec_size(unstyle(x)), call = call), like = x)
}

#' @rdname style
#' @export
unstyle <- function(x) {
  if (!inherits(x, "stylish")) {
    return(x)
  }
  for (part in style_parts) {
    attr(x, part) <- NULL
  }
  for (nm in names(s7_attributes(x))) {
    attr(x, nm) <- NULL
  }
  # drop the stylish class and its subclasses, keeping the data's classes
  cls <- oldClass(x)
  cls <- setdiff(cls[-seq_len(match("stylish", cls))], c("stylish_data", "S7_object"))
  class(x) <- if (length(cls) > 0L) cls else NULL
  x
}

#' @rdname style
#' @export
is_stylish <- function(x) {
  inherits(x, "stylish")
}

# Vector methods ---------------------------------------------------------------

#' @export
`[.stylish` <- function(x, i, ...) {
  data <- unstyle(x)
  if (missing(i)) {
    return(x)
  }
  idx <- vctrs::vec_as_location(i, vctrs::vec_size(data), names = names(data))
  new_stylish(data[idx], slice_style(style(x), idx), like = x)
}

#' @export
`[<-.stylish` <- function(x, i, value) {
  data <- unstyle(x)
  style <- style(x)
  idx <- if (missing(i)) {
    seq_along(data)
  } else if (is.numeric(i) && all(i > 0, na.rm = TRUE)) {
    # positions past the end grow the vector, as for base vectors
    as.integer(i)
  } else {
    vctrs::vec_as_location(i, length(data), names = names(data))
  }
  # growing the data grows the styles with unset values
  n <- max(length(data), idx, 0L)
  style <- grow_style(style, n)
  if (is_stylish(value)) {
    new <- vctrs::vec_recycle(value, length(idx))
    style <- map2_leaves(style, slice_style(style(new), seq_along(idx)), function(old, new) {
      if (is.null(old)) {
        old <- vctrs::vec_init(new, n)
      }
      if (!is.null(new)) {
        vctrs::vec_slice(old, idx) <- new
      }
      old
    })
    value <- unstyle(value)
  }
  data[idx] <- value
  new_stylish(data, style, like = x)
}

grow_style <- function(style, n) {
  map_leaves(style, function(leaf) {
    size <- vctrs::vec_size(leaf)
    if (size < n) {
      leaf <- vctrs::vec_c(leaf, vctrs::vec_init(leaf, n - size))
    }
    leaf
  })
}

#' @rdname style
#' @param name A part of the style: `font`, `cell`, `note` or `other`.
#' @export
`$.stylish` <- function(x, name) {
  if (name %in% style_parts) {
    return(style(x)[[name]])
  }
  data <- unstyle(x)
  if (is.recursive(data)) {
    return(data[[name, exact = FALSE]])
  }
  cli::cli_abort(c(
    "{.code ${name}} is not a part of a style.",
    "i" = "Use {.or {.code ${style_parts}}}."
  ))
}

#' @rdname style
#' @export
`$<-.stylish` <- function(x, name, value) {
  if (name %in% style_parts) {
    s <- style(x)
    s[[name]] <- value
    style(x) <- s
    return(x)
  }
  data <- unstyle(x)
  if (!is.recursive(data)) {
    cli::cli_abort(c(
      "{.code ${name}} is not a part of a style.",
      "i" = "Use {.or {.code ${style_parts}}}."
    ))
  }
  data[[name]] <- value
  new_stylish(data, style(x), like = x)
}

#' @export
`[[.stylish` <- function(x, i, ...) {
  unstyle(x)[[i, ...]]
}

#' @export
c.stylish <- function(...) {
  dots <- list(...)
  sizes <- vapply(dots, vctrs::vec_size, integer(1))
  styles <- lapply(dots, style)
  data <- do.call(c, lapply(dots, unstyle))
  new_stylish(data, combine_rows(styles, sizes), like = dots[[1]])
}

#' @export
rep.stylish <- function(x, ...) {
  idx <- rep(seq_along(unstyle(x)), ...)
  x[idx]
}

#' @export
rev.stylish <- function(x) {
  x[rev(seq_along(unstyle(x)))]
}

#' @export
unique.stylish <- function(x, ...) {
  x[!duplicated(unstyle(x), ...)]
}

#' @export
as.list.stylish <- function(x, ...) {
  lapply(seq_along(unstyle(x)), function(i) x[i])
}

#' @export
as.data.frame.stylish <- function(x, row.names = NULL, optional = FALSE, ...,
                                  nm = deparse1(substitute(x))) {
  out <- list(x)
  if (!optional) {
    names(out) <- nm
  }
  attr(out, "row.names") <- .set_row_names(length(unstyle(x)))
  class(out) <- "data.frame"
  out
}

# The styles of several stylish vectors, end to end: leaves present in some
# styles only (in `other`) are unset elsewhere.
combine_rows <- function(styles, sizes) {
  combine <- function(leaves) {
    proto <- Find(Negate(is.null), leaves)
    leaves <- Map(function(leaf, n) leaf %||% vctrs::vec_init(proto, n), leaves, sizes)
    vctrs::vec_c(!!!leaves)
  }
  walk <- function(nodes) {
    first <- Find(Negate(is.null), nodes)
    if (is_group(first)) {
      nms <- unique(unlist(lapply(nodes, names)))
      out <- lapply(nms, function(nm) walk(lapply(nodes, function(node) node[[nm]])))
      names(out) <- nms
      return(out)
    }
    combine(nodes)
  }
  walk(styles)
}
