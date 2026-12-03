# The style schema -------------------------------------------------------------
#
# A style is a nested list, one value per element of the styled vector at
# every leaf:
#
#   aes      how the value itself is drawn
#     font     family, size, bold, italic, underline, strike, vert_align, color
#     align    horizontal, vertical
#   cell     the box around the value
#     fill     a colour vector
#     border   left, right, top, bottom; each with style and color
#   comment  a stylish_comment vector (R/comment.R)
#   other    anything else, e.g. list(locked = TRUE); not validated
#
# style_schema() is the one place the standard styles are defined. Every leaf
# is a spec made by style_spec(): its prototype, its allowed values (for
# enumerations) and whether it is a colour.

style_spec <- function(ptype, values = NULL, color = FALSE) {
  structure(
    list(ptype = ptype, values = values, color = color),
    class = "stylish_spec"
  )
}

is_spec <- function(x) inherits(x, "stylish_spec")

border_styles <- c(
  "none", "thin", "medium", "thick", "dashed", "dotted", "double", "hair",
  "medium_dashed", "dash_dot", "medium_dash_dot", "dash_dot_dot",
  "medium_dash_dot_dot", "slant_dash_dot"
)

border_side_spec <- function() {
  list(
    style = style_spec(character(), border_styles),
    color = style_spec(character(), color = TRUE)
  )
}

style_schema <- function() {
  list(
    aes = list(
      font = list(
        family = style_spec(character()),
        size = style_spec(double()),
        bold = style_spec(logical()),
        italic = style_spec(logical()),
        underline = style_spec(
          character(),
          c("none", "single", "double", "single_accounting", "double_accounting")
        ),
        strike = style_spec(logical()),
        vert_align = style_spec(character(), c("baseline", "superscript", "subscript")),
        color = style_spec(character(), color = TRUE)
      ),
      align = list(
        horizontal = style_spec(
          character(),
          c("general", "left", "center", "right", "fill", "justify",
            "center_continuous", "distributed")
        ),
        vertical = style_spec(
          character(),
          c("top", "center", "bottom", "justify", "distributed")
        )
      )
    ),
    cell = list(
      fill = style_spec(character(), color = TRUE),
      border = list(
        left = border_side_spec(),
        right = border_side_spec(),
        top = border_side_spec(),
        bottom = border_side_spec()
      )
    )
  )
}

# Normalising ------------------------------------------------------------------

# A complete style for `n` elements from the user's (possibly partial) input:
# every standard leaf present with length `n` (NA where unset), comments as a
# stylish_comment vector, and `other` with every leaf recycled to `n`.
as_style <- function(style = list(), n, call = rlang::caller_env()) {
  if (is.null(style)) {
    style <- list()
  }
  check_named_list(style, "style", call = call)
  check_names(style, c("aes", "cell", "comment", "other"), "style", call = call)
  schema <- style_schema()
  cell <- style$cell
  if (!is.null(cell$border)) {
    cell$border <- expand_border(cell$border, call = call)
  }
  list(
    aes = normalise_group(style$aes, schema$aes, n, "aes", call),
    cell = normalise_group(cell, schema$cell, n, "cell", call),
    comment = as_stylish_comment(style$comment, n, arg = "comment", call = call),
    other = normalise_other(style$other, n, "other", call)
  )
}

normalise_group <- function(x, spec, n, path, call) {
  if (is_spec(spec)) {
    return(normalise_leaf(x, spec, n, path, call))
  }
  if (is.null(x)) {
    x <- list()
  }
  check_named_list(x, path, call = call)
  check_names(x, names(spec), path, call = call)
  out <- lapply(names(spec), function(nm) {
    normalise_group(x[[nm]], spec[[nm]], n, paste0(path, "$", nm), call)
  })
  names(out) <- names(spec)
  out
}

normalise_leaf <- function(x, spec, n, path, call) {
  if (is.null(x)) {
    return(vctrs::vec_init(spec$ptype, n))
  }
  if (is.list(x)) {
    cli::cli_abort(
      "{.arg {path}} must be a vector, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  # TRUE/FALSE as underline means single/none
  if (identical(path, "aes$font$underline") && is.logical(x)) {
    x <- ifelse(x, "single", "none")
  }
  if (spec$color) {
    x <- as_color(x, path, call = call)
  }
  x <- vctrs::vec_cast(x, spec$ptype, x_arg = path, call = call)
  x <- recycle_style(x, n, path, call)
  if (!is.null(spec$values)) {
    bad <- unique(x[!is.na(x) & !x %in% spec$values])
    if (length(bad) > 0L) {
      cli::cli_abort(
        c(
          "{.arg {path}} has unknown value{?s} {.val {bad}}.",
          "i" = "Use {.or {.val {spec$values}}}."
        ),
        call = call
      )
    }
  }
  x
}

normalise_other <- function(x, n, path, call) {
  if (is.null(x)) {
    return(list())
  }
  if (is_group(x)) {
    check_named_list(x, path, call = call)
    out <- lapply(names(x), function(nm) {
      normalise_other(x[[nm]], n, paste0(path, "$", nm), call)
    })
    names(out) <- names(x)
    return(out)
  }
  recycle_style(x, n, path, call)
}

# Styles are given per element: length 1 is recycled, length n is used as is.
recycle_style <- function(x, n, path, call) {
  size <- vctrs::vec_size(x)
  if (size != 1L && size != n) {
    cli::cli_abort(
      "{.arg {path}} must have length 1 or {n} (one per element), not {size}.",
      call = call
    )
  }
  vctrs::vec_recycle(x, n)
}

# A border given as `style`/`color` for all four sides, with optional
# per-side lists overriding them, as list(left = , right = , top = , bottom = ).
expand_border <- function(border, call) {
  sides <- c("left", "right", "top", "bottom")
  check_named_list(border, "cell$border", call = call)
  check_names(border, c("style", "color", sides), "cell$border", call = call)
  out <- list()
  for (side in sides) {
    given <- border[[side]]
    if (!is.null(given)) {
      check_named_list(given, paste0("cell$border$", side), call = call)
    }
    out[[side]] <- list(
      style = given$style %||% border$style,
      color = given$color %||% border$color
    )
    out[[side]] <- c(out[[side]], given[setdiff(names(given), c("style", "color"))])
    out[[side]] <- out[[side]][!vapply(out[[side]], is.null, logical(1))]
  }
  out
}

# Colours ----------------------------------------------------------------------

# "#RRGGBB" from "#RGB", "#RRGGBB", "#RRGGBBAA" or an R colour name.
as_color <- function(x, path, call) {
  if (is.logical(x) && all(is.na(x))) {
    return(rep(NA_character_, length(x)))
  }
  if (!is.character(x)) {
    cli::cli_abort(
      "{.arg {path}} must be a colour, e.g. {.val #FF0000} or {.val red}, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  out <- rep(NA_character_, length(x))
  ok <- !is.na(x)
  rgb <- tryCatch(
    grDevices::col2rgb(x[ok]),
    error = function(e) {
      cli::cli_abort("{.arg {path}} has an unknown colour.", parent = e, call = call)
    }
  )
  out[ok] <- sprintf("#%02X%02X%02X", rgb[1L, ], rgb[2L, ], rgb[3L, ])
  out
}

# Helpers ----------------------------------------------------------------------

# A group of styles is a bare (unclassed) list; anything else is a leaf.
is_group <- function(x) {
  is.list(x) && !is.object(x)
}

check_named_list <- function(x, arg, call) {
  if (!is_group(x) || (length(x) > 0L && (is.null(names(x)) || any(!nzchar(names(x)))))) {
    cli::cli_abort(
      "{.arg {arg}} must be a named list, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
}

check_names <- function(x, allowed, arg, call) {
  bad <- setdiff(names(x), allowed)
  if (length(bad) > 0L) {
    cli::cli_abort(
      c(
        "Unknown {.arg {arg}} style{?s}: {.field {bad}}.",
        "i" = "Use {.or {.field {allowed}}}.",
        "i" = if (!arg %in% c("style", "other")) "Put other styles in {.arg other}."
      ),
      call = call
    )
  }
}

# Apply `f` to every leaf of a style (a nested list), keeping its shape.
map_leaves <- function(x, f) {
  if (is_group(x)) {
    out <- lapply(x, map_leaves, f = f)
    names(out) <- names(x)
    return(out)
  }
  f(x)
}

# Apply `f` to matching leaves of two styles of the same shape.
map2_leaves <- function(x, y, f) {
  if (is_group(x)) {
    nms <- union(names(x), names(y))
    out <- lapply(nms, function(nm) map2_leaves(x[[nm]], y[[nm]], f))
    names(out) <- nms
    return(out)
  }
  f(x, y)
}

# Slice every leaf of a style.
slice_style <- function(style, i) {
  map_leaves(style, function(leaf) vctrs::vec_slice(leaf, i))
}
