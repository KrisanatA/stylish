# Printing -----------------------------------------------------------------------
#
# format() gives the data's plain text, so stylish vectors format like their
# data everywhere (data frames, paste(), ...). Printing, and tibble columns,
# show each element with its styles applied as ANSI escapes where the
# console supports colour: font colour, fill as the background colour, bold,
# italic, underline and strikethrough, alignment as padding, and left/right
# borders as box-drawing lines. Elements with notes are marked with `*`,
# and print() lists the notes below the values.

#' @export
format.stylish <- function(x, ...) {
  format(unstyle(x), ...)
}

#' @export
as.character.stylish <- function(x, ...) {
  as.character(unstyle(x), ...)
}

#' @export
print.stylish <- function(x, ...) {
  data <- unstyle(x)
  n <- vctrs::vec_size(data)
  cat("<stylish<", vctrs::vec_ptype_abbr(data), ">[", n, "]>\n", sep = "")
  if (n == 0L) {
    return(invisible(x))
  }
  text <- format_cells(x)
  width <- max(cli::ansi_nchar(text), 1L)
  text <- cli::ansi_align(text, width, align = "left")
  index <- paste0("[", seq_len(n), "]")
  per_line <- max(1L, (cli::console_width() - max(nchar(index)) - 1L) %/% (width + 1L))
  for (start in seq(1L, n, by = per_line)) {
    i <- start:min(n, start + per_line - 1L)
    cat(
      formatC(index[[start]], width = max(nchar(index))), " ",
      paste(text[i], collapse = " "), "\n",
      sep = ""
    )
  }
  notes <- format(style(x)$note)
  has <- !is.na(notes)
  if (any(has)) {
    cat(cli::col_grey("# Notes:"), "\n", sep = "")
    for (i in which(has)) {
      cat(cli::col_grey(paste0("#   [", i, "] ", notes[[i]])), "\n", sep = "")
    }
  }
  invisible(x)
}

# Each element's text with its styles applied, padded to a common width
# following its horizontal alignment, with borders and a note marker. The
# values are formatted like the data prints with base R; tibble columns use
# the data's own pillar shaft instead (see format.pillar_shaft_stylish()).
format_cells <- function(x) {
  data <- unstyle(x)
  # unpadded, so each value can be aligned on its own
  text <- format(data, trim = TRUE, justify = "none")
  text[is.na(text)] <- "NA"
  general <- if (is.numeric(data) || inherits(data, c("Date", "POSIXt"))) "right" else "left"
  style_cells(text, style(x), max(cli::ansi_nchar(text), 0L), general)
}

# The styling pipeline shared by print() and tibble columns. `text` is each
# value's text (possibly with SGR from pillar), `width` the width to pad it
# to, and `general` the alignment for "general" or unset alignment.
style_cells <- function(text, s, width, general) {
  text <- pad_align(text, width, s$cell$align$horizontal, general)
  text <- style_text(text, s)
  text <- add_borders(text, s$cell$border)
  marked <- has_note(s$note)
  text[marked] <- paste0(text[marked], cli::col_grey("*"))
  text[!marked & any(marked)] <- paste0(text[!marked & any(marked)], " ")
  text
}

# The columns style_cells() adds around the padded value: one on each side
# for borders, one for the note marker.
cell_extra <- function(s) {
  border <- s$cell$border
  has_border <- any(!is.na(border$left$style) & border$left$style != "none") ||
    any(!is.na(border$right$style) & border$right$style != "none")
  2L * has_border + any(has_note(s$note))
}

# Pad text to `width`: "left", "right" and "center" as given; otherwise
# ("general" or unset) as `general`: numbers to the right and text to the
# left, as in a spreadsheet, or the alignment pillar chose.
pad_align <- function(text, width, align, general) {
  explicit <- align %in% c("left", "right", "center")
  align <- ifelse(explicit, align, general)
  out <- text
  for (a in c("left", "right", "center")) {
    i <- align == a
    # set alignments re-align the bare value (pillar pads numbers to line
    # up their decimal points); "general" keeps pillar's alignment
    if (any(i & explicit)) {
      text[i & explicit] <- cli::ansi_trimws(text[i & explicit])
    }
    out[i] <- cli::ansi_align(text[i], width, align = a)
  }
  out
}

# Apply font and fill styles with ANSI escapes. Black text without a fill is
# left in the console's colour, as the usual black font would be unreadable
# on a dark background.
style_text <- function(text, s) {
  if (cli::num_ansi_colors() <= 1L || length(text) == 0L) {
    return(text)
  }
  font <- s$font
  fill <- !is.na(s$cell$fill)
  color <- !is.na(font$color) & (toupper(font$color) != "#000000" | fill)
  underline <- !is.na(font$underline) & font$underline != "none"
  for (i in seq_along(text)) {
    out <- text[[i]]
    if (color[[i]]) out <- ansi_color(font$color[[i]])(out)
    if (fill[[i]]) out <- ansi_color(s$cell$fill[[i]], bg = TRUE)(out)
    if (font$bold[[i]] %in% TRUE) out <- cli::style_bold(out)
    if (font$italic[[i]] %in% TRUE) out <- cli::style_italic(out)
    if (underline[[i]]) out <- cli::style_underline(out)
    if (font$strike[[i]] %in% TRUE) out <- cli::style_strikethrough(out)
    text[[i]] <- out
  }
  text
}

# A cli style for a "#RRGGBB" colour, ignoring colours it can't use.
ansi_color <- function(color, bg = FALSE) {
  tryCatch(cli::make_ansi_style(color, bg = bg), error = function(e) identity)
}

# Left and right borders as box-drawing lines beside the text; elements
# without them get spaces so the values stay aligned.
add_borders <- function(text, border) {
  left <- border_char(border$left$style)
  right <- border_char(border$right$style)
  if (all(left == "") && all(right == "")) {
    return(text)
  }
  pad <- function(chars) ifelse(chars == "", " ", chars)
  paste0(pad(left), text, pad(right))
}

border_char <- function(style) {
  chars <- c(
    thin = "\u2502", hair = "\u2502", dotted = "\u250a", dashed = "\u2506",
    dash_dot = "\u2506", dash_dot_dot = "\u2506", slant_dash_dot = "\u2506",
    medium = "\u2503", thick = "\u2503", medium_dashed = "\u2507",
    medium_dash_dot = "\u2507", medium_dash_dot_dot = "\u2507",
    double = "\u2551"
  )
  out <- unname(chars[style])
  out[is.na(out)] <- ""
  out
}

# tibble ---------------------------------------------------------------------

# A tibble column formats the data with the data's own pillar shaft
# (decimal alignment, significant digits, truncation), then styles each cell
# to the full column width so fills and borders line up.
#' @exportS3Method pillar::pillar_shaft
pillar_shaft.stylish <- function(x, ...) {
  inner <- pillar::pillar_shaft(unstyle(x), ...)
  s <- style(x)
  extra <- cell_extra(s)
  width <- attr(inner, "width")
  min_width <- attr(inner, "min_width") %||% width
  pillar::new_pillar_shaft(
    list(inner = inner, style = s),
    width = width + extra,
    min_width = min_width + extra,
    class = "pillar_shaft_stylish"
  )
}

#' @export
format.pillar_shaft_stylish <- function(x, width, ...) {
  s <- x$style
  value_width <- width - cell_extra(s)
  inner <- format(x$inner, width = value_width)
  general <- attr(inner, "align") %||% "left"
  text <- as.character(unclass(inner))
  # a font colour replaces pillar's own colours (e.g. grey digits, red NA)
  recolour <- !is.na(s$font$color)
  text[recolour] <- cli::ansi_strip(text[recolour])
  pillar::new_ornament(style_cells(text, s, value_width, general), width = width, align = "left")
}

# The column type: the data's, marked with "~" as it is styled, e.g. <dbl~>.
#' @exportS3Method pillar::type_sum
type_sum.stylish <- function(x) {
  paste0(pillar::type_sum(unstyle(x)), "~")
}

#' @export
vec_ptype_abbr.stylish <- function(x, ...) {
  paste0(vctrs::vec_ptype_abbr(unstyle(x)), "~")
}

#' @exportS3Method utils::str
str.stylish <- function(object, ...) {
  cat(" <stylish> ")
  utils::str(unstyle(object), ...)
}
