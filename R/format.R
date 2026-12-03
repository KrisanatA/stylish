# Printing -----------------------------------------------------------------------
#
# format() gives the data's plain text, so stylish vectors format like their
# data everywhere (data frames, paste(), ...). Printing, and tibble columns,
# show each element with its styles applied as ANSI escapes (SGR) where the
# console supports colour:
#
#   font      colour, bold, italic, strikethrough; single and double
#             underline on the text, accounting underlines across the cell
#   cell      fill as the background; horizontal alignment as padding
#             (see align_as()); left/right borders as box-drawing lines in
#             their colour; bottom border as an underline (unless the font
#             is underlined, which takes priority) and top border as an
#             overline, across the cell
#   note      a `*` inside the right border, and a list below the values
#
# Not drawn, as a console line can't show them: font family, size and
# vertical alignment (superscript/subscript), vertical alignment of the
# cell, and the colour, weight and dashes of top/bottom borders.
#
# print() formats values like base R; tibble columns use the data's own
# pillar shaft. Both style cells with style_cells().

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
  # with left/right borders, cells touch: a missing border is already a
  # space, and neighbouring borders draw a line twice as thick (e.g. "||")
  sep <- if (has_side_borders(style(x))) "" else " "
  index <- paste0("[", seq_len(n), "]")
  per_line <- max(1L, (cli::console_width() - max(nchar(index)) - 1L) %/% (width + nchar(sep)))
  for (start in seq(1L, n, by = per_line)) {
    i <- start:min(n, start + per_line - 1L)
    cat(
      formatC(index[[start]], width = max(nchar(index))), " ",
      paste(text[i], collapse = sep), "\n",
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
#
# Font styles go on the value's text, then it is padded to the cell, then
# the cell styles (fill, accounting underline, top/bottom borders) go
# across the whole padded cell.
style_cells <- function(text, s, width, general) {
  align <- s$cell$align$horizontal
  explicit <- !is.na(align) & align != "general"
  # the padding pillar adds to line up decimal points, kept for "general"
  # alignment but outside the font styles; set alignments drop it
  plain <- cli::ansi_strip(text)
  lead <- nchar(plain) - nchar(sub("^ +", "", plain))
  trail <- nchar(plain) - nchar(sub(" +$", "", plain))
  lead[explicit] <- 0L
  trail[explicit] <- 0L
  core <- cli::ansi_trimws(text)
  text <- paste0(strrep(" ", lead), style_font(core, s), strrep(" ", trail))
  text <- pad_align(text, width, align, general)
  text <- style_cell(text, s)
  # the note marker sits inside the right border, like a spreadsheet's note
  # indicator in the cell's corner, so neighbouring borders can touch
  marked <- has_note(s$note)
  text[marked] <- paste0(text[marked], cli::col_grey("*"))
  text[!marked & any(marked)] <- paste0(text[!marked & any(marked)], " ")
  add_borders(text, s$cell$border)
}

# The columns style_cells() adds around the padded value: one on each side
# for borders, one for the note marker.
cell_extra <- function(s) {
  2L * has_side_borders(s) + any(has_note(s$note))
}

has_side_borders <- function(s) {
  border <- s$cell$border
  any(border_char(border$left$style) != "") || any(border_char(border$right$style) != "")
}

# Pad text to `width` following the horizontal alignment (see align_as()).
pad_align <- function(text, width, align, general) {
  align <- align_as(align, general)
  out <- text
  # "fill" repeats the value across the cell
  fill <- align == "fill" & cli::ansi_nchar(text) > 0L
  if (any(fill)) {
    reps <- ceiling(width / cli::ansi_nchar(text[fill]))
    out[fill] <- cli::ansi_substr(strrep(text[fill], reps), 1L, width)
    align[fill] <- "left"
  }
  align[align == "fill"] <- "left"
  for (a in c("left", "right", "center")) {
    i <- align == a
    out[i] <- cli::ansi_align(out[i], width, align = a)
  }
  out
}

# How each horizontal alignment is drawn on one line: "left", "right",
# "center" and "fill" as given; "center_continuous" (centred across empty
# neighbouring cells) and "distributed" as "center"; "justify" (spread over
# several lines) as "left"; "general" or unset as `general`: numbers to the
# right and text to the left, as in a spreadsheet, or the alignment pillar
# chose.
align_as <- function(align, general) {
  drawn <- c(
    left = "left", right = "right", center = "center", fill = "fill",
    center_continuous = "center", distributed = "center", justify = "left"
  )
  out <- unname(drawn[align])
  out[is.na(out)] <- general
  out
}

# SGR ------------------------------------------------------------------------
#
# Only codes that both cli (which measures and truncates styled text, also
# for pillar) and fansi (which turns the output into HTML for pkgdown) can
# carry are used. Underline is 4, and double underline 4 then 21: terminals
# that know 21 draw a double line, and fansi shows an underline. Bold is
# always opened after 21, as some terminals read 21 as "bold off". 4:2
# (curly/double underline), 58 (underline colour) and 73/74 (superscript,
# subscript) are never used: fansi warns about them.

colors_enabled <- function() {
  cli::num_ansi_colors() > 1L
}

# Font styles on the value's text. Black text without a fill is left in the
# console's colour, as the usual black font would be unreadable on a dark
# background.
style_font <- function(text, s) {
  if (!colors_enabled() || length(text) == 0L) {
    return(text)
  }
  font <- s$font
  fill <- !is.na(s$cell$fill)
  color <- !is.na(font$color) & (toupper(font$color) != "#000000" | fill)
  underline <- font$underline %in% c("single", "double")
  for (i in seq_along(text)) {
    out <- text[[i]]
    if (font$bold[[i]] %in% TRUE) out <- cli::style_bold(out)
    if (font$italic[[i]] %in% TRUE) out <- cli::style_italic(out)
    if (font$strike[[i]] %in% TRUE) out <- cli::style_strikethrough(out)
    if (color[[i]]) out <- ansi_color(font$color[[i]])(out)
    if (underline[[i]]) out <- sgr_underline(out, font$underline[[i]] == "double")
    text[[i]] <- out
  }
  text
}

# Cell styles across the padded cell: the accounting underlines, which span
# the cell in a spreadsheet; the bottom border as an underline, where the
# font has no underline (the font underline takes priority); the top border
# as an overline; and the fill.
style_cell <- function(text, s) {
  if (!colors_enabled() || length(text) == 0L) {
    return(text)
  }
  font_ul <- !is.na(s$font$underline) & s$font$underline != "none"
  accounting <- s$font$underline %in% c("single_accounting", "double_accounting")
  bottom <- s$cell$border$bottom$style
  bottom_ul <- !font_ul & border_char(bottom) != ""
  top <- border_char(s$cell$border$top$style) != ""
  fill <- !is.na(s$cell$fill)
  for (i in seq_along(text)) {
    out <- text[[i]]
    if (accounting[[i]]) {
      out <- sgr_underline(out, s$font$underline[[i]] == "double_accounting")
    } else if (bottom_ul[[i]]) {
      out <- sgr_underline(out, bottom[[i]] == "double")
    }
    if (top[[i]]) out <- paste0("\033[53m", out, "\033[55m")
    if (fill[[i]]) out <- ansi_color(s$cell$fill[[i]], bg = TRUE)(out)
    text[[i]] <- out
  }
  text
}

sgr_underline <- function(text, double = FALSE) {
  paste0("\033[4m", if (double) "\033[21m", text, "\033[24m")
}

# A cli style for a "#RRGGBB" colour, ignoring colours it can't use.
ansi_color <- function(color, bg = FALSE) {
  tryCatch(cli::make_ansi_style(color, bg = bg), error = function(e) identity)
}

# Left and right borders as box-drawing lines beside the text, in their
# colour; elements without them get spaces so the values stay aligned.
add_borders <- function(text, border) {
  left <- border_line(border$left)
  right <- border_line(border$right)
  if (all(left == "") && all(right == "")) {
    return(text)
  }
  pad <- function(chars) ifelse(chars == "", " ", chars)
  paste0(pad(left), text, pad(right))
}

border_line <- function(side) {
  chars <- border_char(side$style)
  if (colors_enabled()) {
    colored <- chars != "" & !is.na(side$color)
    chars[colored] <- vapply(which(colored), function(i) {
      ansi_color(side$color[[i]])(chars[[i]])
    }, character(1L))
  }
  chars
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
  # a font colour or underline replaces pillar's own styling (grey digits,
  # red negatives and NA, underlined digit groups), which would break it
  own <- !is.na(s$font$color) |
    (!is.na(s$font$underline) & s$font$underline != "none") |
    border_char(s$cell$border$bottom$style) != ""
  text[own] <- cli::ansi_strip(text[own])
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
