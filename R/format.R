# Printing -----------------------------------------------------------------------
#
# format() gives the data's plain text, so stylish vectors format like their
# data everywhere (data frames, paste(), ...). Printing, and tibble columns,
# show each element with its styles applied as ANSI escapes where the
# console supports colour: font colour, fill as the background colour, bold,
# italic, underline and strikethrough, alignment as padding, and left/right
# borders as box-drawing lines. Elements with comments are marked with `*`,
# and print() lists the comments below the values.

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
  comments <- format(x@style$comment)
  has <- !is.na(comments)
  if (any(has)) {
    cat(cli::col_grey("# Comments:"), "\n", sep = "")
    for (i in which(has)) {
      cat(cli::col_grey(paste0("#   [", i, "] ", comments[[i]])), "\n", sep = "")
    }
  }
  invisible(x)
}

# Each element's text with its styles applied, padded to a common width
# following its horizontal alignment, with borders and a comment marker.
format_cells <- function(x, mark_comments = TRUE) {
  # unpadded, so pad_align() can align each value
  text <- format(unstyle(x), trim = TRUE, justify = "none")
  text[is.na(text)] <- "NA"
  s <- x@style
  width <- max(nchar(text, type = "width"), 0L)
  align <- s$aes$align$horizontal
  text <- pad_align(text, width, align, unstyle(x))
  text <- style_text(text, s)
  text <- add_borders(text, s$cell$border)
  if (mark_comments) {
    marked <- has_comment(s$comment)
    text[marked] <- paste0(text[marked], cli::col_grey("*"))
    text[!marked & any(marked)] <- paste0(text[!marked & any(marked)], " ")
  }
  text
}

# Pad text to `width`: "left", "right" and "center" as given; otherwise
# ("general" or unset) numbers to the right and text to the left, as in a
# spreadsheet.
pad_align <- function(text, width, align, data) {
  general <- if (is.numeric(data) || inherits(data, c("Date", "POSIXt"))) "right" else "left"
  align <- ifelse(align %in% c("left", "right", "center"), align, general)
  out <- text
  for (a in c("left", "right", "center")) {
    i <- align == a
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
  font <- s$aes$font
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

#' @exportS3Method pillar::pillar_shaft
pillar_shaft.stylish <- function(x, ...) {
  pillar::new_pillar_shaft_simple(format_cells(x), align = "left")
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
