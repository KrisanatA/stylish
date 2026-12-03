# Notes ---------------------------------------------------------------------
#
# The notes of a styled vector are a `stylish_note` vector: a classed
# vctrs `list_of`, one element per element of the data. An element is NULL
# for no note, or the element's note thread, a tibble with one row per
# post (the note first, then its replies, in order):
#
#   author  chr     who wrote it (NA if unknown)
#   text    chr     what they wrote
#   time    dttm    when (UTC; NA if unknown)
#
# Notes are given free form (as_stylish_note()): a single note is a
# one-row thread without author or time, so the rest of the package only
# handles threads.

note_thread_ptype <- function() {
  tibble::tibble(
    author = character(),
    text = character(),
    time = as.POSIXct(character(), tz = "UTC")
  )
}

new_stylish_note <- function(x = list()) {
  vctrs::new_list_of(x, ptype = note_thread_ptype(), class = "stylish_note")
}

# A stylish_note vector of length `n` from:
# * NULL: no notes.
# * a character vector: one note per element (NA for none).
# * a list: one element per element of the data, each NULL or NA (none), a
#   string (a single note), or a data frame of the thread with a `text`
#   column and optionally `author` and `time`.
# * a stylish_note vector.
# Length 1 is recycled to `n`.
as_stylish_note <- function(x, n, arg = "note", call = rlang::caller_env()) {
  if (is.null(x)) {
    return(new_stylish_note(vector("list", n)))
  }
  if (!inherits(x, "stylish_note")) {
    if (is.character(x) || (is.logical(x) && all(is.na(x)))) {
      x <- as.list(as.character(x))
    } else if (is.data.frame(x)) {
      x <- list(x)
    } else if (!is_group(x) && !(is.list(x) && inherits(x, "vctrs_list_of"))) {
      cli::cli_abort(
        "{.arg {arg}} must be a character vector or a list of notes, not {.obj_type_friendly {x}}.",
        call = call
      )
    }
    threads <- lapply(seq_along(x), function(i) as_note_thread(x[[i]], i, arg, call))
    x <- new_stylish_note(threads)
  }
  recycle_style(x, n, arg, call)
}

# A thread (or NULL) from element `i` of a note list.
as_note_thread <- function(x, i, arg, call) {
  if (is.null(x) || (length(x) == 1L && !is.data.frame(x) && is.na(x))) {
    return(NULL)
  }
  if (is.character(x) && length(x) == 1L) {
    x <- data.frame(text = x)
  }
  if (!is.data.frame(x)) {
    cli::cli_abort(
      "Element {i} of {.arg {arg}} must be a string, a data frame or {.code NULL}, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  if (!"text" %in% names(x)) {
    cli::cli_abort("Element {i} of {.arg {arg}} must have a {.field text} column.", call = call)
  }
  bad <- setdiff(names(x), names(note_thread_ptype()))
  if (length(bad) > 0L) {
    cli::cli_abort(
      c(
        "Element {i} of {.arg {arg}} has unknown column{?s} {.field {bad}}.",
        "i" = "Use {.field author}, {.field text} and {.field time}."
      ),
      call = call
    )
  }
  n <- nrow(x)
  if (n == 0L) {
    return(NULL)
  }
  tibble::tibble(
    author = vctrs::vec_cast(x$author %||% rep(NA_character_, n), character()),
    text = vctrs::vec_cast(x$text, character()),
    time = if (is.null(x$time)) {
      as.POSIXct(rep(NA_real_, n), tz = "UTC")
    } else {
      as.POSIXct(x$time, tz = "UTC")
    }
  )
}

#' Reply to a note
#'
#' `reply()` adds a post to the note thread of elements of a styled
#' vector, starting a thread where there is no note yet. A single note
#' becomes a thread: the note, then the reply.
#'
#' @param x A [stylish][new_style] vector, or its notes
#'   (`style(x)$note`).
#' @param i The positions of the elements to reply to (integer or logical).
#' @param text The reply, recycled to the elements in `i`.
#' @param author Who wrote the reply (`NA` if unknown).
#' @param time When it was written (`NA` if unknown).
#' @return `x` with the replies added.
#' @examples
#' x <- new_style(c(12.1, 13.4, 99), note = c(NA, NA, "Is this right?"))
#' x <- reply(x, 3, "Yes, a sensor fault", author = "Mitchell")
#' style(x)$note
#' @export
reply <- function(x, i, text, author = NA_character_, time = Sys.time()) {
  if (is_stylish(x)) {
    s <- style(x)
    s$note <- reply(s$note, i, text, author, time)
    style(x) <- s
    return(x)
  }
  if (!inherits(x, "stylish_note")) {
    cli::cli_abort("{.arg x} must be a {.cls stylish} vector or its notes.")
  }
  i <- vctrs::vec_as_location(i, length(x))
  m <- length(i)
  text <- vctrs::vec_recycle(vctrs::vec_cast(text, character()), m, x_arg = "text")
  author <- vctrs::vec_recycle(vctrs::vec_cast(author, character()), m, x_arg = "author")
  time <- vctrs::vec_recycle(as.POSIXct(time, tz = "UTC"), m, x_arg = "time")
  threads <- vctrs::vec_data(x)
  for (k in seq_len(m)) {
    post <- tibble::tibble(author = author[[k]], text = text[[k]], time = time[[k]])
    threads[[i[[k]]]] <- vctrs::vec_rbind(threads[[i[[k]]]], post)
  }
  new_stylish_note(threads)
}

# Does each element have a note?
has_note <- function(x) {
  !vapply(vctrs::vec_data(x), is.null, logical(1L))
}

# Printing ---------------------------------------------------------------------

# "Is this right?" for a single note; "Carol: Is this right? (+1 reply)"
# for a thread. NA for no note.
#' @export
format.stylish_note <- function(x, ...) {
  vapply(vctrs::vec_data(x), function(thread) {
    if (is.null(thread)) {
      return(NA_character_)
    }
    out <- gsub("\\s+", " ", thread$text[[1L]])
    who <- thread$author[[1L]]
    if (!is.na(who)) {
      out <- paste0(who, ": ", out)
    }
    replies <- nrow(thread) - 1L
    if (replies > 0L) {
      out <- paste0(out, " (+", replies, if (replies == 1L) " reply)" else " replies)")
    }
    out
  }, character(1L))
}

#' @export
obj_print_data.stylish_note <- function(x, ...) {
  if (length(x) == 0L) {
    return(invisible(x))
  }
  out <- format(x)
  out[is.na(out)] <- "<none>"
  names(out) <- names(x)
  print(out, quote = FALSE)
  invisible(x)
}

#' @export
vec_ptype_full.stylish_note <- function(x, ...) "note"

#' @export
vec_ptype_abbr.stylish_note <- function(x, ...) "note"

#' @export
vec_ptype2.stylish_note.stylish_note <- function(x, y, ...) new_stylish_note()

#' @export
vec_cast.stylish_note.stylish_note <- function(x, to, ...) x

#' @exportS3Method pillar::pillar_shaft
pillar_shaft.stylish_note <- function(x, ...) {
  out <- format(x)
  out[is.na(out)] <- ""
  pillar::new_pillar_shaft_simple(out, align = "left", min_width = 10L)
}
