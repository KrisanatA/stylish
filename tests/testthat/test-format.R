test_that("format() gives plain data text", {
  expect_equal(format(new_style(c(1.5, 10))), format(c(1.5, 10)))
  expect_equal(format(new_style(c("a", "bb"))), format(c("a", "bb")))
  d <- as.Date("2024-03-05") + 0:1
  expect_equal(format(new_style(d), "%d/%m/%Y"), c("05/03/2024", "06/03/2024"))
  expect_equal(format(new_style(factor(c("u", "v")))), format(factor(c("u", "v"))))
  x <- new_style(1:2, font = list(bold = TRUE), cell = list(fill = "red"))
  expect_false(grepl("\033", paste(format(x), collapse = ""), fixed = TRUE))
  expect_equal(paste(x), c("1", "2"))
})

test_that("as.character() gives the data's text", {
  expect_equal(as.character(new_style(c(1.5, 2))), c("1.5", "2"))
  expect_equal(as.character(new_style(factor("a"))), "a")
})

test_that("type_sum and ptype abbreviation mark styled vectors", {
  expect_equal(pillar::type_sum(new_style(1.5)), "dbl~")
  expect_equal(pillar::type_sum(new_style(1L)), "int~")
  expect_equal(pillar::type_sum(new_style("a")), "chr~")
  expect_equal(vctrs::vec_ptype_abbr(new_style(1.5)), "dbl~")
})

test_that("print() shows the data and notes", {
  local_reproducible_output(crayon = FALSE)
  x <- new_style(c(1.5, 22, 3), note = c(NA, "Is this right?", NA))
  out <- capture.output(print(x))
  expect_match(out[1], "<stylish<dbl>[3]>", fixed = TRUE)
  expect_true(any(grepl("Notes", out)))
  expect_true(any(grepl("[2] Is this right?", out, fixed = TRUE)))
  expect_output(print(new_style(numeric())), "\\[0\\]")
  expect_invisible(print(x))
})

test_that("print() applies ANSI styles when colour is available", {
  local_reproducible_output(crayon = TRUE)
  x <- new_style(1:2, font = list(bold = c(TRUE, FALSE)))
  out <- paste(capture.output(print(x)), collapse = "\n")
  expect_true(grepl("\033[", out, fixed = TRUE))
})

test_that("borders are drawn as box characters", {
  local_reproducible_output(crayon = FALSE, unicode = TRUE)
  x <- new_style(1:2, cell = list(border = list(left = list(style = "thin"))))
  out <- capture.output(print(x))
  expect_true(any(grepl("│", out, fixed = TRUE)))
})

test_that("alignment pads values", {
  local_reproducible_output(crayon = FALSE)
  x <- new_style(c("a", "bbb"), cell = list(align = list(horizontal = c("right", "center"))))
  expect_equal(format_cells(x), c("  a", "bbb"))
  z <- new_style(c(1, 100), cell = list(align = list(horizontal = "left")))
  expect_equal(format_cells(z), c("1  ", "100"))
})

test_that("snapshot: printing a vector", {
  local_reproducible_output(width = 60, crayon = FALSE, unicode = FALSE)
  x <- new_style(
    c(12.1, 13.4, 99),
    font = list(bold = c(FALSE, FALSE, TRUE)),
    cell = list(fill = c(NA, NA, "yellow")),
    note = c(NA, NA, "Sensor fault?")
  )
  expect_snapshot(x)
  expect_snapshot(reply(x, 3, "Yes", author = "Mitchell", time = as.POSIXct("2024-01-01", tz = "UTC")))
})

test_that("snapshot: printing a tibble", {
  local_reproducible_output(width = 60, crayon = FALSE, unicode = FALSE)
  x <- new_style(c(12.1, 13.4, 99), note = c(NA, "check", NA))
  tb <- tibble::tibble(id = 1:3, x = x, d = new_style(as.Date("2024-01-01") + 0:2))
  expect_snapshot(print(tb))
})

test_that("snapshot: error messages", {
  expect_snapshot(error = TRUE, {
    new_style(1:3, font = list(bold = c(TRUE, FALSE)))
    new_style(1, font = list(underline = "wavy"))
    new_style(1, font = list(foo = 1))
    new_style(1, cell = list(fill = "notacolour"))
    new_style(1, note = list(1))
    reply(1:2, 1, "x")
  })
})

test_that("tibble columns format the data with its own pillar shaft", {
  local_reproducible_output(crayon = FALSE)
  x <- new_style(c(1.5, -22.25, 1000))
  cells <- format(pillar::pillar_shaft(x), width = 6)
  # decimal points line up and digits are significant, as for a plain
  # double column, padded to a common width
  expect_equal(as.character(cells), c("   1.5", " -22.2", "1000  "))
})

test_that("truncated tibble cells keep their styles", {
  local_reproducible_output(crayon = TRUE)
  long <- new_style(strrep("b", 30), font = list(bold = TRUE))
  cell <- as.character(format(pillar::pillar_shaft(long), width = 10))
  expect_equal(cli::ansi_nchar(cell), 10)
  expect_match(cell, "\033[1m", fixed = TRUE)
  expect_match(cli::ansi_strip(cell), "^b{9}")
})

test_that("tibble cells are padded to a common width and styled across it", {
  local_reproducible_output(crayon = TRUE)
  x <- new_style(c(1.5, 1000), cell = list(fill = "yellow"))
  cells <- as.character(format(pillar::pillar_shaft(x), width = 6))
  expect_equal(cli::ansi_nchar(cells), c(6, 6))
  # the fill covers the padding as well as the value
  expect_equal(cli::ansi_strip(cells), c("   1.5", "1000  "))
  expect_true(all(grepl("^\033\\[(4[0-7]|48;)", cells)))
})

test_that("set alignments re-align pillar's padded values", {
  local_reproducible_output(crayon = FALSE)
  x <- new_style(c(1.5, 22), cell = list(align = list(horizontal = c("left", "right"))))
  cells <- as.character(format(pillar::pillar_shaft(x), width = 4))
  expect_equal(cells, c("1.5 ", "  22"))
})

test_that("a font colour replaces pillar's own colours", {
  local_reproducible_output(crayon = TRUE)
  x <- new_style(c(-1.5, NA), font = list(color = "blue"))
  cells <- as.character(format(pillar::pillar_shaft(x), width = 4))
  # pillar would draw the negative and NA in red (SGR 31)
  expect_false(any(grepl("\033[31m", cells, fixed = TRUE)))
})

test_that("underlines: single and double on the text, accounting across the cell", {
  local_reproducible_output(crayon = TRUE)
  x <- new_style(
    c(1, 22),
    font = list(underline = c("single", "double")),
    cell = list(align = list(horizontal = "left"))
  )
  cells <- format_cells(x)
  expect_equal(cells[[1]], "\033[4m1\033[24m ")
  expect_equal(cells[[2]], "\033[4m\033[21m22\033[24m")

  a <- new_style(c(1, 22), font = list(underline = "double_accounting"),
                 cell = list(align = list(horizontal = "left")))
  expect_equal(format_cells(a)[[1]], "\033[4m\033[21m1 \033[24m")
})

test_that("double underline is opened before bold", {
  local_reproducible_output(crayon = TRUE)
  x <- new_style(1, font = list(underline = "double", bold = TRUE))
  cell <- format_cells(x)
  expect_lt(regexpr("\033[21m", cell, fixed = TRUE), regexpr("\033[1m", cell, fixed = TRUE))
})

test_that("top and bottom borders are drawn as over- and underlines", {
  local_reproducible_output(crayon = TRUE)
  x <- new_style(c(1, 22), cell = list(
    align = list(horizontal = "left"),
    border = list(top = list(style = "thin"), bottom = list(style = c("thin", "double")))
  ))
  cells <- format_cells(x)
  expect_equal(cells[[1]], "\033[53m\033[4m1 \033[24m\033[55m")
  expect_equal(cells[[2]], "\033[53m\033[4m\033[21m22\033[24m\033[55m")
})

test_that("the font underline takes priority over a bottom border", {
  local_reproducible_output(crayon = TRUE)
  x <- new_style(c(1, 22), font = list(underline = "single"), cell = list(
    align = list(horizontal = "left"),
    border = list(bottom = list(style = "double"))
  ))
  cells <- format_cells(x)
  # only the font underline, on the text and not the padding
  expect_equal(cells[[1]], "\033[4m1\033[24m ")
  expect_false(any(grepl("\033[21m", cells, fixed = TRUE)))
})

test_that("left and right borders are drawn in their colour", {
  local_reproducible_output(crayon = TRUE, unicode = TRUE)
  x <- new_style(1, cell = list(border = list(style = "thin", color = "red")))
  cell <- format_cells(x)
  expect_equal(cli::ansi_strip(cell), "│1│")
  expect_equal(lengths(regmatches(cell, gregexpr("\033[31m", cell, fixed = TRUE))), 2L)
})

test_that("only SGR codes that cli and fansi both handle are emitted", {
  local_reproducible_output(crayon = TRUE)
  rlang::local_options(cli.num_colors = 256)
  x <- new_style(
    c(1, 2, 3),
    font = list(underline = c("double", "double_accounting", "single"), color = "blue",
                bold = TRUE, italic = TRUE, strike = TRUE),
    cell = list(fill = "yellow", border = list(style = "double", color = "red"))
  )
  cells <- c(format_cells(x), as.character(format(pillar::pillar_shaft(x), width = 6)))
  # fansi, which renders output for pkgdown, warns about these
  expect_false(any(grepl("\033\\[(4:|58;|7[34]m)", cells)))
})

test_that("other horizontal alignments are drawn as the nearest on one line", {
  local_reproducible_output(crayon = FALSE)
  x <- new_style(
    c("ab", "-", "x", "y", "z", "", "abcdef"),
    cell = list(align = list(horizontal = c(
      "fill", "fill", "center_continuous", "distributed", "justify", "fill", "general"
    )))
  )
  expect_equal(
    format_cells(x),
    c("ababab", "------", "   x  ", "   y  ", "z     ", "      ", "abcdef")
  )
})

test_that("fill alignment repeats the styled value", {
  local_reproducible_output(crayon = TRUE)
  x <- new_style("ab", font = list(bold = TRUE), cell = list(align = list(horizontal = "fill")))
  cell <- style_cells("ab", style(x), 5L, "left")
  expect_equal(cli::ansi_strip(cell), "ababa")
  expect_match(cell, "\033[1m", fixed = TRUE)
})

test_that("neighbouring left and right borders touch when printed", {
  local_reproducible_output(crayon = FALSE, unicode = TRUE)
  x <- new_style(c(12.1, 13.4, 99), cell = list(border = list(style = "thin")))
  out <- capture.output(print(x))
  expect_equal(out[[2]], "[1] │12.1││13.4││99.0│")

  # without borders, cells are separated by a space as before
  y <- new_style(c(12.1, 13.4, 99))
  expect_equal(capture.output(print(y))[[2]], "[1] 12.1 13.4 99.0")
})

test_that("the note marker sits inside the right border", {
  local_reproducible_output(crayon = FALSE, unicode = TRUE)
  x <- new_style(c(1, 2), cell = list(border = list(style = "thin")), note = c(NA, "check"))
  expect_equal(format_cells(x), c("│1 │", "│2*│"))
})

test_that("an underline replaces pillar's own underlined digit groups", {
  local_reproducible_output(crayon = TRUE)
  rlang::local_options(cli.num_colors = 256)
  x <- new_style(1250.5, font = list(underline = "single_accounting"))
  cell <- as.character(format(pillar::pillar_shaft(x), width = 5))
  # one underline, opened once and closed once, across the cell
  expect_equal(lengths(regmatches(cell, gregexpr("\033[4m", cell, fixed = TRUE))), 1L)
  expect_equal(lengths(regmatches(cell, gregexpr("\033[24m", cell, fixed = TRUE))), 1L)
})
