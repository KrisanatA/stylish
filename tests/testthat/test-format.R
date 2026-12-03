test_that("format() gives plain data text", {
  expect_equal(format(new_style(c(1.5, 10))), format(c(1.5, 10)))
  expect_equal(format(new_style(c("a", "bb"))), format(c("a", "bb")))
  d <- as.Date("2024-03-05") + 0:1
  expect_equal(format(new_style(d), "%d/%m/%Y"), c("05/03/2024", "06/03/2024"))
  expect_equal(format(new_style(factor(c("u", "v")))), format(factor(c("u", "v"))))
  x <- new_style(1:2, aes = list(font = list(bold = TRUE)), cell = list(fill = "red"))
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

test_that("print() shows the data and comments", {
  local_reproducible_output(crayon = FALSE)
  x <- new_style(c(1.5, 22, 3), comment = c(NA, "Is this right?", NA))
  out <- capture.output(print(x))
  expect_match(out[1], "<stylish<dbl>[3]>", fixed = TRUE)
  expect_true(any(grepl("Comments", out)))
  expect_true(any(grepl("[2] Is this right?", out, fixed = TRUE)))
  expect_output(print(new_style(numeric())), "\\[0\\]")
  expect_invisible(print(x))
})

test_that("print() applies ANSI styles when colour is available", {
  local_reproducible_output(crayon = TRUE)
  x <- new_style(1:2, aes = list(font = list(bold = c(TRUE, FALSE))))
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
  x <- new_style(c("a", "bbb"), aes = list(align = list(horizontal = c("right", "center"))))
  expect_equal(format_cells(x), c("  a", "bbb"))
  z <- new_style(c(1, 100), aes = list(align = list(horizontal = "left")))
  expect_equal(format_cells(z), c("1  ", "100"))
})

test_that("snapshot: printing a vector", {
  local_reproducible_output(width = 60, crayon = FALSE, unicode = FALSE)
  x <- new_style(
    c(12.1, 13.4, 99),
    aes = list(font = list(bold = c(FALSE, FALSE, TRUE))),
    cell = list(fill = c(NA, NA, "yellow")),
    comment = c(NA, NA, "Sensor fault?")
  )
  expect_snapshot(x)
  expect_snapshot(reply(x, 3, "Yes", author = "Mitchell", time = as.POSIXct("2024-01-01", tz = "UTC")))
})

test_that("snapshot: printing a tibble", {
  local_reproducible_output(width = 60, crayon = FALSE, unicode = FALSE)
  x <- new_style(c(12.1, 13.4, 99), comment = c(NA, "check", NA))
  tb <- tibble::tibble(id = 1:3, x = x, d = new_style(as.Date("2024-01-01") + 0:2))
  expect_snapshot(print(tb))
})

test_that("snapshot: error messages", {
  expect_snapshot(error = TRUE, {
    new_style(1:3, aes = list(font = list(bold = c(TRUE, FALSE))))
    new_style(1, aes = list(font = list(underline = "wavy")))
    new_style(1, aes = list(foo = 1))
    new_style(1, cell = list(fill = "notacolour"))
    new_style(1, comment = list(1))
    reply(1:2, 1, "x")
  })
})
