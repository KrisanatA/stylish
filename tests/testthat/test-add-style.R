test_that("add_style sets the given styles and keeps the rest", {
  x <- new_style(
    c(3, 8, 1),
    font = list(bold = c(TRUE, FALSE, NA), color = "red"),
    cell = list(border = list(color = "blue")),
    note = c("a", NA, NA),
    other = list(locked = TRUE)
  )
  y <- add_style(x, cell = list(fill = "yellow"))
  expect_true(is_stylish(y))
  expect_equal(unstyle(y), unstyle(x))
  expect_equal(y$cell$fill, rep("#FFFF00", 3))
  expect_equal(y$font, x$font)
  expect_equal(y$cell$border, x$cell$border)
  expect_equal(format(y$note), format(x$note))
  expect_equal(y$other, x$other)
})

test_that("add_style replaces the leaves it is given, recycling and validating", {
  x <- new_style(1:3, font = list(bold = TRUE, italic = TRUE))
  y <- add_style(x, font = list(bold = c(FALSE, NA, TRUE)))
  expect_equal(y$font$bold, c(FALSE, NA, TRUE))
  expect_equal(y$font$italic, rep(TRUE, 3))

  y <- add_style(x, font = list(underline = TRUE), note = "checked")
  expect_equal(y$font$underline, rep("single", 3))
  expect_equal(format(y$note), rep("checked", 3))

  expect_error(add_style(x, font = list(bold = c(TRUE, FALSE))), "length 1 or 3")
  expect_error(add_style(x, font = list(weight = 700)), "Unknown")
  expect_error(add_style(x, cell = list(fill = "notacolour")), "unknown colour")
})

test_that("add_style sets border shorthand on each side, keeping the rest", {
  x <- new_style(1:2, cell = list(border = list(
    color = "red", left = list(style = "thick")
  )))
  y <- add_style(x, cell = list(border = list(style = "thin")))
  for (side in c("left", "right", "top", "bottom")) {
    expect_equal(y$cell$border[[side]]$style, rep("thin", 2))
    expect_equal(y$cell$border[[side]]$color, rep("#FF0000", 2))
  }
})

test_that("add_style merges into other and turns plain vectors stylish", {
  x <- new_style(1:2, other = list(meta = list(a = 1, b = 2)))
  y <- add_style(x, other = list(meta = list(b = 3), locked = FALSE))
  expect_equal(y$other$meta$a, c(1, 1))
  expect_equal(y$other$meta$b, c(3, 3))
  expect_equal(y$other$locked, c(FALSE, FALSE))

  p <- add_style(c("a", "b"), font = list(bold = TRUE))
  expect_true(is_stylish(p))
  expect_identical(unstyle(p), c("a", "b"))
  expect_equal(p$font$bold, c(TRUE, TRUE))
})

test_that("add_style keeps the data's classes and stylish subclasses", {
  f <- new_style(factor(c("a", "b")), font = list(bold = TRUE))
  y <- add_style(f, cell = list(fill = "red"))
  expect_s3_class(y, c("stylish", "factor"))
  expect_equal(levels(y), c("a", "b"))
})

test_that("add_style with if_else styles some elements only", {
  skip_if_not_installed("dplyr")
  tb <- tibble::tibble(a = new_style(c(3, 8, 1, 6), font = list(bold = c(TRUE, FALSE, NA, TRUE))))
  r <- dplyr::mutate(tb, a = dplyr::if_else(a > 5, add_style(a, cell = list(fill = "yellow")), a))
  expect_true(is_stylish(r$a))
  expect_equal(unstyle(r$a), c(3, 8, 1, 6))
  expect_equal(r$a$cell$fill, c(NA, "#FFFF00", NA, "#FFFF00"))
  expect_equal(r$a$font$bold, c(TRUE, FALSE, NA, TRUE))
})
