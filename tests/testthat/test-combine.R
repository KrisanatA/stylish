test_that("stylish x stylish keeps matching styles and drops differing ones", {
  x <- new_style(1:2, aes = list(font = list(color = "red", bold = TRUE)))
  y <- new_style(1:2, aes = list(font = list(color = "red", italic = TRUE)))
  z <- x + y
  expect_true(is_stylish(z))
  expect_equal(unstyle(z), c(2L, 4L))
  f <- style(z)$aes$font
  expect_equal(f$color, rep("#FF0000", 2))
  expect_equal(f$bold, c(NA, NA))
  expect_equal(f$italic, c(NA, NA))
})

test_that("matching is element-wise", {
  x <- new_style(1:3, cell = list(fill = c("red", "green", "blue")))
  y <- new_style(1:3, cell = list(fill = c("red", "blue", "blue")))
  expect_equal(style(x + y)$cell$fill, c("#FF0000", NA, "#0000FF"))
  expect_equal(style(x * y)$cell$fill, c("#FF0000", NA, "#0000FF"))
})

test_that("comments are kept only when identical", {
  x <- new_style(1:3, comment = c("a", "b", NA))
  y <- new_style(1:3, comment = c("a", "c", NA))
  z <- x + y
  expect_equal(format(style(z)$comment), c("a", NA, NA))
  # replying to one side makes the threads differ
  y2 <- reply(y, 1, "reply", author = "A", time = as.POSIXct("2024-01-01", tz = "UTC"))
  expect_equal(format(style(x + y2)$comment), c(NA_character_, NA_character_, NA_character_))
})

test_that("stylish x plain keeps the stylish styles, either side", {
  x <- new_style(1:2, cell = list(fill = "red"))
  expect_equal(style(x + 1)$cell$fill, rep("#FF0000", 2))
  expect_equal(style(1 + x)$cell$fill, rep("#FF0000", 2))
  expect_equal(unstyle(10 - x), c(9, 8))
  expect_true(is_stylish(x * c(2, 3)))
})

test_that("recycling a length-1 stylish operand works", {
  x <- new_style(1:3, cell = list(fill = c("red", "green", "blue")))
  y <- new_style(1, cell = list(fill = "red"))
  z <- x + y
  expect_equal(unstyle(z), 2:4)
  expect_equal(style(z)$cell$fill, c("#FF0000", NA, NA))
  expect_equal(length(style(z)$cell$fill), 3L)
})

test_that("unary operators keep styles", {
  x <- new_style(c(1, -2), cell = list(fill = "red"))
  expect_equal(unstyle(-x), c(-1, 2))
  expect_equal(style(-x)$cell$fill, rep("#FF0000", 2))
})

test_that("comparisons and logical operators return plain logical", {
  x <- new_style(1:3, cell = list(fill = "red"))
  for (r in list(x > 1, x == 2, x != 2, x <= 2, x >= 2, x < 3)) {
    expect_type(r, "logical")
    expect_false(is_stylish(r))
  }
  expect_equal(x > 1, c(FALSE, TRUE, TRUE))
  b <- new_style(c(TRUE, FALSE))
  expect_false(is_stylish(!b))
  expect_false(is_stylish(b & TRUE))
  expect_false(is_stylish(b | TRUE))
  expect_equal(x == x, rep(TRUE, 3))
})

test_that("Math keeps styles", {
  x <- new_style(c(1.234, 5.678), cell = list(fill = c("red", "blue")))
  r <- round(x, 1)
  expect_true(is_stylish(r))
  expect_equal(unstyle(r), c(1.2, 5.7))
  expect_equal(style(r)$cell$fill, c("#FF0000", "#0000FF"))
  expect_equal(unstyle(sqrt(new_style(c(4, 9)))), c(2, 3))
  expect_equal(style(abs(x))$cell$fill, c("#FF0000", "#0000FF"))
  # cumulative functions keep length
  expect_true(is_stylish(cumsum(x)))
})

test_that("Summary and mean return plain values", {
  x <- new_style(c(1, 2, 3), cell = list(fill = "red"))
  expect_identical(sum(x), 6)
  expect_identical(max(x), 3)
  expect_identical(min(x), 1)
  expect_identical(range(x), c(1, 3))
  expect_identical(mean(x), 2)
  expect_identical(median(x), 2)
  expect_false(is_stylish(sum(x)))
  expect_false(is_stylish(mean(x)))
  expect_equal(unname(quantile(x, 0.5)), 2)
  expect_equal(sum(new_style(c(1, NA)), na.rm = TRUE), 1)
  expect_true(any(new_style(c(TRUE, FALSE))))
  expect_s3_class(summary(x), "summaryDefault")
})

test_that("Date arithmetic with a plain Date works", {
  d <- new_style(as.Date("2024-01-10") + 0:1, cell = list(fill = "red"))
  r <- d - as.Date("2024-01-01")
  expect_equal(as.numeric(unstyle(r)), c(9, 10))
  expect_equal(style(r)$cell$fill, rep("#FF0000", 2))
  r2 <- d + 1
  expect_s3_class(unstyle(r2), "Date")
  expect_equal(unstyle(r2), as.Date("2024-01-11") + 0:1)
  r3 <- as.Date("2024-02-01") - d
  expect_equal(as.numeric(unstyle(r3)), c(22, 21))
  expect_true(is_stylish(r3))
  expect_equal(d > as.Date("2024-01-10"), c(FALSE, TRUE))
})

test_that("combine_styles() is an S7 generic that dispatches on both operands", {
  x <- new_style(1:2, cell = list(fill = "red"))
  y <- new_style(1:2, cell = list(fill = "blue"))
  expect_equal(combine_styles(x, y)$cell$fill, c(NA_character_, NA_character_))
  expect_equal(combine_styles(x, 1)$cell$fill, rep("#FF0000", 2))
  expect_equal(combine_styles(1, y)$cell$fill, rep("#0000FF", 2))
  expect_equal(combine_styles(x, x)$cell$fill, rep("#FF0000", 2))
})
