test_that("new_style creates a stylish object with the right classes", {
  x <- new_style(c(1.5, 2.5))
  expect_true(is_stylish(x))
  expect_false(is_stylish(1))
  expect_s3_class(x, c("stylish", "S7_object"))
  expect_equal(class(x)[1], "stylish")
  expect_equal(unstyle(x), c(1.5, 2.5))
  expect_equal(length(x), 2L)
})

test_that("data classes and attributes are kept", {
  f <- factor(c("a", "b", "a"), levels = c("a", "b", "c"))
  x <- new_style(f, font = list(bold = TRUE))
  expect_s3_class(x, c("stylish", "factor"))
  expect_equal(levels(x), c("a", "b", "c"))
  expect_identical(unstyle(x), f)
  expect_identical(unstyle(x[2:3]), f[2:3])

  d <- as.Date("2024-01-01") + 0:2
  x <- new_style(d)
  expect_s3_class(x, c("stylish", "Date"))
  expect_identical(unstyle(x), d)
  expect_identical(unstyle(x[2]), d[2])

  p <- as.POSIXct("2024-01-01 12:00:00", tz = "Australia/Melbourne") + 0:1
  x <- new_style(p)
  expect_s3_class(x, c("stylish", "POSIXct"))
  expect_equal(attr(unstyle(x), "tzone"), "Australia/Melbourne")
  expect_identical(unstyle(x), p)
  expect_equal(attr(unstyle(x[1]), "tzone"), "Australia/Melbourne")

  ch <- new_style(c("a", "b"))
  expect_identical(unstyle(ch), c("a", "b"))
  expect_identical(as.character(ch), c("a", "b"))

  nm <- new_style(c(a = 1, b = 2))
  expect_named(nm, c("a", "b"))
  expect_equal(unstyle(nm["b"]), c(b = 2))
})

test_that("unstyle returns plain data and is a no-op on plain vectors", {
  expect_identical(unstyle(1:3), 1:3)
  x <- new_style(1:3, font = list(bold = TRUE))
  expect_identical(unstyle(x), 1:3)
  expect_null(attr(unstyle(x), "font"))
  expect_false(is_stylish(unstyle(x)))
})

test_that("style() of a plain vector is all unset", {
  s <- style(1:2)
  expect_equal(s$font$bold, c(NA, NA))
  expect_equal(s$cell$fill, c(NA_character_, NA_character_))
})

test_that("style<- wraps plain vectors and replaces styles", {
  x <- 1:3
  style(x) <- list(font = list(bold = TRUE))
  expect_true(is_stylish(x))
  expect_equal(style(x)$font$bold, rep(TRUE, 3))

  style(x) <- list(cell = list(fill = "red"))
  expect_equal(style(x)$cell$fill, rep("#FF0000", 3))
  expect_equal(style(x)$font$bold, rep(NA, 3))
})

test_that("nested style assignment works", {
  x <- new_style(1:3)
  style(x)$cell$fill <- "red"
  expect_equal(style(x)$cell$fill, rep("#FF0000", 3))
  style(x)$font$bold <- c(TRUE, FALSE, TRUE)
  expect_equal(style(x)$font$bold, c(TRUE, FALSE, TRUE))
  expect_equal(style(x)$cell$fill, rep("#FF0000", 3))
  style(x)$note <- "checked"
  expect_equal(format(style(x)$note), rep("checked", 3))

  y <- 1:2
  style(y)$cell$fill <- "blue"
  expect_true(is_stylish(y))
  expect_equal(style(y)$cell$fill, rep("#0000FF", 2))
})

test_that("subsetting keeps each element's style", {
  x <- new_style(c(10, 20, 30), cell = list(fill = c("red", "green", "blue")),
                 note = c("a", NA, "c"))
  y <- x[c(3, 1)]
  expect_equal(unstyle(y), c(30, 10))
  expect_equal(style(y)$cell$fill, c("#0000FF", "#FF0000"))
  expect_equal(format(style(y)$note), c("c", "a"))
  expect_equal(style(x[-1])$cell$fill, c("#00FF00", "#0000FF"))
  expect_equal(style(x[c(TRUE, FALSE, TRUE)])$cell$fill, c("#FF0000", "#0000FF"))
  expect_identical(x[], x)
  expect_equal(length(x[0]), 0L)
  expect_equal(unstyle(x[[2]]), 20)
  expect_false(is_stylish(x[[2]]))
})

test_that("[<- with plain values keeps styles", {
  x <- new_style(c(1, 2, 3), cell = list(fill = c("red", "green", "blue")))
  x[2] <- 99
  expect_equal(unstyle(x), c(1, 99, 3))
  expect_equal(style(x)$cell$fill, c("#FF0000", "#00FF00", "#0000FF"))
  expect_true(is_stylish(x))
})

test_that("[<- with stylish values copies their styles", {
  x <- new_style(c(1, 2, 3), cell = list(fill = c("red", "green", "blue")))
  v <- new_style(99, cell = list(fill = "yellow"), font = list(bold = TRUE))
  x[2] <- v
  expect_equal(unstyle(x), c(1, 99, 3))
  expect_equal(style(x)$cell$fill, c("#FF0000", "#FFFF00", "#0000FF"))
  expect_equal(style(x)$font$bold, c(NA, TRUE, NA))

  x[c(1, 3)] <- new_style(c(7, 8), cell = list(fill = c("black", "white")))
  expect_equal(unstyle(x), c(7, 99, 8))
  expect_equal(style(x)$cell$fill, c("#000000", "#FFFF00", "#FFFFFF"))
})

test_that("[<- beyond the end grows the styles", {
  x <- new_style(c(1, 2), cell = list(fill = "red"))
  x[4] <- 5
  expect_equal(length(x), 4L)
  expect_equal(style(x)$cell$fill, c("#FF0000", "#FF0000", NA, NA))
})

test_that("c() combines data and styles", {
  x <- new_style(1:2, cell = list(fill = "red"))
  y <- new_style(3L, cell = list(fill = "blue"))
  z <- c(x, y)
  expect_true(is_stylish(z))
  expect_equal(unstyle(z), 1:3)
  expect_equal(style(z)$cell$fill, c("#FF0000", "#FF0000", "#0000FF"))

  w <- c(x, 9L)
  expect_equal(unstyle(w), c(1L, 2L, 9L))
  expect_equal(style(w)$cell$fill, c("#FF0000", "#FF0000", NA))

  # c() dispatches on the first argument only: c(0L, x) is base c(), not stylish
  expect_false(is_stylish(c(0L, x)))
})

test_that("c() keeps notes and other styles", {
  x <- new_style(1, note = "a", other = list(locked = TRUE))
  y <- new_style(2)
  z <- c(x, y)
  expect_equal(format(style(z)$note), c("a", NA))
  expect_equal(style(z)$other$locked, c(TRUE, NA))
})

test_that("rep(), rev() and unique() keep styles", {
  x <- new_style(c(1, 2), cell = list(fill = c("red", "blue")))
  r <- rep(x, 2)
  expect_equal(unstyle(r), c(1, 2, 1, 2))
  expect_equal(style(r)$cell$fill, rep(c("#FF0000", "#0000FF"), 2))
  expect_equal(style(rep(x, each = 2))$cell$fill, c("#FF0000", "#FF0000", "#0000FF", "#0000FF"))
  expect_equal(style(rep(x, times = c(1, 2)))$cell$fill, c("#FF0000", "#0000FF", "#0000FF"))
  expect_equal(style(rev(x))$cell$fill, c("#0000FF", "#FF0000"))
  u <- unique(rep(x, 2))
  expect_equal(unstyle(u), c(1, 2))
  expect_equal(style(u)$cell$fill, c("#FF0000", "#0000FF"))
})

test_that("as.list() gives stylish elements", {
  x <- new_style(1:2, cell = list(fill = c("red", "blue")))
  l <- as.list(x)
  expect_length(l, 2)
  expect_true(is_stylish(l[[1]]))
  expect_equal(style(l[[2]])$cell$fill, "#0000FF")
})

test_that("as.data.frame() keeps the stylish column", {
  x <- new_style(1:2, cell = list(fill = "red"))
  df <- as.data.frame(x)
  expect_equal(nrow(df), 2L)
  expect_true(is_stylish(df[[1]]))
})

test_that("str() marks stylish vectors", {
  expect_output(str(new_style(1:2)), "<stylish>")
})

test_that("the stylish() class constructor and subclasses work", {
  x <- stylish(factor(c("a", "b")), note = "n")
  expect_true(is_stylish(x))
  expect_s3_class(x, "factor")
  expect_equal(levels(x), c("a", "b"))

  tagged <- S7::new_class("tagged", parent = stylish, package = NULL)
  y <- tagged(c(1, 2), cell = list(fill = "red"))
  expect_true(is_stylish(y))
  expect_equal(unstyle(y + 1), c(2, 3))
  expect_s3_class(y + 1, "tagged")
  expect_s3_class(y[1], "tagged")
})

test_that("styles are separate S7 properties", {
  x <- new_style(1:2, font = list(bold = TRUE), cell = list(fill = "red"),
                 note = c("a", NA), other = list(locked = TRUE))
  expect_equal(x@font$bold, c(TRUE, TRUE))
  expect_equal(x@cell$fill, c("#FF0000", "#FF0000"))
  expect_s3_class(x@note, "stylish_note")
  expect_equal(x@other$locked, c(TRUE, TRUE))
  expect_identical(style(x), list(font = x@font, cell = x@cell, note = x@note, other = x@other))
  expect_setequal(names(S7::S7_class(x)@properties), c("font", "cell", "note", "other"))
  expect_error(x@note <- "plain text")
  expect_error(x@font <- list(font = list()))
  expect_error(x@cell <- list(fill = "red"))
})

test_that("$ and $<- get and set style parts", {
  x <- new_style(1:3, font = list(bold = TRUE), note = c("a", NA, NA))
  expect_identical(x$font, style(x)$font)
  expect_equal(x$font$bold, rep(TRUE, 3))
  expect_identical(x$note, style(x)$note)
  expect_identical(x$cell, x@cell)
  expect_identical(x$other, list())

  # a single value recycles and is validated
  x$font$bold <- FALSE
  expect_equal(x@font$bold, rep(FALSE, 3))
  x$cell$fill <- "red"
  expect_equal(style(x)$cell$fill, rep("#FF0000", 3))
  x$note <- "checked"
  expect_equal(format(x$note), rep("checked", 3))
  x$other$locked <- c(TRUE, FALSE, TRUE)
  expect_equal(x@other$locked, c(TRUE, FALSE, TRUE))
  expect_error(x$cell$fill <- c("red", "blue"), "length 1 or 3")
  expect_equal(unstyle(x), 1:3)

  expect_error(x$bold, "not a part of a style")
  expect_error(x$bold <- 1, "not a part of a style")
})

test_that("$ falls through to list data for other names", {
  x <- new_style(list(a = 1, b = 2))
  expect_equal(x$a, 1)
  x$b <- 3
  expect_true(is_stylish(x))
  expect_equal(unstyle(x)$b, 3)
})

test_that("errors from style<- and $<- don't print the whole style", {
  x <- new_style(1:3)
  expect_snapshot(error = TRUE, {
    x$font <- 1
    style(x)$cell$fill <- c("red", "blue")
  })
})
