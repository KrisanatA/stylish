test_that("every style is unset by default, with one value per element", {
  x <- new_style(1:3)
  s <- style(x)
  expect_named(s, c("aes", "cell", "comment", "other"))
  expect_named(s$aes, c("font", "align"))
  expect_named(
    s$aes$font,
    c("family", "size", "bold", "italic", "underline", "strike", "vert_align", "color")
  )
  expect_named(s$aes$align, c("horizontal", "vertical"))
  expect_named(s$cell, c("fill", "border"))
  expect_named(s$cell$border, c("left", "right", "top", "bottom"))
  expect_named(s$cell$border$left, c("style", "color"))
  expect_equal(s$aes$font$bold, rep(NA, 3))
  expect_equal(s$aes$font$size, rep(NA_real_, 3))
  expect_equal(s$cell$fill, rep(NA_character_, 3))
  expect_equal(s$other, list())
})

test_that("length 1 styles are recycled and length n styles kept", {
  x <- new_style(1:3, aes = list(font = list(bold = TRUE, size = c(10, 11, 12))))
  expect_equal(style(x)$aes$font$bold, rep(TRUE, 3))
  expect_equal(style(x)$aes$font$size, c(10, 11, 12))
})

test_that("styles of the wrong length error", {
  expect_error(
    new_style(1:3, aes = list(font = list(bold = c(TRUE, FALSE)))),
    "length 1 or 3"
  )
  expect_error(new_style(1:3, cell = list(fill = c("red", "blue"))), "length 1 or 3")
  expect_error(new_style(1:3, comment = c("a", "b")), "length 1 or 3")
  expect_error(new_style(1:3, other = list(locked = c(TRUE, FALSE))), "length 1 or 3")
})

test_that("colours are normalised to #RRGGBB", {
  x <- new_style(1:4, cell = list(fill = c("red", "#f00", "#00ff00", NA)))
  expect_equal(style(x)$cell$fill, c("#FF0000", "#FF0000", "#00FF00", NA))
  y <- new_style(1, aes = list(font = list(color = "blue")))
  expect_equal(style(y)$aes$font$color, "#0000FF")
  z <- new_style(1, cell = list(border = list(color = "white")))
  expect_equal(style(z)$cell$border$top$color, "#FFFFFF")
})

test_that("bad colours error", {
  expect_error(new_style(1, cell = list(fill = "notacolour")), "unknown colour")
  expect_error(new_style(1, cell = list(fill = 1)), "must be a colour")
})

test_that("underline TRUE/FALSE means single/none", {
  x <- new_style(1:2, aes = list(font = list(underline = c(TRUE, FALSE))))
  expect_equal(style(x)$aes$font$underline, c("single", "none"))
  y <- new_style(1, aes = list(font = list(underline = "double")))
  expect_equal(style(y)$aes$font$underline, "double")
})

test_that("border shorthand applies to all sides and per-side lists override", {
  x <- new_style(1, cell = list(border = list(style = "thin", color = "red")))
  b <- style(x)$cell$border
  for (side in c("left", "right", "top", "bottom")) {
    expect_equal(b[[side]]$style, "thin")
    expect_equal(b[[side]]$color, "#FF0000")
  }

  y <- new_style(1, cell = list(border = list(
    style = "thin", color = "red",
    bottom = list(style = "double"),
    left = list(color = "blue")
  )))
  b <- style(y)$cell$border
  expect_equal(b$bottom$style, "double")
  expect_equal(b$bottom$color, "#FF0000")
  expect_equal(b$left$style, "thin")
  expect_equal(b$left$color, "#0000FF")
  expect_equal(b$top$style, "thin")

  z <- new_style(1, cell = list(border = list(bottom = list(style = "thick"))))
  expect_equal(style(z)$cell$border$bottom$style, "thick")
  expect_equal(style(z)$cell$border$top$style, NA_character_)
})

test_that("unknown names error", {
  expect_error(new_style(1, aes = list(foo = 1)), "Unknown")
  expect_error(new_style(1, aes = list(font = list(boldd = TRUE))), "Unknown")
  expect_error(new_style(1, cell = list(border = list(middle = list(style = "thin")))), "Unknown")
  expect_error(new_style(1, aes = list(TRUE)), "named list")
  expect_error(new_style(1, aes = "x"), "named list")
})

test_that("unknown enum values error", {
  expect_error(
    new_style(1, aes = list(font = list(underline = "wavy"))),
    "unknown value"
  )
  expect_error(new_style(1, aes = list(align = list(horizontal = "middle"))), "unknown value")
  expect_error(new_style(1, aes = list(font = list(vert_align = "up"))), "unknown value")
  expect_error(new_style(1, cell = list(border = list(style = "wobbly"))), "unknown value")
})

test_that("leaves cannot be lists and types are checked", {
  expect_error(new_style(1, aes = list(font = list(bold = list(TRUE)))), "must be a vector")
  expect_error(new_style(1, aes = list(font = list(size = "big"))))
})

test_that("other is kept unvalidated, recycled and may nest", {
  x <- new_style(1:3, other = list(locked = TRUE, nested = list(a = 1:3)))
  expect_equal(style(x)$other$locked, rep(TRUE, 3))
  expect_equal(style(x)$other$nested$a, 1:3)
})

test_that("a style<- assignment validates", {
  x <- new_style(1:3)
  expect_error(style(x) <- list(aes = list(font = list(bold = c(TRUE, FALSE)))), "length 1 or 3")
  expect_error(style(x) <- list(foo = 1), "Unknown")
})
