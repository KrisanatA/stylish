test_that("proxy and restore round trip", {
  x <- new_style(c(1, 2, 3), cell = list(fill = c("red", "green", "blue")),
                 note = c("a", NA, "c"), other = list(locked = TRUE))
  p <- vctrs::vec_proxy(x)
  expect_s3_class(p, "data.frame")
  expect_named(p, c("data", "style"))
  r <- vctrs::vec_restore(p, x)
  expect_true(is_stylish(r))
  expect_equal(unstyle(r), unstyle(x))
  expect_equal(style(r)$cell$fill, style(x)$cell$fill)
  expect_equal(format(style(r)$note), format(style(x)$note))
  expect_equal(style(r)$other$locked, rep(TRUE, 3))
})

test_that("vec_slice, vec_c and vec_rep keep styles", {
  x <- new_style(c(1, 2, 3), cell = list(fill = c("red", "green", "blue")))
  s <- vctrs::vec_slice(x, c(3, 1))
  expect_equal(unstyle(s), c(3, 1))
  expect_equal(style(s)$cell$fill, c("#0000FF", "#FF0000"))

  y <- new_style(4, cell = list(fill = "black"))
  z <- vctrs::vec_c(x, y)
  expect_equal(unstyle(z), 1:4 + 0)
  expect_equal(style(z)$cell$fill, c("#FF0000", "#00FF00", "#0000FF", "#000000"))
  expect_equal(unstyle(vctrs::vec_rep(y, 2)), c(4, 4))
})

test_that("vec_ptype2 combines stylish with stylish, and casts data", {
  x <- new_style(1L, cell = list(fill = "red"))
  y <- new_style(2.5, cell = list(fill = "blue"))
  z <- vctrs::vec_c(x, y)
  expect_equal(unstyle(z), c(1, 2.5))
  expect_equal(style(z)$cell$fill, c("#FF0000", "#0000FF"))
  expect_equal(vctrs::vec_ptype_full(x), "stylish<integer>")
  expect_equal(vctrs::vec_ptype_abbr(x), "int~")
})

test_that("equality, ordering and uniqueness use the data alone", {
  x <- new_style(c(2, 1, 2), cell = list(fill = c("red", "green", "blue")))
  expect_equal(vctrs::vec_unique_count(x), 2L)
  expect_equal(vctrs::vec_order(x), c(2L, 1L, 3L))
  expect_equal(vctrs::vec_duplicate_detect(x), c(TRUE, FALSE, TRUE))
  expect_equal(order(unstyle(x)), c(2, 1, 3))
})

test_that("tibble keeps styles through slicing and rbind", {
  x <- new_style(c(3, 1, 2), cell = list(fill = c("red", "green", "blue")))
  tb <- tibble::tibble(id = 1:3, x = x)
  expect_true(is_stylish(tb$x))
  s <- tb[c(3, 1), ]
  expect_equal(unstyle(s$x), c(2, 3))
  expect_equal(style(s$x)$cell$fill, c("#0000FF", "#FF0000"))
  b <- vctrs::vec_rbind(tb, tb)
  expect_equal(nrow(b), 6L)
  expect_true(is_stylish(b$x))
  expect_equal(style(b$x)$cell$fill, rep(c("#FF0000", "#00FF00", "#0000FF"), 2))
})

test_that("a data.frame column of stylish data works", {
  df <- data.frame(id = 1:3)
  df$x <- new_style(c(1, 2, 3), cell = list(fill = "red"))
  expect_true(is_stylish(df$x))
  expect_true(is_stylish(df[2:3, ]$x))
})

test_that("dplyr filter and arrange keep styles", {
  skip_if_not_installed("dplyr")
  x <- new_style(c(3, 1, 2), cell = list(fill = c("red", "green", "blue")),
                 note = c("c3", "c1", "c2"))
  tb <- tibble::tibble(id = 1:3, x = x)

  f <- dplyr::filter(tb, id > 1)
  expect_equal(unstyle(f$x), c(1, 2))
  expect_equal(style(f$x)$cell$fill, c("#00FF00", "#0000FF"))

  a <- dplyr::arrange(tb, x)
  expect_equal(unstyle(a$x), c(1, 2, 3))
  expect_equal(style(a$x)$cell$fill, c("#00FF00", "#0000FF", "#FF0000"))
  expect_equal(format(style(a$x)$note), c("c1", "c2", "c3"))

  d <- dplyr::arrange(tb, dplyr::desc(x))
  expect_equal(unstyle(d$x), c(3, 2, 1))

  fl <- dplyr::filter(tb, x > 1)
  expect_equal(style(fl$x)$cell$fill, c("#FF0000", "#0000FF"))
})

test_that("dplyr bind_rows and mutate keep styles", {
  skip_if_not_installed("dplyr")
  x <- new_style(c(1, 2), cell = list(fill = c("red", "green")))
  y <- new_style(3, cell = list(fill = "blue"))
  b <- dplyr::bind_rows(tibble::tibble(x = x), tibble::tibble(x = y))
  expect_equal(unstyle(b$x), c(1, 2, 3))
  expect_equal(style(b$x)$cell$fill, c("#FF0000", "#00FF00", "#0000FF"))

  b2 <- dplyr::bind_rows(tibble::tibble(x = x), tibble::tibble(x = 9))
  expect_true(is_stylish(b2$x))

  m <- dplyr::mutate(tibble::tibble(x = x), y = x * 2)
  expect_true(is_stylish(m$y))
  expect_equal(unstyle(m$y), c(2, 4))
  expect_equal(style(m$y)$cell$fill, c("#FF0000", "#00FF00"))
})

test_that("dplyr group_by and summarise work on the data", {
  skip_if_not_installed("dplyr")
  x <- new_style(c(1, 2, 3, 4))
  tb <- tibble::tibble(g = c("a", "a", "b", "b"), x = x)
  s <- dplyr::summarise(dplyr::group_by(tb, g), m = mean(x))
  expect_equal(s$m, c(1.5, 3.5))
})

test_that("lm() works with a stylish column", {
  set.seed(1)
  x <- 1:20 + 0
  y <- 2 * x + rnorm(20, sd = 0.1)
  sx <- new_style(x, cell = list(fill = "red"))
  df <- data.frame(y = y)
  df$sx <- sx
  fit <- lm(y ~ sx, data = df)
  ref <- lm(y ~ x)
  expect_equal(unname(coef(fit)), unname(coef(ref)))
  fit2 <- lm(sx ~ y)
  expect_equal(unname(coef(fit2)), unname(coef(lm(x ~ y))))
})

test_that("dplyr filter can select rows by their styles", {
  skip_if_not_installed("dplyr")
  tb <- tibble::tibble(
    id = 1:4,
    a = new_style(c(3, 8, 1, 6), font = list(bold = c(TRUE, FALSE, NA, TRUE)))
  )
  expect_equal(dplyr::filter(tb, style(a)$font$bold)$id, c(1L, 4L))
  expect_equal(dplyr::filter(tb, a$font$bold)$id, c(1L, 4L))
  # unset (NA) styles are dropped by filter(), like any NA condition
  expect_equal(dplyr::filter(tb, !style(a)$font$bold)$id, 2L)
  expect_equal(dplyr::filter(tb, !a$font$bold %in% TRUE)$id, 2:3)
  f <- dplyr::filter(tb, !a$font$bold)
  expect_true(is_stylish(f$a))
  expect_equal(f$a$font$bold, FALSE)
})

test_that("dplyr arrange sorts by the data's own type, ignoring styles", {
  skip_if_not_installed("dplyr")
  fill <- c("red", "green", "blue", "black")
  sorted <- function(data) {
    tb <- tibble::tibble(a = new_style(data, cell = list(fill = fill)))
    out <- dplyr::arrange(tb, a)$a
    expect_true(is_stylish(out))
    # styles move with their values
    expect_equal(out$cell$fill, tb$a$cell$fill[order(data, method = "radix")])
    unstyle(out)
  }
  expect_equal(sorted(c(3, NA, 1, 2)), c(1, 2, 3, NA))
  expect_equal(sorted(c(3L, 1L, 4L, 2L)), 1:4)
  expect_equal(sorted(c("b", "A", "a", "B")), c("A", "B", "a", "b"))
  f <- factor(c("hi", "lo", "mid", "lo"), levels = c("lo", "mid", "hi"))
  expect_equal(sorted(f), f[c(2, 4, 3, 1)])
  d <- as.Date("2026-12-03") + c(2, -1, 0, 1)
  expect_equal(sorted(d), sort(d))
  expect_equal(sorted(c(TRUE, FALSE, NA, FALSE)), c(FALSE, FALSE, TRUE, NA))

  # identical values keep their order whatever their styles
  tb <- tibble::tibble(id = 1:3, a = new_style(c(1, 1, 1), cell = list(fill = c("red", NA, "blue"))))
  expect_equal(dplyr::arrange(tb, a)$id, 1:3)
  expect_equal(dplyr::arrange(tb, dplyr::desc(a))$id, 1:3)
})
