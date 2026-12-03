thread <- function(x, i) vctrs::vec_data(style(x)$comment)[[i]]

test_that("comments default to none", {
  x <- new_style(1:2)
  expect_s3_class(style(x)$comment, "stylish_comment")
  expect_length(style(x)$comment, 2)
  expect_equal(format(style(x)$comment), c(NA_character_, NA_character_))
})

test_that("a character vector gives one comment per element, NA for none", {
  x <- new_style(1:3, comment = c("a", NA, "c"))
  expect_equal(format(style(x)$comment), c("a", NA, "c"))
  expect_null(thread(x, 2))
  expect_equal(thread(x, 1)$text, "a")
  expect_true(is.na(thread(x, 1)$author))
  expect_s3_class(thread(x, 1), "tbl_df")
  expect_named(thread(x, 1), c("author", "text", "time"))
})

test_that("a single comment is recycled", {
  x <- new_style(1:3, comment = "same")
  expect_equal(format(style(x)$comment), rep("same", 3))
  y <- new_style(1:3, comment = NA)
  expect_equal(format(style(y)$comment), rep(NA_character_, 3))
})

test_that("comments can be a list of NULL, strings and data frames", {
  df <- data.frame(
    author = c("Carol", "Dan"),
    text = c("Is this right?", "Yes"),
    time = as.POSIXct(c("2024-01-01 10:00:00", "2024-01-01 11:00:00"), tz = "UTC")
  )
  x <- new_style(1:4, comment = list(NULL, "hello", df, NA))
  expect_null(thread(x, 1))
  expect_equal(thread(x, 2)$text, "hello")
  expect_equal(nrow(thread(x, 3)), 2L)
  expect_equal(thread(x, 3)$author, c("Carol", "Dan"))
  expect_equal(thread(x, 3)$time, df$time)
  expect_null(thread(x, 4))
  expect_equal(
    format(style(x)$comment),
    c(NA, "hello", "Carol: Is this right? (+1 reply)", NA)
  )
})

test_that("a data frame given for one element thread is recycled", {
  x <- new_style(1:2, comment = data.frame(text = "t"))
  expect_equal(format(style(x)$comment), c("t", "t"))
})

test_that("bad comments error", {
  expect_error(new_style(1, comment = 1), "must be a character vector")
  expect_error(new_style(1, comment = list(1)), "must be a string")
  expect_error(new_style(1, comment = list(data.frame(a = "x"))), "text")
  expect_error(new_style(1, comment = list(data.frame(text = "x", foo = 1))), "unknown column")
})

test_that("an empty data frame means no comment", {
  x <- new_style(1, comment = list(data.frame(text = character())))
  expect_null(thread(x, 1))
})

test_that("format() collapses whitespace and counts replies", {
  x <- new_style(1:3, comment = list(
    "line one\n  line two",
    data.frame(author = c("A", "B", "C"), text = c("q", "r", "s")),
    data.frame(text = c("q", "r"))
  ))
  expect_equal(
    format(style(x)$comment),
    c("line one line two", "A: q (+2 replies)", "q (+1 reply)")
  )
})

test_that("reply() turns a single comment into a thread", {
  x <- new_style(c(1, 2, 3), comment = c(NA, NA, "Is this right?"))
  y <- reply(x, 3, "Yes", author = "Mitchell", time = as.POSIXct("2024-01-01", tz = "UTC"))
  expect_true(is_stylish(y))
  expect_equal(unstyle(y), unstyle(x))
  th <- thread(y, 3)
  expect_equal(th$text, c("Is this right?", "Yes"))
  expect_equal(th$author, c(NA, "Mitchell"))
  expect_equal(th$time[2], as.POSIXct("2024-01-01", tz = "UTC"))
  expect_equal(format(style(y)$comment)[3], "Is this right? (+1 reply)")
  expect_null(thread(y, 1))
})

test_that("reply() starts a new thread where there is no comment", {
  x <- new_style(1:3)
  y <- reply(x, c(1, 3), c("a", "b"), author = "Carol")
  expect_null(thread(y, 2))
  expect_equal(thread(y, 1)$text, "a")
  expect_equal(thread(y, 3)$text, "b")
  expect_equal(format(style(y)$comment), c("Carol: a", NA, "Carol: b"))
  expect_s3_class(thread(y, 1)$time, "POSIXct")
})

test_that("reply() accepts logical positions and recycles text", {
  x <- new_style(1:3)
  y <- reply(x, c(TRUE, FALSE, TRUE), "ok")
  expect_equal(format(style(y)$comment), c("ok", NA, "ok"))
})

test_that("repeated replies grow the thread", {
  x <- new_style(1, comment = "q")
  x <- reply(x, 1, "r1", author = "A")
  x <- reply(x, 1, "r2", author = "B")
  expect_equal(thread(x, 1)$text, c("q", "r1", "r2"))
  expect_equal(format(style(x)$comment), "q (+2 replies)")
})

test_that("reply() works on the comments directly and errors on others", {
  x <- new_style(1:2, comment = c("a", "b"))
  cm <- reply(style(x)$comment, 1, "r", author = "Z")
  expect_s3_class(cm, "stylish_comment")
  expect_equal(format(cm), c("a (+1 reply)", "b"))
  expect_error(reply(1:2, 1, "x"), "must be a")
  expect_error(reply(x, 1:2, c("a", "b", "c")))
})

test_that("comments survive subsetting and c()", {
  x <- new_style(1:3, comment = c("a", NA, "c"))
  expect_equal(format(style(x[c(3, 2)])$comment), c("c", NA))
  expect_equal(format(style(c(x, x))$comment), c("a", NA, "c", "a", NA, "c"))
})

test_that("comment vectors print", {
  cm <- style(new_style(1:2, comment = c("a", NA)))$comment
  expect_output(print(cm), "<none>")
  expect_equal(vctrs::vec_ptype_abbr(cm), "comment")
  expect_equal(vctrs::vec_ptype_full(cm), "comment")
})
