test_that("check_sql() checks inputs", {
  f <- function(x) check_sql(x)

  expect_snapshot(f("x"), error = TRUE)
  expect_no_error(f(sql("x")))
})

test_that("check_sql() optionally checks names", {
  f <- function(x) check_sql(x, allow_names = FALSE)

  expect_no_error(f(sql("a")))
  expect_snapshot(f(sql(a = "x")), error = TRUE)
})

test_that("check_sql() optionally allows NULL", {
  f <- function(x) check_sql(x, allow_null = TRUE)

  expect_no_error(f(NULL))
  expect_snapshot(f("x"), error = TRUE)
})

test_that("check_unsupported_dots() rejects extra arguments without evaluating them", {
  f <- \(...) check_unsupported_dots()

  expect_no_error(f())
  expect_error(f(stop("evaluated")), class = "dbplyr_error_unsupported_arg")
  expect_error(f(backend = 1), class = "dbplyr_error_unsupported_arg")
})

test_that("backend error helpers reject unused arguments", {
  expect_error(
    check_unsupported_dots(extra = TRUE),
    class = "rlib_error_dots_nonempty"
  )
  expect_error(
    check_unsupported_arg(NULL, extra = TRUE),
    class = "rlib_error_dots_nonempty"
  )
  expect_error(
    stop_unsupported_verb("slice", extra = TRUE),
    class = "rlib_error_dots_nonempty"
  )
})

test_that("backend error helpers name the backend", {
  f <- \(...) check_unsupported_dots(backend = "SQLite")

  expect_snapshot(error = TRUE, {
    f(x)
    stop_unsupported_verb("slice_head", with = "slice_min", backend = "SQLite")
  })
})
