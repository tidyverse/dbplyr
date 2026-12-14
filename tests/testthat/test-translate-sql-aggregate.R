test_that("aggregation functions warn once if na.rm = FALSE", {
  local_show_na_rm_warning()
  con <- dialect_ansi()

  expect_no_warning(translate_sql(mean(x, na.rm = TRUE), con = con))
  expect_snapshot(translate_sql(mean(x, na.rm = FALSE), con = con))
  expect_no_warning(translate_sql(mean(x, na.rm = FALSE), con = con))
})

test_that("sql_not_supported() reports unsupported functions", {
  expect_error(
    sql_not_supported("cor")(),
    class = "dbplyr_error_unsupported_fn"
  )
  expect_snapshot(error = TRUE, {
    sql_not_supported("cor")()
    sql_not_supported("cor", backend = "Access")()
  })
})

test_that("aggregate and window contexts suggest workarounds", {
  expect_snapshot(error = TRUE, {
    sql_not_supported("median", "aggregate", "SQL Server")(x)
    sql_not_supported("median", "aggregate")(x)
    sql_not_supported("median", "window", "Redshift")(x)
    sql_not_supported("median", "window")(x)
  })
})

test_that("quantile and median don't change without warning", {
  con <- dialect_ansi()
  expect_snapshot(translate_sql(
    quantile(x, 0.75, na.rm = TRUE),
    con = con,
    window = FALSE
  ))
  expect_snapshot(translate_sql(
    quantile(x, 0.75, na.rm = TRUE),
    con = con,
    vars_group = "g"
  ))
  expect_snapshot(translate_sql(
    median(x, na.rm = TRUE),
    con = con,
    window = FALSE
  ))
  expect_snapshot(translate_sql(
    median(x, na.rm = TRUE),
    con = con,
    vars_group = "g"
  ))
})

test_that("checks for invalid probs", {
  expect_error(check_probs("a"), "number")
  expect_error(check_probs(1:3), "vector")
})
