test_that("simulate_spark_sql() still works", {
  expect_translation(simulate_spark_sql(), x + 1, "`x` + 1.0")
})

test_that("string literals escape backslashes and quotes", {
  expect_equal(escape("a\\b", con = dialect_spark_sql()), sql("'a\\\\b'"))
  expect_equal(escape("a\\'b", con = dialect_spark_sql()), sql("'a\\\\\\'b'"))
})

test_that("custom clock functions translated correctly", {
  con <- dialect_spark_sql()
  expect_translation(con, add_years(x, 1), "ADD_MONTHS(`x`, 1.0 * 12)")
  expect_translation(con, add_days(x, 1), "DATE_ADD(`x`, 1.0)")
  expect_error(
    translate_sql(add_days(x, 1, "dots", "must", "be empty"), con = con),
    class = "rlib_error_dots_nonempty"
  )
  expect_translation(
    con,
    date_build(2020, 1, 1),
    "MAKE_DATE(2020.0, 1.0, 1.0)"
  )
  expect_translation(
    con,
    date_build(year_column, 1L, 1L),
    "MAKE_DATE(`year_column`, 1, 1)"
  )
  expect_translation(
    con,
    get_year(date_column),
    "DATE_PART('YEAR', `date_column`)"
  )
  expect_translation(
    con,
    get_month(date_column),
    "DATE_PART('MONTH', `date_column`)"
  )
  expect_translation(
    con,
    get_day(date_column),
    "DATE_PART('DAY', `date_column`)"
  )
  expect_translation(
    con,
    date_count_between(date_column_1, date_column_2, "day"),
    "DATEDIFF(`date_column_2`, `date_column_1`)"
  )
  expect_snapshot(
    error = TRUE,
    translate_sql(
      date_count_between(date_column_1, date_column_2, "year"),
      con = con
    )
  )
  expect_snapshot(
    error = TRUE,
    translate_sql(
      date_count_between(
        date_column_1,
        date_column_2,
        "day",
        n = 5
      ),
      con = con
    )
  )
})

test_that("difftime is translated correctly", {
  con <- dialect_spark_sql()
  expect_translation(
    con,
    difftime(start_date, end_date, units = "days"),
    "DATEDIFF(`end_date`, `start_date`)"
  )
  expect_translation(
    con,
    difftime(start_date, end_date),
    "DATEDIFF(`end_date`, `start_date`)"
  )

  expect_snapshot(
    error = TRUE,
    translate_sql(difftime(start_date, end_date, units = "auto"), con = con)
  )
  expect_snapshot(
    error = TRUE,
    translate_sql(
      difftime(
        start_date,
        end_date,
        tz = "UTC",
        units = "days"
      ),
      con = con
    )
  )
})

test_that("can escape Inf", {
  con <- dialect_spark_sql()

  expect_equal(escape(Inf, con = con), sql("CAST('Infinity' AS DOUBLE)"))
  expect_equal(escape(-Inf, con = con), sql("CAST('-Infinity' AS DOUBLE)"))
})

test_that("Spark SQL discovers metric view columns without SELECT *", {
  con <- simulate_spark_sql()
  local_mocked_bindings(db_get_query = function(con, sql, ...) {
    expect_equal(as.character(sql), "SHOW COLUMNS IN catalog.schema.metrics")
    data.frame(col_name = c("year", "Total sales"))
  })

  expect_equal(
    find_variables(con, I("catalog.schema.metrics")),
    c("year", "Total sales")
  )
})

test_that("Spark SQL falls back to a zero-row query for file paths", {
  con <- simulate_spark_sql()
  queries <- character()
  local_mocked_bindings(db_get_query = function(con, sql, ...) {
    queries <<- c(queries, as.character(sql))
    if (startsWith(sql, "SHOW COLUMNS")) {
      stop("TABLE_OR_VIEW_NOT_FOUND")
    }
    data.frame(x = integer())
  })

  expect_equal(find_variables(con, in_schema("json", "/tmp/data.json")), "x")
  expect_equal(queries[[1]], "SHOW COLUMNS IN `json`.`/tmp/data.json`")
  expect_match(queries[[2]], "FROM `json`.`/tmp/data.json`", fixed = TRUE)
  expect_match(queries[[2]], "WHERE (0 = 1)", fixed = TRUE)
})

test_that("Spark SQL still probes SQL queries for their fields", {
  con <- simulate_spark_sql()
  local_mocked_bindings(db_get_query = function(con, sql, ...) {
    expect_match(as.character(sql), "WHERE (0 = 1)", fixed = TRUE)
    data.frame(x = integer())
  })

  expect_equal(find_variables(con, sql("SELECT 1 AS x")), "x")
})
