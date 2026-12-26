test_that("2nd edition uses sql methods", {
  con <- structure(list(), class = c("Test", "DBIConnection"))

  local_methods(
    dbplyr_edition.Test = \(con) 2,
    sql_table_analyze.Test = \(con, ...) abort("sql_method")
  )
  expect_error(dbplyr_analyze(con), "sql_method")
})

test_that("sql_query_rows() works", {
  expect_equal(
    sql_query_rows(dialect_ansi(), ident("abc")),
    sql('SELECT COUNT(*) FROM "abc" AS "master"')
  )
})

test_that("analyse/explain sql generates expected SQL", {
  con <- dialect_ansi()
  expect_snapshot(sql_table_analyze(con, "tbl"))
  expect_snapshot(sql_query_explain(con, sql("SELECT * FROM foo")))
})

test_that("sql_query_wrap generates expected SQL", {
  unique_subquery_name_reset()

  con <- dialect_ansi()
  expect_snapshot(sql_query_wrap(con, ident("table")))
  expect_snapshot(sql_query_wrap(con, in_schema("schema", "tbl")))
  expect_snapshot(sql_query_wrap(con, sql("SELECT * FROM foo")))
})

test_that("sql_table_index generates expected SQL", {
  con <- dialect_ansi()
  expect_snapshot(sql_table_index(con, "tbl", c("a", "b")))
  expect_snapshot(sql_table_index(con, "tbl", "c", unique = TRUE))
})

test_that("sql_query_save generates expected SQL", {
  con <- dialect_ansi()

  sql <- sql("SELECT * FROM foo")
  expect_snapshot(sql_query_save(con, sql, "tbl"))
  expect_snapshot(sql_query_save(con, sql, "tbl", temporary = FALSE))
})

test_that("dbplyr_query_fields() is exported and dispatches on custom dialects", {
  expect_true("dbplyr_query_fields" %in% getNamespaceExports("dbplyr"))

  dialect <- new_sql_dialect(
    "custom_fields",
    quote_identifier = function(x) sql_quote(x, '"')
  )
  con <- with_dialect(simulate_dbi(), dialect)

  local_methods(
    dbplyr_query_fields.sql_dialect_custom_fields = function(con, sql, ...) {
      c("custom_a", "custom_b")
    }
  )

  expect_equal(
    dbplyr_query_fields(con, as_table_source("my_tbl", con = con)),
    c("custom_a", "custom_b")
  )
  expect_equal(find_variables(con, "my_tbl"), c("custom_a", "custom_b"))
})
