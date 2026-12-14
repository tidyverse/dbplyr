test_that("rendering table wraps in SELECT *", {
  out <- local_memdb_frame("test-sql-build", x = 1)
  expect_snapshot(out |> sql_render())
  expect_equal(out |> collect(), tibble(x = 1))
})

test_that("CTEs leave bare tables and SQL queries unchanged", {
  with_cte <- sql_options(cte = TRUE)
  out <- local_memdb_frame("test-sql-build", x = 1)
  expect_equal(sql_render(out, sql_options = with_cte), sql_render(out))
  expect_equal(collect(out, sql_options = with_cte), tibble(x = 1))

  query <- sql("SELECT 1 AS x")
  expect_equal(sql_render(tbl(memdb(), query), sql_options = with_cte), query)
})
