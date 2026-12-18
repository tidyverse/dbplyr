#' Literal SQL escaping
#'
#' Use `sql()` to declare that a string is literal SQL and should be used
#' as is, without quoting.
#'
#' Use `sql_win()` for literal SQL that calls a window function. In `mutate()`
#' and `filter()`, dbplyr adds an `OVER` clause built from the grouping set by
#' `group_by()`, the ordering set by `window_order()`, and the frame set by
#' `window_frame()`.
#'
#' @param ... Character vectors that will be combined into a single SQL vector.
#' @param expr A string containing a call to a SQL window function.
#' @param x Object to check if it is an sql object.
#' @export
#' @examples
#' library(dplyr, warn.conflicts = FALSE)
#' # sql() just adds a class
#' sql("x + 1")
#' is.sql(sql("x + 1"))
#'
#' # You can use it when you need to insert some literal SQL in a query
#' db <- memdb_frame(x = 1:3)
#' db |> mutate(y = sql("CAST(x as VARCHAR)"))
#'
#' # sql_win() adds an OVER clause that uses the current window
#' lf <- lazy_frame(g = 1, x = 1)
#' lf |>
#'   group_by(g) |>
#'   window_order(x) |>
#'   mutate(y = sql_win("FIRST_VALUE(x)"))
sql <- function(...) {
  x <- c_character(...)
  structure(x, class = c("sql", "character"))
}

#' @export
`[.sql` <- function(x, i) {
  sql(NextMethod())
}
#' @export
`[[.sql` <- function(x, i) {
  sql(NextMethod())
}

#' @rdname sql
#' @export
sql_win <- function(expr) {
  check_string(expr, allow_empty = FALSE)
  structure(unname(expr), class = c("sql_win", "sql", "character"))
}

#' @export
`[.sql_win` <- function(x, i) {
  sql_win(NextMethod())
}
#' @export
`[[.sql_win` <- function(x, i) {
  sql_win(NextMethod())
}

#' @rdname sql
#' @export
is.sql <- function(x) inherits(x, "sql")

#' @export
print.sql <- function(x, ...) cat(format(x, ...), sep = "\n")
#' @export
format.sql <- function(x, ...) {
  if (length(x) == 0) {
    paste0("<SQL> [empty]")
  } else {
    paste0("<SQL> ", x, ifelse(names2(x) == "", "", paste0(" AS ", names2(x))))
  }
}
