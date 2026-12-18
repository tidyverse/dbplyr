# sql_win() creates a sql subclass

    Code
      sql_win(c("SUM(x)", "MAX(x)"))
    Condition
      Error in `sql_win()`:
      ! `expr` must be a single string, not a character vector.
    Code
      sql_win("")
    Condition
      Error in `sql_win()`:
      ! `expr` must be a single string, not the empty string "".
    Code
      x[c(1, 1)]
    Condition
      Error in `sql_win()`:
      ! `expr` must be a single string, not a <sql> object.

# can format sql

    Code
      sql()
    Output
      <SQL> [empty]

---

    Code
      sql(a = "x", "y")
    Output
      <SQL> x AS a
      <SQL> y

