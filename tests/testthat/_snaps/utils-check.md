# check_sql() checks inputs

    Code
      f("x")
    Condition
      Error in `f()`:
      ! `x` must be a <sql>, not the string "x".

# check_sql() optionally checks names

    Code
      f(sql(a = "x"))
    Condition
      Error in `f()`:
      ! `x` must be an unnamed <sql>, not a <sql> object.

# check_sql() optionally allows NULL

    Code
      f("x")
    Condition
      Error in `f()`:
      ! `x` must be a <sql> or `NULL`, not the string "x".

# backend error helpers name the backend

    Code
      f(x)
    Condition
      Error in `f()`:
      ! Additional arguments aren't supported on SQLite.
    Code
      stop_unsupported_verb("slice_head", with = "slice_min", backend = "SQLite")
    Condition
      Error:
      ! `slice_head()` isn't supported on SQLite.
      i Please use `slice_min()` instead.

