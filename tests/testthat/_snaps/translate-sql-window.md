# frame is checked

    Code
      translate_sql(sum(x, na.rm = TRUE), con = con, vars_frame = c(1, 0))
    Condition
      Warning:
      Windowed expression `SUM("x")` does not have explicit order.
      i Please use `arrange()`, `window_order()`, or `.order` to make deterministic.
      Error in `rows()`:
      ! `from` (1) must be less than `to` (0)

# win_rank works in both directions

    Code
      translate_sql(row_number(x), con = con)
    Output
      <SQL> CASE
      WHEN (NOT(("x" IS NULL))) THEN ROW_NUMBER() OVER (PARTITION BY (CASE WHEN (("x" IS NULL)) THEN 1 ELSE 0 END) ORDER BY "x")
      END

---

    Code
      translate_sql(row_number(desc(x)), con = con)
    Output
      <SQL> CASE
      WHEN (NOT(("x" IS NULL))) THEN ROW_NUMBER() OVER (PARTITION BY (CASE WHEN (("x" IS NULL)) THEN 1 ELSE 0 END) ORDER BY "x" DESC)
      END

# win_rank works with multiple variables

    Code
      translate_sql(row_number(tibble(x, desc(y))), con = con)
    Output
      <SQL> CASE
      WHEN (NOT(("x" IS NULL) OR ("y" IS NULL))) THEN ROW_NUMBER() OVER (PARTITION BY (CASE WHEN (("x" IS NULL) OR ("y" IS NULL)) THEN 1 ELSE 0 END) ORDER BY "x", "y" DESC)
      END

# win_rank(c()) gives an informative error

    Code
      translate_sql(row_number(c(x)), con = con)
    Condition
      Error in `row_number()`:
      ! Can't use `c()` in `ROW_NUMBER()`
      i Did you mean to use `tibble(x)` instead?

# row_number() with and without group_by() and arrange()

    Code
      mutate(mf, rown = row_number())
    Output
      <SQL>
      SELECT *, ROW_NUMBER() OVER () AS "rown"
      FROM "df"

---

    Code
      mutate(group_by(mf, y), rown = row_number())
    Output
      <SQL>
      SELECT *, ROW_NUMBER() OVER (PARTITION BY "y") AS "rown"
      FROM "df"

---

    Code
      mutate(arrange(group_by(mf, y), y), rown = row_number())
    Output
      <SQL>
      SELECT *, ROW_NUMBER() OVER (PARTITION BY "y" ORDER BY "y") AS "rown"
      FROM "df"
      ORDER BY "y"

---

    Code
      mutate(arrange(mf, y), rown = row_number())
    Output
      <SQL>
      SELECT *, ROW_NUMBER() OVER (ORDER BY "y") AS "rown"
      FROM "df"
      ORDER BY "y"

# window_frame()

    Code
      show_query(mutate(window_order(window_frame(lf, -3, 0), x), z = sum(y, na.rm = TRUE)))
    Output
      <SQL>
      SELECT *, SUM("y") OVER (ORDER BY "x" ROWS 3 PRECEDING) AS "z"
      FROM "df"

---

    Code
      show_query(mutate(window_order(window_frame(lf, -3), x), z = sum(y, na.rm = TRUE)))
    Output
      <SQL>
      SELECT
        *,
        SUM("y") OVER (ORDER BY "x" ROWS BETWEEN 3 PRECEDING AND UNBOUNDED FOLLOWING) AS "z"
      FROM "df"

# window_frame() checks arguments

    Code
      window_frame(lf, "a")
    Condition
      Error in `window_frame()`:
      ! `from` must be a whole number, not the string "a".

---

    Code
      window_frame(lf, 1:2)
    Condition
      Error in `window_frame()`:
      ! `from` must be a whole number, not an integer vector.

---

    Code
      window_frame(lf, 1, "a")
    Condition
      Error in `window_frame()`:
      ! `to` must be a whole number, not the string "a".

---

    Code
      window_frame(lf, 1, 1:2)
    Condition
      Error in `window_frame()`:
      ! `to` must be a whole number, not an integer vector.

# sql_win() uses the current group, order, and frame (#1526)

    Code
      mutate(lf, z = sql_win("FIRST_VALUE(y)"))
    Output
      <SQL>
      SELECT *, FIRST_VALUE(y) OVER () AS "z"
      FROM "df"
    Code
      mutate(window_frame(window_order(group_by(lf, g), x), -Inf, -1), z = sql_win(
        "COLLECT_LIST(y)"))
    Output
      <SQL>
      SELECT
        *,
        COLLECT_LIST(y) OVER (PARTITION BY "g" ORDER BY "x" ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING) AS "z"
      FROM "df"

# filter() computes sql_win() in a subquery

    Code
      filter(group_by(lf, g), sql_win("MAX(x)") == x)
    Output
      <SQL>
      SELECT "g", "x"
      FROM (
        SELECT *, MAX(x) OVER (PARTITION BY "g") AS "col01"
        FROM "df"
      ) AS "q01"
      WHERE ("col01" = "x")

# sql_win() errors in summarise()

    Code
      summarise(group_by(lf, g), y = sql_win("SUM(x)") + 1)
    Condition
      Error:
      ! `sql_win()` is only available in a windowed (`mutate()`) context

