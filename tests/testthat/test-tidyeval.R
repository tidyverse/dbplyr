test_that("simple expressions left as is", {
  lf <- lazy_frame(x = 1:10, y = 1:10)

  expect_equal(capture_dot(lf, NULL), NULL)
  expect_equal(capture_dot(lf, 10), 10)
  expect_equal(capture_dot(lf, x), sym("x"))
  expect_equal(capture_dot(lf, x + y), expr(x + y))
  expect_equal(capture_dot(lf, x[[1]]), expr(x[[1]]))

  # logicals
  expect_equal(eval(capture_dot(lf, T), globalenv()), TRUE)
  expect_equal(eval(capture_dot(lf, F), globalenv()), FALSE)
  expect_equal(capture_dot(lf, TRUE), TRUE)
  expect_equal(capture_dot(lf, FALSE), FALSE)
})

test_that("existing atomic non-variables get inlined", {
  lf <- lazy_frame(x = 1:10, y = 1:10)

  n <- 10
  expect_equal(capture_dot(lf, x + n), expr(x + 10))
})

test_that("names are stripped", {
  lf <- lazy_frame(x = "a")
  y <- c(x = "a", "b")

  expect_equal(partial_eval(quote(x %in% y), lf), expr(x %in% !!c("a", "b")))
})

test_that("c() is always evaluated locally (#1870)", {
  lf <- lazy_frame(x = "a")

  expect_equal(
    partial_eval(quote(x %in% c(as.character(1:2), LETTERS[1:2])), lf),
    expr(x %in% !!c("1", "2", "A", "B"))
  )
})

test_that("using environment of inlined quosures", {
  lf <- lazy_frame(x = 1:10, y = 1:10)

  n <- 10
  quo <- new_quosure(quote(x + n), env(n = 20))

  expect_equal(capture_dot(lf, f(!!quo)), quote(f(x + 20)))
})

test_that("use quosure environment for unevaluted formulas", {
  lf <- lazy_frame(x = 1, y = 2)

  z <- 1
  expect_equal(partial_eval(expr(~z), lf), quote(~1))
})

test_that("can look up inlined function", {
  lf <- lazy_frame(x = 1, y = 2)

  expect_equal(
    partial_eval(expr((!!mean)(x)), data = lf),
    expr(mean(x))
  )
})

test_that("respects tidy evaluation pronouns", {
  lf <- lazy_frame(x = 1, y = 2)

  x <- "X"
  X <- "XX"

  expect_equal(partial_eval(expr(.data$x), lf), expr(x))
  expect_equal(partial_eval(expr(.data[["x"]]), lf), expr(x))
  expect_equal(partial_eval(expr(.data[[x]]), lf), expr(X))

  expect_equal(partial_eval(expr(.env$x), lf), "X")
  expect_equal(partial_eval(expr(.env[["x"]]), lf), "X")
  expect_equal(partial_eval(expr(.env[[x]]), lf), "XX")
})

test_that("respects .sql pronoun", {
  lf <- lazy_frame(x = 1)

  expect_equal(partial_eval(expr(.sql$foo), lf), expr(foo))
  expect_equal(partial_eval(expr(.sql$foo(x, "y")), lf), expr(foo(x, "y")))
})

test_that("sql() is inlined", {
  lf <- lazy_frame(x = 1)

  foo <- "x"
  expect_equal(partial_eval(expr(sql(foo)), lf), sql("x"))
})

test_that("fails with multi-classes", {
  lf <- lazy_frame(x = 1, y = 2)
  x <- structure(list(), class = c('a', 'b'))
  expect_error(partial_eval(x, lf), "Unknown input type", fixed = TRUE)
})

# partial_eval_call ------------------------------------------------------------

test_that("partial_eval_call() does not force lazy bindings for function names", {
  lf <- lazy_frame(x = 1)

  env <- new_environment(parent = base_env())
  env_bind_lazy(env, sum = stop("forced!"))
  expect_equal(partial_eval_call(expr(sum(x)), lf, env), expr(sum(x)))

  # also works when the lazy binding is in an ancestor environment
  child <- new_environment(parent = env)
  expect_equal(partial_eval_call(expr(sum(x)), lf, child), expr(sum(x)))

  # lazy binding is still forced when referenced as a variable argument
  expect_error(partial_eval_call(expr(sum(sum)), lf, env), "forced!")
})

test_that("partial_eval_call() detects shiny reactives in function position", {
  lf <- lazy_frame(x = 1)
  reactive_foo <- structure(function() 1, class = "reactive")

  parent <- new_environment(list(foo = reactive_foo), parent = base_env())
  expect_error(
    partial_eval_call(expr(foo()), lf, parent),
    "Cannot translate a shiny reactive to SQL"
  )

  # skips lazy bindings and non-function objects in child environments
  lazy_child <- new_environment(parent = parent)
  env_bind_lazy(lazy_child, foo = stop("forced!"))
  expect_error(
    partial_eval_call(expr(foo()), lf, lazy_child),
    "Cannot translate a shiny reactive to SQL"
  )

  val_child <- new_environment(list(foo = 1), parent = parent)
  expect_error(
    partial_eval_call(expr(foo()), lf, val_child),
    "Cannot translate a shiny reactive to SQL"
  )

  # shadowed by a regular function in a child environment
  fun_child <- new_environment(list(foo = function(x) x), parent = parent)
  expect_equal(partial_eval_call(expr(foo(x)), lf, fun_child), expr(foo(x)))

  # skips missing arguments without erroring
  missing_env <- new_environment(list(sum = missing_arg()), parent = base_env())
  expect_equal(partial_eval_call(expr(sum(x)), lf, missing_env), expr(sum(x)))
})

# replace_sym1 -----------------------------------------------------------------

test_that("replace_sym1() replaces matching symbols", {
  expect_equal(replace_sym1(sym("x"), "x", sym("y")), sym("y"))
  expect_equal(replace_sym1(sym("z"), "x", sym("y")), sym("z"))
  expect_equal(replace_sym1(expr(x + z), "x", sym("y")), expr(y + z))
  expect_equal(replace_sym1(1, "x", sym("y")), 1)
})

test_that("replace_sym1() supports list of replacements", {
  expect_equal(
    replace_sym1(expr(x + y), c("x", "y"), list(sym("a"), sym("b"))),
    expr(a + b)
  )
})

test_that("replace_sym1() does not rewrite field names of `$` and `@` (#1812)", {
  expect_equal(replace_sym1(expr(ltr$x), "x", sym("y")), expr(ltr$x))
  expect_equal(replace_sym1(expr(ltr@x), "x", sym("y")), expr(ltr@x))

  # but still recurses into the object
  expect_equal(replace_sym1(expr(x$foo), "x", sym("y")), expr(y$foo))
  expect_equal(replace_sym1(expr(x@foo), "x", sym("y")), expr(y@foo))
})
