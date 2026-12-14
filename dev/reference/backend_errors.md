# Signal that a feature is not supported

These helpers produce consistent error messages when a feature is not
supported by a database backend. They are useful both when implementing
dplyr verbs and when writing SQL translations for a new backend.

- `check_unsupported_arg()` errors if an argument has a value that can't
  be translated to SQL.

- `check_unsupported_dots()` errors if the caller's `...` contains any
  arguments. Call it inside the translation without forwarding `...`.

- `stop_unsupported_verb()` errors that a dplyr verb is not supported on
  database backends, optionally suggesting an alternative verb.

## Usage

``` r
check_unsupported_arg(
  x,
  allowed = NULL,
  allow_null = FALSE,
  ...,
  backend = NULL,
  arg = caller_arg(x),
  call = caller_env()
)

check_unsupported_dots(..., backend = NULL, call = caller_env())

stop_unsupported_verb(f, ..., with = NULL, backend = NULL, call = caller_env())
```

## Arguments

- x:

  An argument supplied by the user.

- allowed:

  The only supported value for `x`. If `NULL`, the argument is not
  supported at all.

- allow_null:

  Is `NULL` an allowed value for `x`?

- ...:

  Reserved for future expansion; must be empty.

- backend:

  The name of the backend, used in the error message.

- arg:

  An argument name as a string. This argument will be mentioned in error
  messages as the input that is at the origin of a problem.

- call:

  The execution environment of a currently running function, e.g.
  [`caller_env()`](https://rlang.r-lib.org/reference/stack.html). The
  function will be mentioned in error messages as the source of the
  error.

- f:

  The name of the unsupported verb or function, as a string.

- with:

  The name of an alternative verb to suggest instead.

## See also

[`sql_not_supported()`](https://dbplyr.tidyverse.org/dev/reference/sql_translation_agg.md)
for signalling that a function has no SQL translation.
