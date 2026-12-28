try_msg <- rex::rex("Use methods::canCoerce(x, cl) instead of try(as(x, cl)).")
trycatch_msg <- rex::rex("Use methods::canCoerce(x, cl) instead of tryCatch(as(x, cl), ...).")

test_that("can_coerce_linter skips allowed usages", {
  linter <- can_coerce_linter()

  expect_no_lint("canCoerce(x, 'numeric')", linter)
  expect_no_lint("methods::canCoerce(x, 'numeric')", linter)
  expect_no_lint("as(x, 'numeric')", linter)
  expect_no_lint("try(foo(x))", linter)
  expect_no_lint("tryCatch(foo(x), error = identity)", linter)

  # Passing strict = or ext = to as() has no direct equivalent in canCoerce()
  expect_no_lint("try(as(x, 'numeric', strict = FALSE))", linter)
  expect_no_lint("try(as(x, 'numeric', ext = possibleExtends('a', 'b')))", linter)
  expect_no_lint("try(as(x, 'numeric', FALSE))", linter)
  expect_no_lint("try(x |> as('numeric', FALSE))", linter)

  # Multi-statement block inside try() / tryCatch(), or as() in an error handler
  expect_no_lint("try({ y <- as(x, 'numeric'); y + 1 })", linter)
  expect_no_lint("try({ y = 1; as(x, 'numeric') })", linter)
  expect_no_lint("tryCatch(foo(x), error = function(e) as(x, 'numeric'))", linter)
  expect_no_lint("try(as(x, 'numeric') <- 1)", linter)

  # tryCatch() without an error-catching handler does not catch coercion errors
  expect_no_lint("tryCatch(as(x, 'numeric'))", linter)
  expect_no_lint("tryCatch(as(x, 'numeric'), warning = function(w) NULL)", linter)
  expect_no_lint("tryCatch(as(x, 'numeric'), message = function(m) NULL)", linter)
  expect_no_lint("tryCatch(as(x, 'numeric'), finally = cleanup())", linter)

  # Method calls and non-methods / non-base namespaces
  expect_no_lint("try(x$as(y, 'numeric'))", linter)
  expect_no_lint("x$try(as(y, 'numeric'))", linter)
  expect_no_lint("try(otherpkg::as(x, 'numeric'))", linter)
  expect_no_lint("otherpkg::try(as(x, 'numeric'))", linter)

  # Missing expr = argument followed by another kwarg
  expect_no_lint("try(expr = , silent = as(x, 'numeric'))", linter)

  # Piped calls where as() is not bound to expr= or pipe is not lazy/forwarding
  expect_no_lint("compute() |> try(as(x, 'logical'))", linter)
  expect_no_lint("compute() %!>% try(as(x, 'logical'))", linter)
  expect_no_lint("as(x, 'logical') |> try(foo(), silent = _)", linter)
  expect_no_lint("as(x, 'logical') %>% try(foo(), .)", linter)
  expect_no_lint("as(x, 'logical') %!>% try(silent = TRUE)", linter)
  expect_no_lint("as(x, 'logical') %T>% try(silent = TRUE)", linter)
  expect_no_lint("as(x, 'logical') %$% try(silent = TRUE)", linter)
  expect_no_lint("try(x %$% as('numeric'))", linter)
  expect_no_lint("try(x %<>% as('numeric'))", linter)
})

test_that("can_coerce_linter blocks try(as(x, cl)) and tryCatch(as(x, cl), ...)", {
  linter <- can_coerce_linter()

  expect_lint(
    "try(as(x, 'numeric'))",
    list(try_msg, line_number = 1L, column_number = 1L, ranges = list(c(1L, 21L))),
    linter
  )
  expect_lint(
    "try(as(x, 'numeric'), silent = TRUE)",
    list(try_msg, line_number = 1L, column_number = 1L),
    linter
  )
  expect_lint(
    "try(silent = TRUE, expr = as(x, 'numeric'))",
    list(try_msg, line_number = 1L, column_number = 1L),
    linter
  )
  expect_lint(
    "try(silent = TRUE, as(x, 'numeric'))",
    list(try_msg, line_number = 1L, column_number = 1L),
    linter
  )
  expect_lint(
    "try(as(object = x, Class = 'numeric'))",
    list(try_msg, line_number = 1L, column_number = 1L),
    linter
  )
  expect_lint(
    "base::try(methods::as(x, 'numeric'))",
    list(try_msg, line_number = 1L, column_number = 1L),
    linter
  )
  expect_lint(
    "`try`(`as`(x, 'numeric'))",
    list(try_msg, line_number = 1L, column_number = 1L),
    linter
  )
  expect_lint(
    "try({ as(x, 'numeric') })",
    list(try_msg, line_number = 1L, column_number = 1L),
    linter
  )
  expect_lint(
    "!inherits(try(as(x, 'numeric'), silent = TRUE), 'try-error')",
    list(try_msg, line_number = 1L, column_number = 11L, ranges = list(c(11L, 46L))),
    linter
  )

  expect_lint(
    "tryCatch(as(x, 'numeric'), error = function(e) FALSE)",
    list(trycatch_msg, line_number = 1L, column_number = 1L, ranges = list(c(1L, 53L))),
    linter
  )
  expect_lint(
    "tryCatch(as(x, 'numeric'), simpleError = function(e) FALSE)",
    list(trycatch_msg, line_number = 1L, column_number = 1L),
    linter
  )
  expect_lint(
    "tryCatch(as(x, 'numeric'), condition = function(e) FALSE)",
    list(trycatch_msg, line_number = 1L, column_number = 1L),
    linter
  )
  expect_lint(
    "tryCatch({ as(x, 'numeric') }, error = function(e) NULL)",
    list(trycatch_msg, line_number = 1L, column_number = 1L),
    linter
  )
  expect_lint(
    "tryCatch(error = function(e) NULL, as(x, 'numeric'))",
    list(trycatch_msg, line_number = 1L, column_number = 1L),
    linter
  )
  expect_lint(
    "tryCatch(error = function(e) NULL, expr = as(x, 'numeric'))",
    list(trycatch_msg, line_number = 1L, column_number = 1L),
    linter
  )
})

test_that("can_coerce_linter handles pipes", {
  linter <- can_coerce_linter()

  expect_lint("try(x |> as('numeric'))", try_msg, linter)
  expect_lint("try(x |> as(Class = 'numeric', object = _))", try_msg, linter)
  expect_lint("try(x %>% as('numeric'))", try_msg, linter)
  expect_lint("try(x %>% as(., 'numeric'))", try_msg, linter)
  expect_lint("try(x %!>% as('numeric'))", try_msg, linter)
  expect_lint(
    "as(x, 'numeric') |> try(silent = TRUE)",
    list(try_msg, line_number = 1L, column_number = 21L, ranges = list(c(21L, 38L))),
    linter
  )
  expect_lint("as(x, 'numeric') |> try(expr = _, silent = TRUE)", try_msg, linter)
  expect_lint("TRUE |> try(as(x, 'numeric'), silent = _)", try_msg, linter)
  expect_lint("as(x, 'numeric') %>% tryCatch(error = identity)", trycatch_msg, linter)
  expect_lint("as(x, 'numeric') %>% try(., silent = TRUE)", try_msg, linter)
  expect_lint("as(x, 'numeric') %>% try(expr = ., silent = TRUE)", try_msg, linter)
  expect_lint("TRUE %>% try(as(x, 'numeric'), .)", try_msg, linter)
  expect_lint("df %$% try(as(x, 'numeric'))", try_msg, linter)
  expect_lint(
    "x |> as('numeric') |> try()",
    list(try_msg, line_number = 1L, column_number = 23L, ranges = list(c(23L, 27L))),
    linter
  )
})

test_that("lints vectorize", {
  expect_lint(
    trim_some("{
      try(as(x, 'numeric'))
      tryCatch(as(y, 'character'), error = identity)
      x |> as('logical') |> try(silent = TRUE)
    }"),
    list(
      list(try_msg, line_number = 2L, column_number = 3L, ranges = list(c(3L, 23L))),
      list(trycatch_msg, line_number = 3L, column_number = 3L, ranges = list(c(3L, 48L))),
      list(try_msg, line_number = 4L, column_number = 25L, ranges = list(c(25L, 42L)))
    ),
    can_coerce_linter()
  )
})
