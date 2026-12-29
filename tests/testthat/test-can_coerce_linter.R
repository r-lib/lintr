try_msg <- rex::rex("Use methods::canCoerce(x, cl) instead of try(as(x, cl)).")

test_that("can_coerce_linter skips allowed usages", {
  linter <- can_coerce_linter()

  expect_no_lint("canCoerce(x, 'MyClass')", linter)
  expect_no_lint("methods::canCoerce(x, 'MyClass')", linter)
  expect_no_lint("as(x, 'MyClass')", linter)
  expect_no_lint("try(foo(x))", linter)

  # tryCatch() is allowed for runtime error handling / wrapping
  expect_no_lint("tryCatch(as(x, 'MyClass'), error = function(e) NULL)", linter)
  expect_no_lint("tryCatch(as(x, 'MyClass'), error = function(e) stop('Coercion failed: ', e$message))", linter)

  # Passing strict = or ext = to as() has no direct equivalent in canCoerce()
  expect_no_lint("try(as(x, 'MyClass', strict = FALSE))", linter)
  expect_no_lint("try(as(x, 'MyClass', ext = possibleExtends('a', 'b')))", linter)
  expect_no_lint("try(as(x, 'MyClass', FALSE))", linter)
  expect_no_lint("try(x |> as('MyClass', FALSE))", linter)

  # Multi-statement block or replacement call inside try()
  expect_no_lint("try({ y <- as(x, 'MyClass'); y + 1 })", linter)
  expect_no_lint("try({ y = 1; as(x, 'MyClass') })", linter)
  expect_no_lint("try(as(x, 'MyClass') <- 1)", linter)

  # Method calls and non-methods / non-base namespaces
  expect_no_lint("try(x$as(y, 'MyClass'))", linter)
  expect_no_lint("x$try(as(y, 'MyClass'))", linter)
  expect_no_lint("try(otherpkg::as(x, 'MyClass'))", linter)
  expect_no_lint("otherpkg::try(as(x, 'MyClass'))", linter)

  # as() passed to a non-expr kwarg (with or without expr=)
  expect_no_lint("try(foo(x), silent = as(y, 'MyClass'))", linter)
  expect_no_lint("try(silent = as(y, 'MyClass'))", linter)
  expect_no_lint("try(expr = , silent = as(x, 'MyClass'))", linter)

  # Piped calls where as() is not bound to expr= or pipe is not lazy/forwarding
  expect_no_lint("compute() |> try(as(x, 'MyClass'))", linter)
  expect_no_lint("compute() %!>% try(as(x, 'MyClass'))", linter)
  expect_no_lint("as(x, 'MyClass') %>% try(foo(), .)", linter)
  expect_no_lint("as(x, 'MyClass') %!>% try(silent = TRUE)", linter)
  expect_no_lint("as(x, 'MyClass') %T>% try(silent = TRUE)", linter)
  expect_no_lint("as(x, 'MyClass') %$% try(silent = TRUE)", linter)
  expect_no_lint("try(x %$% as('MyClass'))", linter)
  expect_no_lint("try(x %<>% as('MyClass'))", linter)
})

test_that("can_coerce_linter blocks try(as(x, cl))", {
  linter <- can_coerce_linter()

  expect_lint("try(as(x, 'MyClass'))", try_msg, linter)
  expect_lint("try(as(x, 'MyClass'), silent = TRUE)", try_msg, linter)
  expect_lint("try(silent = TRUE, expr = as(x, 'MyClass'))", try_msg, linter)
  expect_lint("try(silent = TRUE, as(x, 'MyClass'))", try_msg, linter)
  expect_lint("try(as(object = x, Class = 'MyClass'))", try_msg, linter)
  expect_lint("base::try(methods::as(x, 'MyClass'))", try_msg, linter)
  expect_lint("try({ as(x, 'MyClass') })", try_msg, linter)
  expect_lint(
    "!inherits(try(as(x, 'dgCMatrix'), silent = TRUE), 'try-error')",
    list(try_msg, column_number = 11L, ranges = list(c(11L, 48L))),
    linter
  )
})

test_that("can_coerce_linter handles pipes", {
  linter <- can_coerce_linter()

  expect_lint("try(x |> as('MyClass'))", try_msg, linter)
  expect_lint("try(x %>% as('MyClass'))", try_msg, linter)
  expect_lint("try(x %>% as(., 'MyClass'))", try_msg, linter)
  expect_lint("try(x %!>% as('MyClass'))", try_msg, linter)
  expect_lint(
    "as(x, 'MyClass') |> try(silent = TRUE)",
    list(try_msg, column_number = 21L, ranges = list(c(21L, 38L))),
    linter
  )
  expect_lint("as(x, 'MyClass') %>% try(., silent = TRUE)", try_msg, linter)
  expect_lint("as(x, 'MyClass') %>% try(expr = ., silent = TRUE)", try_msg, linter)
  expect_lint("TRUE %>% try(as(x, 'MyClass'), .)", try_msg, linter)
  expect_lint("df %$% try(as(x, 'MyClass'))", try_msg, linter)
  expect_lint(
    "x |> as('MyClass') |> try()",
    list(try_msg, column_number = 23L, ranges = list(c(23L, 27L))),
    linter
  )
})

test_that("can_coerce_linter handles native pipe placeholders", {
  skip_unless_r(">= 4.2.0")
  linter <- can_coerce_linter()

  expect_no_lint("as(x, 'MyClass') |> try(foo(), silent = _)", linter)
  expect_lint("try(x |> as(Class = 'MyClass', object = _))", try_msg, linter)
  expect_lint("as(x, 'MyClass') |> try(expr = _, silent = TRUE)", try_msg, linter)
  expect_lint("TRUE |> try(as(x, 'MyClass'), silent = _)", try_msg, linter)
})

test_that("lints vectorize", {
  expect_lint(
    trim_some("{
      try(as(x, 'MyClass'))
      x |> as('dgCMatrix') |> try(silent = TRUE)
    }"),
    list(
      list(try_msg, line_number = 2L, column_number = 3L, ranges = list(c(3L, 23L))),
      list(try_msg, line_number = 3L, column_number = 27L, ranges = list(c(27L, 44L)))
    ),
    can_coerce_linter()
  )
})
