test_that("floating point comparisons are linted", {
  linter <- float_comparison_linter()
  lint_msg <- "Avoid equality comparisons with non-integer numerics"

  expect_lint("x == 3.0", lint_msg, linters = linter)
  expect_lint("3.0 == x", lint_msg, linters = linter)
  expect_lint("y == 1/10", lint_msg, linters = linter)
  expect_lint("y == -1/10", lint_msg, linters = linter)
  expect_lint("y == 1e-3", lint_msg, linters = linter)
  expect_lint("x == 3", lint_msg, linters = linter)
  expect_lint("x == c(1, y, Z)", lint_msg, linters = linter)
  expect_lint("c(1, y, Z) == x", lint_msg, linters = linter)
  expect_lint("x %in% c(1, y, Z)", lint_msg, linters = linter)
  expect_lint("c(1, y, Z) %in% x", lint_msg, linters = linter)
  expect_lint("match(x, c(1, y, Z))", lint_msg, linters = linter)
  expect_lint("match(c(1, y, Z), x)", lint_msg, linters = linter)
})

test_that("integer comparisons are not linted", {
  linter <- float_comparison_linter()

  expect_no_lint("x == 3L", linters = linter)
  expect_no_lint("x == -3L", linters = linter)
  expect_no_lint("x == 1e3L", linters = linter)
  expect_no_lint("x == 10%/%2", linters = linter)
  expect_no_lint("x == c(1L, y, Z)", linters = linter)
  expect_no_lint("c(1L, y, Z) == x", linters = linter)
  expect_no_lint("x %in% c(1L, y, Z)", linters = linter)
  expect_no_lint("c(1L, y, Z) %in% x", linters = linter)
  expect_no_lint("match(x, c(1L, y, Z))", linters = linter)
  expect_no_lint("match(c(1L, y, Z), x)", linters = linter)
  expect_no_lint("x == Inf", linters = linter)
  expect_no_lint("x == -Inf", linters = linter)
  expect_no_lint("x == NaN", linters = linter)
  expect_no_lint("x == TRUE", linters = linter)
  expect_no_lint("x == FALSE", linters = linter)
  expect_no_lint("match(TRUE, x)", linters = linter)
})

test_that("match checks only the values being compared", {
  linter <- float_comparison_linter()
  expect_no_lint("match(x, y, nomatch = 0)", linter)
  expect_no_lint("match(x, y, 0)", linter)
  expect_no_lint("match(nomatch = 0, table = y, x = x)", linter)
  expect_no_lint("match(table = y, x, 0)", linter)
  expect_no_lint("x |> match(y, 0)", linter)
  expect_no_lint("x %>% match(y, 0)", linter)
  expect_lint("x %>% match(., c(0.1), 0)", "tolerance-based lookup", linter)
  expect_lint("x |> match(c(0.1, 0.2), 0)", "tolerance-based lookup", linter)
  expect_lint("match(nomatch = 0, x, c(0.1))", "tolerance-based lookup", linter)
  expect_lint('base::match("table" = 0.1, x = y)', "tolerance-based lookup", linter)
  expect_lint("match(tab = y, 0.1, 0)", "tolerance-based lookup", linter)
  expect_lint("x %in% c(0.1, 0.2)", "tolerance-based lookup", linter)
  expect_lint("x == 0.3", rex::rex("abs(x - y) < eps"), linter)
})

test_that("integer literals can be ignored when configured", {
  linter <- float_comparison_linter(lint_implicit_integer = FALSE)
  lint_msg <- "Avoid equality comparisons with non-integer numerics"

  expect_no_lint("x == 3", linters = linter)
  expect_no_lint("x == c(1, y, Z)", linters = linter)
  expect_lint("x == 3.0", lint_msg, linters = linter)
  expect_lint("x == 1e-3", lint_msg, linters = linter)
  expect_lint("x == 1 / 10", lint_msg, linters = linter)
})

test_that("lint metadata points to the comparison expression", {
  linter <- float_comparison_linter()
  lint_msg <- "Avoid equality comparisons with non-integer numerics"

  expect_lint(
    "x == 3",
    list(lint_msg, line_number = 1L, column_number = 3L),
    linters = linter
  )
  expect_lint(
    "3 == x",
    list(lint_msg, line_number = 1L, column_number = 3L),
    linters = linter
  )
  expect_lint(
    "x == 1/10",
    list(lint_msg, line_number = 1L, column_number = 3L),
    linters = linter
  )
  expect_lint(
    "1/10 == x",
    list(lint_msg, line_number = 1L, column_number = 6L),
    linters = linter
  )
  expect_lint(
    "x %in% c(1, y, Z)",
    list(lint_msg, line_number = 1L, column_number = 3L),
    linters = linter
  )
  expect_lint(
    "match(x, c(1, y, Z))",
    list(lint_msg, line_number = 1L, column_number = 1L),
    linters = linter
  )
})
