test_that("T_and_F_symbol_linter skips allowed usages", {
  linter <- T_and_F_symbol_linter()

  expect_no_lint("FALSE", linter)
  expect_no_lint("TRUE", linter)
  expect_no_lint('x <- "TRUE a vs FALSE b"', linter)
  expect_no_lint("y ~ T + F", linter)
  expect_no_lint("y ~ x + I(T^2)", linter)
  expect_no_lint("y ~ foo(T, F)", linter)
  expect_no_lint("T[1]", linter)
  expect_no_lint("T[[1]]", linter)

  # plotmath symbols inside quote(), bquote(), expression() (#3159)
  expect_no_lint('quote(italic(F) == "2.35")', linter)
  expect_no_lint("plot(1, main = expression(italic(T)))", linter)
  expect_no_lint("bquote(bold(F) == .(val))", linter)
  expect_no_lint("base::quote(italic(F))", linter)
  expect_no_lint("expression(x^{italic(T)})", linter)
  expect_no_lint("bquote(expr = bold(F))", linter)
  expect_no_lint("bquote(where = e, bold(F))", linter)
  expect_no_lint("bquote(splice = TRUE, bold(F))", linter)
})

test_that("T_and_F_symbol_linter respects code and evaluation boundaries inside quoted calls", {
  linter <- T_and_F_symbol_linter()
  msg_true <- "Use TRUE instead of the symbol T."
  msg_false <- "Use FALSE instead of the symbol F."

  # bquote() unquoting .() and ..() are evaluated at runtime
  expect_lint("bquote(.(T))", msg_true, linter)
  expect_lint("bquote(bold(x) == .(f(T)))", msg_true, linter)
  expect_lint("bquote(c(..(c(T, F))), splice = TRUE)", list(msg_true, msg_false), linter)

  # bquote() non-expr arguments (where, splice) are evaluated at runtime
  expect_lint("bquote(bold(x), get_env(T))", msg_true, linter)
  expect_lint("bquote(bold(x), where = get_env(T))", msg_true, linter)
  expect_lint("bquote(expr = bold(x), get_env(T))", msg_true, linter)
  expect_lint("bquote(bold(x), parent.frame(), isTRUE(T))", msg_true, linter)

  # code/scope boundaries inside quote()/expression() must not be exempted
  expect_lint("quote({ x <- c(T, F) })", list(msg_true, msg_false), linter)
  expect_lint("quote({ x <- 1; italic(F) })", msg_false, linter)
  expect_lint("quote(function(x) c(T, F))", list(msg_true, msg_false), linter)
  expect_lint("quote(x$f(T))", msg_true, linter)
  expect_lint("quote(x$f(g(T)))", msg_true, linter)
  expect_lint("quote(italic(T) <- 1)", msg_true, linter)
  expect_lint("expression(quote(T))", msg_true, linter)
})

test_that("T_and_F_symbol_linter blocks disallowed usages", {
  linter <- T_and_F_symbol_linter()
  msg_true <- "Use TRUE instead of the symbol T."
  msg_false <- "Use FALSE instead of the symbol F."
  msg_variable_true <- "Don't use T as a variable name, as it can break code relying on T being TRUE."
  msg_variable_false <- "Don't use F as a variable name, as it can break code relying on F being FALSE."

  expect_lint("T", list(message = msg_true, line_number = 1L, column_number = 2L), linter)
  expect_lint("F", list(message = msg_false, line_number = 1L, column_number = 2L), linter)
  expect_lint("T = 42", list(message = msg_variable_true, line_number = 1L, column_number = 2L), linter)
  expect_lint("F = 42", list(message = msg_variable_false, line_number = 1L, column_number = 2L), linter)
  expect_lint(
    "for (i in 1:10) {x <- c(T, TRUE, F, FALSE)}",
    list(
      list(message = msg_true, line_number = 1L, column_number = 26L),
      list(message = msg_false, line_number = 1L, column_number = 35L)
    ),
    linter
  )

  expect_lint("DF$bool <- T", msg_true, linter)
  expect_lint("S4@bool <- T", msg_true, linter)
  expect_lint("sum(x, na.rm = T)", msg_true, linter)
  expect_lint("x[T]", msg_true, linter)
  expect_lint("x[, cols, drop = T]", msg_true, linter)
  expect_lint("y ~ foo(x, arg = T)", msg_true, linter)
  expect_lint("quote(T)", msg_true, linter)
  expect_lint("expression(sum(x, na.rm = T))", msg_true, linter)
  expect_lint(
    trim_some("
      y ~ foo(x, arg = #comment
      T)
    "),
    msg_true,
    linter
  )

  # Regression test for #657
  expect_lint(
    trim_some('
      x <- list(
        T = 42L,
        F = 21L
      )

      x$F <- 42L
      y@T <- 84L

      T <- "foo"
      F = "foo2"
      "foo3" -> T
    '),
    list(
      list(message = msg_variable_true, line_number = 9L),
      list(message = msg_variable_false, line_number = 10L),
      list(message = msg_variable_true, line_number = 11L)
    ),
    linter
  )
})
