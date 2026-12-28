test_that("testthat_skip_linter skips allowed usages", {
  linter <- testthat_skip_linter()

  expect_no_lint("test_that('works', { skip_if(cond); expect_true(TRUE) })", linter)
  expect_no_lint("test_that('works', { skip_if_not(cond); expect_true(TRUE) })", linter)
  expect_no_lint("skip('unconditional skip')", linter)

  # Double negation (e.g., rlang injection) is not a simple skip_if(!x)
  expect_no_lint("skip_if(!!x)", linter)
  expect_no_lint("skip_if_not(!!x)", linter)

  # Missing condition= argument should not jump to subsequent kwargs
  expect_no_lint("skip_if(condition = , message = !x)", linter)

  # Early return inside helper functions, local(), or quoted code inside test_that() is fine
  expect_no_lint(
    trim_some("
      test_that('helper return is allowed', {
        helper <- function(x) {
          if (is.null(x)) return(NULL)
          x + 1
        }
        expect_identical(helper(1), 2)
      })
    "),
    linter
  )
  expect_no_lint(
    trim_some("
      test_that('lambda return is allowed', {
        res <- lapply(xs, \\(x) {
          if (is.na(x)) return(0)
          x
        })
        expect_length(res, 2L)
      })
    "),
    linter
  )
  expect_no_lint(
    trim_some("
      test_that('local and quote returns are allowed', {
        x <- local({ if (cond) return(1); 2 })
        q <- quote({ if (cond) return() })
        expect_identical(x, 2)
      })
    "),
    linter
  )
  expect_no_lint(
    trim_some("
      test_that('multi-stmt brace with = assignment and else-if return are allowed', {
        if (cond) { x = cleanup(); return() }
        if (a) do_a() else if (b) return()
        expect_true(TRUE)
      })
    "),
    linter
  )

  # Defining a helper or quoting test_that() inside if(), or else-if wrapping test_that()
  expect_no_lint("if (cond) { f <- function() test_that('x', expect_true(TRUE)) }", linter)
  expect_no_lint("if (cond) quote(test_that('x', expect_true(TRUE)))", linter)
  expect_no_lint("if (a) do_a() else if (b) test_that('x', expect_true(TRUE))", linter)

  # Multi-statement blocks (including `=`), else/else-if branches, and braced conditions
  expect_no_lint(
    trim_some("
      if (cond) {
        cleanup()
        skip('reason')
      }
    "),
    linter
  )
  expect_no_lint("if (cond) { x = cleanup(); skip('reason') }", linter)
  expect_no_lint("if (cond) skip('a') else do_something()", linter)
  expect_no_lint("if (a) do_a() else if (b) skip('a')", linter)
  expect_no_lint("if ({ skip('a') }) { foo() }", linter)

  # Method calls and non-testthat / non-base namespaces
  expect_no_lint("obj$skip_if(!x)", linter)
  expect_no_lint("otherpkg::skip_if(!x)", linter)
  expect_no_lint("if (cond) obj$skip('reason')", linter)
  expect_no_lint("if (cond) otherpkg::test_that('x', expect_true(TRUE))", linter)
  expect_no_lint("test_that('x', { if (cond) obj$return(); expect_true(TRUE) })", linter)
})

test_that("testthat_skip_linter blocks wrapping test_that() in if () and early return() in test_that()", {
  linter <- testthat_skip_linter()

  expect_lint(
    trim_some("
      if (requireNamespace('pkg', quietly = TRUE)) {
        test_that('my test', {
          expect_true(TRUE)
        })
      }
    "),
    list(
      rex::rex("Use skip_if() or skip_if_not() inside test_that() instead of wrapping test_that() in an if () block."),
      line_number = 1L,
      column_number = 1L,
      ranges = list(c(1L, 46L))
    ),
    linter
  )

  # Multiple test_that() inside one if () should produce a single lint
  expect_lint(
    trim_some("
      if (cond) {
        test_that('first', expect_true(TRUE))
        test_that('second', expect_true(TRUE))
      }
    "),
    list(
      rex::rex("Use skip_if() or skip_if_not() inside test_that() instead of wrapping test_that() in an if () block."),
      line_number = 1L,
      column_number = 1L
    ),
    linter
  )

  expect_lint(
    trim_some("
      test_that('my test', {
        if (!has_feature()) return()
        expect_true(TRUE)
      })
    "),
    list(
      rex::rex("Use skip_if() or skip_if_not() instead of returning early with if (...) return() inside test_that()."),
      line_number = 2L,
      column_number = 3L,
      ranges = list(c(3L, 30L))
    ),
    linter
  )

  expect_lint(
    trim_some("
      test_that('my test', {
        if (!has_feature()) {
          return()
        }
        expect_true(TRUE)
      })
    "),
    list(
      rex::rex("Use skip_if() or skip_if_not() instead of returning early with if (...) return() inside test_that()."),
      line_number = 2L,
      column_number = 3L
    ),
    linter
  )
})

test_that("testthat_skip_linter blocks if (...) skip(...) and negated skip_if(!x) / skip_if_not(!x)", {
  linter <- testthat_skip_linter()

  expect_lint("if (is_broken) skip('broken')", rex::rex("Use skip_if() instead of if (...) skip()."), linter)
  expect_lint(
    "if (!is_ready) { skip('not ready') }",
    rex::rex("Use skip_if_not() instead of if (!...) skip()."),
    linter
  )
  expect_lint("skip_if(!is_ready)", rex::rex("Use skip_if_not(x) instead of skip_if(!x)."), linter)
  expect_lint(
    "skip_if_not(!is_broken, message = 'broken')",
    rex::rex("Use skip_if(x) instead of skip_if_not(!x)."),
    linter
  )
  expect_lint("skip_if(condition = !is_ready)", rex::rex("Use skip_if_not(x) instead of skip_if(!x)."), linter)
  expect_lint("`skip_if`(!is_ready)", rex::rex("Use skip_if_not(x) instead of skip_if(!x)."), linter)
})

test_that("lints vectorize", {
  expect_lint(
    trim_some("{
      if (cond) skip('a')
      skip_if(!ready)
      skip_if_not(!broken)
    }"),
    list(
      list(rex::rex("Use skip_if()"), line_number = 2L, column_number = 3L, ranges = list(c(3L, 21L))),
      list(rex::rex("Use skip_if_not(x)"), line_number = 3L, column_number = 3L, ranges = list(c(3L, 17L))),
      list(rex::rex("Use skip_if(x)"), line_number = 4L, column_number = 3L, ranges = list(c(3L, 22L)))
    ),
    testthat_skip_linter()
  )
})
