test_that("testthat_skip_linter skips allowed usages", {
  linter <- testthat_skip_linter()

  expect_no_lint("test_that('works', { skip_if(cond); expect_true(TRUE) })", linter)
  expect_no_lint("test_that('works', { skip_if_not(cond); expect_true(TRUE) })", linter)
  expect_no_lint("skip('unconditional skip')", linter)
  expect_no_lint("skip_if_not_installed('pkg')", linter)
  expect_no_lint("skip_if_not_installed('pkg', minimum_version = '1.0.0')", linter)
  expect_no_lint("skip_unless_r('>= 4.1.0')", linter)

  # Double negation (e.g., rlang injection) is not a simple skip_if(!x)
  expect_no_lint("skip_if(!!x)", linter)
  expect_no_lint("skip_if_not(!!x)", linter)

  # Missing condition= or empty first positional argument should not jump to subsequent args
  expect_no_lint("skip_if(condition = , message = !x)", linter)
  expect_no_lint("skip_if(, !msg)", linter)

  # Early return inside helper functions or local() inside test_that() is fine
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
    trim_some(R"(
      test_that('lambda return is allowed', {
        res <- lapply(xs, \(x) {
          if (is.na(x)) return(0)
          x
        })
        expect_length(res, 2L)
      })
    )"),
    linter
  )
  expect_no_lint(
    trim_some("
      test_that('local return is allowed', {
        x <- local({ if (cond) return(1); 2 })
        expect_identical(x, 2)
      })
    "),
    linter
  )
  expect_no_lint(
    "test_that('multi-stmt brace with = assignment is allowed', { if (cond) { x = cleanup(); return() } })",
    linter
  )
  expect_no_lint("test_that('else-if return is allowed', { if (a) do_a() else if (b) return() })", linter)

  # Defining a helper inside if(), or else-if wrapping test_that()
  expect_no_lint("if (cond) { f <- function() test_that('x', expect_true(TRUE)) }", linter)
  expect_no_lint("if (cond) function() test_that('x', expect_true(TRUE))", linter)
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

  # Method calls accessed via $ are not testthat/base skip calls
  expect_no_lint("obj$skip_if(!x)", linter)
  expect_no_lint("if (cond) obj$skip('reason')", linter)
  expect_no_lint("if (cond) obj$test_that('x', expect_true(TRUE))", linter)
  expect_no_lint("test_that('x', { if (cond) obj$return(); expect_true(TRUE) })", linter)

  # Opposite polarity or unsupported comparators for skip_if_not_installed()
  expect_no_lint("skip_if(requireNamespace('pkg', quietly = TRUE))", linter)
  expect_no_lint("skip_if(packageVersion('pkg') >= '2.0.0')", linter)
  expect_no_lint("skip_if(packageVersion('pkg') <= '1.2.0')", linter)
  expect_no_lint("skip_if(packageVersion('pkg') == '1.2.0')", linter)
  expect_no_lint("skip_if_not(packageVersion('pkg') > '1.2.0')", linter)
  expect_no_lint("skip_if(packageVersion('a') < packageVersion('b'))", linter)
  expect_no_lint("skip_if_not(requireNamespace('pkgA', quietly = TRUE) && packageVersion('pkgB') >= '1.2.0')", linter)
  expect_no_lint("skip_if(requireNamespace('pkg', quietly = TRUE) && packageVersion('pkg') < '2.0.0')", linter)
  expect_no_lint("skip_if_not(requireNamespace('pkg', quietly = TRUE) && packageVersion('pkg') < '2.0.0')", linter)
  expect_no_lint("skip_if(!requireNamespace('pkg', quietly = TRUE) || packageVersion('pkg') >= '2.0.0')", linter)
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
      rex::rex("Use skip_if() or skip_if_not() instead of wrapping test_that() in an if () block."),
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
      rex::rex("Use skip_if() or skip_if_not() instead of wrapping test_that() in an if () block."),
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

  # Nested helper scope boundaries and trailing semicolons inside single-statement braces
  expect_lint(
    "if (a) { f <- function() { if (b) test_that('x', expect_true(TRUE)) } }",
    rex::rex("Use skip_if() or skip_if_not() instead of wrapping test_that() in an if () block."),
    linter
  )
  expect_lint(
    "test_that('outer', { f <- function() { test_that('inner', { if (cond) return() }) } })",
    rex::rex("Use skip_if() or skip_if_not() instead of returning early with if (...) return() inside test_that()."),
    linter
  )
  expect_lint(
    "test_that('a', { if (cond) { return(); }; expect_true(TRUE) })",
    rex::rex("Use skip_if() or skip_if_not() instead of returning early with if (...) return() inside test_that()."),
    linter
  )
})

test_that("testthat_skip_linter blocks if (...) skip(...) and negated skip_if(!x) / skip_if_not(!x)", {
  linter <- testthat_skip_linter()

  expect_lint("if (is_broken) skip('broken')", rex::rex("Use skip_if() instead of if (...) skip()."), linter)
  expect_lint("if (is_broken) { skip('broken'); }", rex::rex("Use skip_if() instead of if (...) skip()."), linter)
  expect_lint(
    "if (!is_ready) { skip('not ready') }",
    rex::rex("Use skip_if_not() instead of if (!...) skip()."),
    linter
  )
  # Positive requireNamespace() in if (...) skip() keeps generic skip_if() advice
  expect_lint(
    "if (requireNamespace('pkg', quietly = TRUE)) skip('has pkg')",
    rex::rex("Use skip_if() instead of if (...) skip()."),
    linter
  )
  expect_lint("skip_if(!is_ready)", rex::rex("Use skip_if_not(x) instead of skip_if(!x)."), linter)
  expect_lint(
    "skip_if_not(!is_broken, message = 'broken')",
    rex::rex("Use skip_if(x) instead of skip_if_not(!x)."),
    linter
  )
  expect_lint("skip_if(condition = !is_ready)", rex::rex("Use skip_if_not(x) instead of skip_if(!x)."), linter)
})

test_that("testthat_skip_linter recommends skip_unless_r() and skip_if_not_installed()", {
  linter <- testthat_skip_linter()

  # Dedicated skip_unless_r() helper
  expect_lint(
    "skip_if(getRversion() < '4.1.0')",
    rex::rex("Use skip_unless_r() instead of comparing getRversion() in skip_if()."),
    linter
  )
  expect_lint(
    "skip_if_not(getRversion() >= '4.1.0')",
    rex::rex("Use skip_unless_r() instead of comparing getRversion() in skip_if_not()."),
    linter
  )
  expect_lint(
    "if (getRversion() < '4.1.0') skip('needs R 4.1')",
    rex::rex("Use skip_unless_r() instead of comparing getRversion() in if (...) skip()."),
    linter
  )

  # Dedicated skip_if_not_installed() helper
  expect_lint(
    "skip_if(!requireNamespace('pkg', quietly = TRUE))",
    rex::rex("Use skip_if_not_installed() instead of checking requireNamespace() in skip_if()."),
    linter
  )
  expect_lint(
    "skip_if_not(requireNamespace('pkg', quietly = TRUE))",
    rex::rex("Use skip_if_not_installed() instead of checking requireNamespace() in skip_if_not()."),
    linter
  )
  expect_lint(
    "if (!requireNamespace('pkg', quietly = TRUE)) skip('no pkg')",
    rex::rex("Use skip_if_not_installed() instead of checking requireNamespace() in if (...) skip()."),
    linter
  )
  expect_lint(
    "skip_if(packageVersion('pkg') < '1.2.0')",
    rex::rex("Use skip_if_not_installed() instead of checking packageVersion() in skip_if()."),
    linter
  )
  expect_lint(
    "skip_if('1.2.0' > packageVersion('pkg'))",
    rex::rex("Use skip_if_not_installed() instead of checking packageVersion() in skip_if()."),
    linter
  )
  expect_lint(
    "skip_if_not(packageVersion('pkg') >= '1.2.0')",
    rex::rex("Use skip_if_not_installed() instead of checking packageVersion() in skip_if_not()."),
    linter
  )
  expect_lint(
    "skip_if_not('1.2.0' <= packageVersion('pkg'))",
    rex::rex("Use skip_if_not_installed() instead of checking packageVersion() in skip_if_not()."),
    linter
  )
  expect_lint(
    "skip_if_not(requireNamespace('pkg', quietly = TRUE) && packageVersion('pkg') >= '1.2.0')",
    rex::rex("Use skip_if_not_installed() instead of checking requireNamespace() in skip_if_not()."),
    linter
  )
  expect_lint(
    "skip_if(!requireNamespace('pkg', quietly = TRUE) || packageVersion('pkg') < '1.2.0')",
    rex::rex("Use skip_if_not_installed() instead of checking requireNamespace() in skip_if()."),
    linter
  )
  expect_lint(
    "skip_if(packageVersion('pkg') < '1.2.0' || !requireNamespace('pkg', quietly = TRUE))",
    rex::rex("Use skip_if_not_installed() instead of checking requireNamespace() in skip_if()."),
    linter
  )
})

test_that("lints vectorize", {
  expect_lint(
    trim_some("{
      if (cond) skip('a')
      skip_if(!ready)
      skip_if(getRversion() < '4.2.0')
    }"),
    list(
      list(rex::rex("Use skip_if()"), line_number = 2L, column_number = 3L, ranges = list(c(3L, 21L))),
      list(rex::rex("Use skip_if_not(x)"), line_number = 3L, column_number = 3L, ranges = list(c(3L, 17L))),
      list(rex::rex("Use skip_unless_r()"), line_number = 4L, column_number = 3L, ranges = list(c(3L, 34L)))
    ),
    testthat_skip_linter()
  )
})
