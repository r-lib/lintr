test_that("testthat_skip_linter skips allowed usages", {
  linter <- testthat_skip_linter()

  expect_no_lint("test_that('works', { skip_if(cond); expect_true(TRUE) })", linter)
  expect_no_lint("test_that('works', { skip_if_not(cond); expect_true(TRUE) })", linter)
  expect_no_lint("skip('unconditional skip')", linter)
  expect_no_lint("skip_if_not_installed('pkg')", linter)
  expect_no_lint("skip_if_not_installed('pkg', minimum_version = '1.0.0')", linter)
  expect_no_lint("skip_unless_r('>= 4.1.0')", linter)
  expect_no_lint("skip_on_os('windows')", linter)
  expect_no_lint("skip_on_cran()", linter)
  expect_no_lint("skip_on_ci()", linter)
  expect_no_lint("skip_on_covr()", linter)
  expect_no_lint("skip_on_bioc()", linter)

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
  expect_no_lint("skip_if(requireNamespace('pkg', quietly = TRUE) && packageVersion('pkg') < '2.0.0')", linter)
  expect_no_lint("skip_if_not(requireNamespace('pkg', quietly = TRUE) && packageVersion('pkg') < '2.0.0')", linter)
  expect_no_lint("skip_if(!requireNamespace('pkg', quietly = TRUE) || packageVersion('pkg') >= '2.0.0')", linter)

  # Non-version R.version.string / tcltk / no-version skip_if_not_installed() / lib.loc / nested fun / grepl pattern
  expect_no_lint("skip_if(grepl('Under development', R.version.string))", linter)
  expect_no_lint("skip_if(grepl(as.character(getRversion()), supported_versions))", linter)
  expect_no_lint('skip_if(R.version[[R"(os)"]] == "darwin")', linter)
  expect_no_lint("skip_if(foo(function() getRversion()) == '1')", linter)
  expect_no_lint(R"(skip_if(foo(\() getRversion()) == '1'))", linter)
  expect_no_lint("skip_if_not(requireNamespace('pkg', lib.loc = my_lib, quietly = TRUE))", linter)
  expect_no_lint("skip_if(packageVersion('pkg', lib.loc = my_lib) < '1.0.0')", linter)
  expect_no_lint("skip_if_not_installed('base')", linter)
  expect_no_lint("skip_if_not_installed('base', NULL)", linter)
  expect_no_lint("skip_if_not_installed('tcltk', '4.1.0')", linter)
  expect_no_lint("obj$skip_if_not_installed('base', '4.0.0')", linter)

  # Unsupported OSes, negated membership, non-sysname keys, or non-literal OS targets
  expect_no_lint("skip_if(Sys.info()[['sysname']] == 'FreeBSD')", linter)
  expect_no_lint("skip_if(Sys.info()[['sysname']] %in% c('Windows', 'FreeBSD'))", linter)
  expect_no_lint("skip_if(Sys.info()[['not_sysname']] == 'Darwin')", linter)
  expect_no_lint("skip_if(Sys.info()[['sysname']] != 'Darwin')", linter)
  expect_no_lint("skip_if_not(Sys.info()[['sysname']] == 'Linux')", linter)
  expect_no_lint("skip_if(Sys.info()[['sysname']] == target_os)", linter)

  # Wrong polarity, specific/ambiguous values, extra args (unset/names), compound conditions, or empty args
  expect_no_lint("skip_if(identical(Sys.getenv('NOT_CRAN'), 'true'))", linter)
  expect_no_lint("skip_if_not(nzchar(Sys.getenv('CI')))", linter)
  expect_no_lint("skip_if(Sys.getenv('CI') == '')", linter)
  expect_no_lint("skip_if(Sys.getenv('CI') == 'gitlab')", linter)
  expect_no_lint("skip_if(identical(Sys.getenv('CI'), 'gitlab'))", linter)
  expect_no_lint("skip_if(Sys.getenv('CI') != 'false')", linter)
  expect_no_lint("skip_if(Sys.getenv('CI') != '0')", linter)
  expect_no_lint("skip_if_not(Sys.getenv('CI') == 'false')", linter)
  expect_no_lint("skip_if(Sys.getenv('R_COVR') != 'false')", linter)
  expect_no_lint("skip_if(Sys.getenv('IS_BIOC_BUILD_MACHINE') != '0')", linter)
  expect_no_lint("skip_if(Sys.getenv('NOT_CRAN') == 'false')", linter)
  expect_no_lint("skip_if(Sys.getenv('CI') == Sys.getenv('FOO'))", linter)
  expect_no_lint("skip_if(identical(Sys.getenv('CI'), Sys.getenv('FOO')))", linter)
  expect_no_lint("skip_if(isTRUE(nzchar(Sys.getenv('CI')) && other))", linter)
  expect_no_lint("skip_if(Sys.getenv(unset = 'CI', x = 'MY_VAR') == 'true')", linter)
  expect_no_lint("skip_if(Sys.getenv(my_var, unset = Sys.getenv('CI')) == 'true')", linter)
  expect_no_lint("skip_if(Sys.getenv(unset = Sys.getenv('CI'), x = 'OTHER') == 'true')", linter)
  expect_no_lint("skip_if(nzchar(Sys.getenv(my_var, unset = Sys.getenv('CI'))))", linter)
  expect_no_lint("skip_if(Sys.getenv('NOT_CRAN', unset = 'true') != 'true')", linter)
  expect_no_lint("skip_if(nzchar(Sys.getenv('CI', 'default')))", linter)
  expect_no_lint("skip_if(as.logical(Sys.getenv('CI', 'TRUE')))", linter)
  expect_no_lint("skip_if(identical(Sys.getenv('CI', names = TRUE), 'true'))", linter)
  expect_no_lint("skip_if(Sys.getenv(, 'CI') == 'true')", linter)
  expect_no_lint("skip_if(Sys.getenv(x = , 'CI') == 'true')", linter)
  expect_no_lint("skip_if(Sys.getenv('OTHER_VAR') == 'true')", linter)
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
  r_ver_msg <- rex::rex("Use skip_unless_r() instead of checking the R version.")
  base_pkg_msg <- rex::rex("Use skip_unless_r() instead of skip_if_not_installed() on a base R package.")
  pkg_msg <- rex::rex("Use skip_if_not_installed() instead of checking package availability or version.")

  # Dedicated skip_unless_r() helper
  expect_lint("skip_if(getRversion() < '4.1.0')", r_ver_msg, linter)
  expect_lint("skip_if((getRversion() < '4.1.0'))", r_ver_msg, linter)
  expect_lint("skip_if_not(getRversion() >= '4.1.0')", r_ver_msg, linter)
  expect_lint("if (getRversion() < '4.1.0') skip('needs R 4.1')", r_ver_msg, linter)
  expect_lint("skip_if(compareVersion(as.character(getRversion()), '4.1.0') < 0)", r_ver_msg, linter)
  expect_lint(R"(skip_if(grepl('^3\\.', getRversion())))", r_ver_msg, linter)
  expect_lint(R"(skip_if(grepl(pattern = '^3\\.', getRversion())))", r_ver_msg, linter)
  expect_lint(R"(skip_if(grepl(x = getRversion(), pattern = '^3\\.')))", r_ver_msg, linter)
  expect_lint("skip_if(R.version[['major']] < '4')", r_ver_msg, linter)
  expect_lint("skip_if(R.version['major'] < '4')", r_ver_msg, linter)
  expect_lint('skip_if(R.version[[R"(major)"]] < "4")', r_ver_msg, linter)
  expect_lint("skip_if(packageVersion('base') < '4.1.0')", r_ver_msg, linter)
  expect_lint("skip_if_not_installed('base', '4.0.0')", base_pkg_msg, linter)
  expect_lint("skip_if_not_installed(minimum_version = '4.1.0', pkg = 'stats')", base_pkg_msg, linter)

  # Dedicated skip_if_not_installed() helper
  expect_lint("skip_if(!requireNamespace('pkg', quietly = TRUE))", pkg_msg, linter)
  expect_lint("skip_if_not(requireNamespace('pkg', quietly = TRUE))", pkg_msg, linter)
  expect_lint("if (!requireNamespace('pkg', quietly = TRUE)) skip('no pkg')", pkg_msg, linter)
  expect_lint("skip_if(packageVersion('pkg') < '1.2.0')", pkg_msg, linter)
  expect_lint("skip_if('1.2.0' > packageVersion('pkg'))", pkg_msg, linter)
  expect_lint("skip_if_not(packageVersion('pkg') >= '1.2.0')", pkg_msg, linter)
  expect_lint("skip_if_not('1.2.0' <= packageVersion('pkg'))", pkg_msg, linter)
  expect_lint(
    "skip_if_not(requireNamespace('pkg', quietly = TRUE) && packageVersion('pkg') >= '1.2.0')",
    pkg_msg,
    linter
  )
  expect_lint(
    "skip_if(!(requireNamespace('pkg', quietly = TRUE) && packageVersion('pkg') >= '1.2.0'))",
    pkg_msg,
    linter
  )
  expect_lint(
    "if (!(requireNamespace('pkg', quietly = TRUE) && packageVersion('pkg') >= '1.2.0')) skip('no')",
    pkg_msg,
    linter
  )
  expect_lint("skip_if(!requireNamespace('pkg', quietly = TRUE) || packageVersion('pkg') < '1.2.0')", pkg_msg, linter)
  expect_lint("skip_if(packageVersion('pkg') < '1.2.0' || !requireNamespace('pkg', quietly = TRUE))", pkg_msg, linter)
})

test_that("testthat_skip_linter recommends skip_on_os()", {
  linter <- testthat_skip_linter()
  os_msg <- rex::rex("Use skip_on_os() instead of checking the operating system.")

  expect_lint("skip_if(Sys.info()[['sysname']] == 'Darwin')", os_msg, linter)
  expect_lint("skip_if('Darwin' == Sys.info()[['sysname']])", os_msg, linter)
  expect_lint("skip_if_not(Sys.info()[['sysname']] != 'Linux')", os_msg, linter)
  expect_lint("skip_if(!(Sys.info()[['sysname']] != 'Linux'))", os_msg, linter)
  expect_lint("skip_if(tolower(Sys.info()['sysname']) %in% c('windows', 'darwin'))", os_msg, linter)
  expect_lint('skip_if(Sys.info()[[R"(sysname)"]] == R"(Darwin)")', os_msg, linter)
})

test_that("testthat_skip_linter recommends skip_on_{cran,ci,covr,bioc}()", {
  linter <- testthat_skip_linter()
  cran_msg <- rex::rex("Use skip_on_cran() instead of checking Sys.getenv('NOT_CRAN').")
  ci_msg <- rex::rex("Use skip_on_ci() instead of checking Sys.getenv('CI').")

  expect_lint("skip_if(!identical(Sys.getenv('NOT_CRAN'), 'true'))", cran_msg, linter)
  expect_lint("skip_if_not(identical(Sys.getenv('NOT_CRAN'), 'true'))", cran_msg, linter)
  expect_lint("skip_if(!(Sys.getenv('NOT_CRAN') == 'true'))", cran_msg, linter)
  expect_lint("skip_if(identical('', Sys.getenv('NOT_CRAN')))", cran_msg, linter)
  expect_lint("skip_if(Sys.getenv('NOT_CRAN') == '')", cran_msg, linter)
  expect_lint("skip_if(Sys.getenv('NOT_CRAN') != 'true')", cran_msg, linter)
  expect_lint("skip_if(isFALSE(as.logical(Sys.getenv('NOT_CRAN'))))", cran_msg, linter)
  expect_lint("skip_if(nzchar(Sys.getenv('CI')))", ci_msg, linter)
  expect_lint("skip_if(as.logical(Sys.getenv('CI')))", ci_msg, linter)
  expect_lint("skip_if(isTRUE(as.logical(Sys.getenv('CI'))))", ci_msg, linter)
  expect_lint("skip_if(Sys.getenv('CI') == '1')", ci_msg, linter)
  expect_lint("skip_if(toupper(Sys.getenv('CI')) == 'TRUE')", ci_msg, linter)
  expect_lint("skip_if('true' == tolower(Sys.getenv(x = 'CI')))", ci_msg, linter)
  expect_lint(
    "skip_if(Sys.getenv('R_COVR') == 'true')",
    rex::rex("Use skip_on_covr() instead of checking Sys.getenv('R_COVR')."),
    linter
  )
  expect_lint(
    'skip_if(Sys.getenv(R"(R_COVR)") == R"(true)")',
    rex::rex("Use skip_on_covr() instead of checking Sys.getenv('R_COVR')."),
    linter
  )
  expect_lint(
    "if (nzchar(Sys.getenv('IS_BIOC_BUILD_MACHINE'))) skip('on bioc')",
    rex::rex("Use skip_on_bioc() instead of checking Sys.getenv('IS_BIOC_BUILD_MACHINE')."),
    linter
  )
})

test_that("testthat_skip_linter handles .Platform$OS.type", { # nofuzz: dollar_at
  linter <- testthat_skip_linter()
  os_msg <- rex::rex("Use skip_on_os() instead of checking the operating system.")

  # Compound OS + CRT check, 'unix' (not supported by skip_on_os()), and negated membership
  expect_no_lint(
    "skip_if(.Platform$OS.type == 'windows' && !hasName(R.Version(), 'crt'))",
    linter
  )
  expect_no_lint("skip_if(.Platform$OS.type == 'unix')", linter)
  expect_no_lint("skip_if(.Platform$OS.type != 'windows')", linter)
  expect_no_lint("skip_if_not(.Platform$OS.type == 'windows')", linter)
  expect_no_lint("skip_if(obj$.Platform$OS.type == 'windows')", linter)

  expect_lint("skip_if(.Platform$OS.type == 'windows')", os_msg, linter)
  expect_lint("skip_if('windows' == .Platform$OS.type)", os_msg, linter)
  expect_lint("skip_if_not(.Platform$OS.type != 'windows')", os_msg, linter)
  expect_lint("if (.Platform$OS.type == 'windows') skip('not on windows')", os_msg, linter)
})

test_that("testthat_skip_linter handles R.version$major and R.Version()$minor", { # nofuzz: dollar_at
  linter <- testthat_skip_linter()
  r_ver_msg <- rex::rex("Use skip_unless_r() instead of checking the R version.")

  expect_no_lint("skip_if(R.version$os == 'linux-gnu')", linter)
  expect_no_lint("skip_if(R.version$status == 'Under development (unstable)')", linter)
  expect_no_lint("skip_if(R.Version()$crt == 'ucrt')", linter)
  expect_no_lint("skip_if(obj$R.version$major < '4')", linter)
  expect_no_lint("skip_if(foo(function() R.version$major) == '4')", linter)

  expect_lint("skip_if(as.numeric(R.version$major) < 4)", r_ver_msg, linter)
  expect_lint("skip_if_not(R.Version()$major >= '4')", r_ver_msg, linter)
  expect_lint("skip_if(R.Version()$minor < '1')", r_ver_msg, linter)
  expect_lint("skip_if(paste(R.version$major, R.version$minor, sep = '.') < '4.1')", r_ver_msg, linter)
})

test_that("lints vectorize", {
  expect_lint(
    trim_some("{
      if (cond) skip('a')
      skip_if(!ready)
      skip_if(getRversion() < '4.2.0')
      skip_if_not(requireNamespace('pkg', quietly = TRUE))
      skip_if_not_installed('base', '4.0.0')
      skip_if(Sys.info()[['sysname']] == 'Darwin')
      skip_if(nzchar(Sys.getenv('CI')))
    }"),
    list(
      list(rex::rex("Use skip_if()"), line_number = 2L, column_number = 3L, ranges = list(c(3L, 21L))),
      list(rex::rex("Use skip_if_not(x)"), line_number = 3L, column_number = 3L, ranges = list(c(3L, 17L))),
      list(rex::rex("Use skip_unless_r()"), line_number = 4L, column_number = 3L, ranges = list(c(3L, 34L))),
      list(rex::rex("Use skip_if_not_installed()"), line_number = 5L, column_number = 3L, ranges = list(c(3L, 54L))),
      list(rex::rex("Use skip_unless_r()"), line_number = 6L, column_number = 3L, ranges = list(c(3L, 40L))),
      list(rex::rex("Use skip_on_os()"), line_number = 7L, column_number = 3L, ranges = list(c(3L, 46L))),
      list(rex::rex("Use skip_on_ci()"), line_number = 8L, column_number = 3L, ranges = list(c(3L, 35L)))
    ),
    testthat_skip_linter()
  )
})
