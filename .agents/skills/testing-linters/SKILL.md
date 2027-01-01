---
name: testing-linters
description: >-
  Guidelines and conventions for writing unit tests for linters in the
  r-lib/lintr package using `testthat`. Use whenever creating or modifying test
  files under `tests/testthat/test-*.R`. Don't use for implementing linter R
  logic (see `developing-linters`) or writing XPath queries (see `xpath-style`).
---

# Testing Linters in `r-lib/lintr`

## 1. Writing `expect_lint()` & `expect_no_lint()` Assertions

- **One scenario per `expect_no_lint()`**: Do not combine unrelated expressions
  into one multi-line `expect_no_lint()` block.
- **Multi-line code & quotes**:
  - Always use `trim_some()` for multi-line snippets (never inline `\n`).
  - Use raw strings (`R"(...)"` / `R'{...}'`) only when backslashes genuinely
    need escaping (`\(x)`, `\\.`, `\1`); do not wrap clean strings.
  - Use outer single quotes `trim_some('...')` when the inner code contains `"`
    and no `'`.
- **File assertions**: Explicitly name `file =`, `checks =`, and `linters =`
  when testing file paths (positional path strings are linted as code).
- **Message patterns & `# nolint next:`**:
  - Skip `rex::rex()` around plain strings without regex metacharacters.
  - Pass the message pattern positionally as element 1 of check lists (never
    named `message =`); include `line_number` on multi-line snippets.
  - Trim boilerplate trailing message text in test assertions rather than
    suppressing `line_length_linter` (when suppression is unavoidable, use
    `# nolint next:` with inline `rex::rex(...)`, never trailing `# nolint:`).
  - Deduplicate repeated `lint_msg` helpers once at the top of the test file.
- **Selective lint metadata**: Do not over-encode `line_number`,
  `column_number`, and `ranges` on every test. Restrict metadata assertions to
  a few representative/crucial cases per file (e.g., nested expressions where
  highlighting span matters and `test_that("lints vectorize", ...)`) and omit
  `line_number = 1L` on single-line inputs (both inline `text` and 1-line `file =` fixtures).
- **Pipes, setters, bindings & comments**:
  - Prefer native `|>` over `%>%` unless testing `%>%`-specific logic.
  - Pair getter (`foo()`) and setter (`foo<-`) assertions side-by-side per
    variant; use backticked names ``c(`time<-` = ...)``.
  - Assert line-specific dynamic substitutions in `test_that("lints vectorize", ...)`,
    and include newly added syntax variants there.
  - Avoid reassigning the variable `linter` inside one `test_that()` block; use
    authentic domain inputs (e.g., real S4 class names in `as()`).
  - Group sequential assertions under high-level comments; explain non-obvious
    `expect_no_lint()` cases briefly.

## 2. Fuzzing (`# nofuzz`), Literate Scope, Public API & `# nocov`

- **Isolate `# nofuzz` tests**: Group precedence-sensitive tests or multi-file
  package/tempdir tests into a dedicated `test_that("...", { # nofuzz ... })`
  (or `# nofuzz: <fuzzer>`) block. Any `file =` test relying on parent-directory
  discovery (`DESCRIPTION`, `NAMESPACE`, `.lintr`) **must** be `# nofuzz`
  because `.dev/maybe_fuzz_content.R` copies files into a standalone `tempdir()`.
- **Trust the fuzzer**: Do not duplicate tests for interchangeable syntax
  (`\()` vs `function()`, `<-` vs `=`) unless custom code handles them
  differently.
- **Literate format tests**: Put `.Rmd`/`.qmd` extraction and `NA_character_`
  masking tests in `tests/testthat/test-knitr_formats.R` (see
  [`literate-r-formats`](../literate-r-formats/SKILL.md)), not individual linter
  files, unless the linter has custom format-specific logic.
- **Public API only**: Never call unexported `{lintr}` functions in tests,
  including inside `skip_if*()` guards. Pass `parse_settings = TRUE` when
  testing `read_settings()`/`find_package()` via `expect_lint()`/`expect_no_lint()`.
  Build real inputs with `get_source_expressions()` and `write.dcf()`, never
  mock lists.
- **`# nocov` discipline**: Delete dead branches/params rather than marking
  `# nocov`; raise `cli_abort_internal()` for impossible AST states; only add
  `# nocov` after proving unreachability through public entry points.

## 3. Empirical Coverage & Regression Verification

- **Modular, realistic coverage**: Organize into focused `test_that()` blocks
  covering realistic flags, pipelines, positional/named/reordered args,
  namespace-prefixed calls, inline comments, exclusions, and `lints vectorize`.
- **Adversarial multi-hop XPath tests**: For any `ancestor::`, `descendant::`,
  `.//`, or `following::` query, test that it does not cross `{ ... }`,
  `local({ ... })`, `\(x) ...`, or excluded calls, while still matching inside
  `(...)` or call wrappers.
- **Option toggles, R versions & shared helpers**:
  - When toggling an option off (`check_file_listing = FALSE`), assert that
    other targets of the linter still work as intended.
  - Guard R-version-specific syntax/behavior with `skip_if_not_r_version("<x.y.z>")`.
  - When changing a shared XPath/helper (e.g., `has_word_boundary()`), add
    regression tests for every consuming linter (e.g., `string_boundary_linter()`
    alongside `fixed_regex_linter()`).
- **Failing regression tests & empirical proof**: Every reported bug or review
  defect needs a concrete failing regression test. Never invent theoretical
  syntax symmetries; verify upstream `knitr`/`quarto`/`testthat` behavior live.

## 4. Package/File Fixtures & Windows Path Normalization

- **Single-file tempfiles**: Create and populate in one step with one line per
  element:
  ```r
  tmp <- withr::local_tempfile(fileext = ".Rmd", lines = c(
    "---",
    "some_option: true",
    "---",
    "Some text!"
  ))
  expect_no_lint(file = tmp, linters = assignment_linter())
  ```
- **Package `DESCRIPTION` files**: Always construct via base `write.dcf()`,
  never string concatenation:
  ```r
  write.dcf(
    list(Package = "testpkg", Version = "1.0.0"),
    file.path(pkg_dir, "DESCRIPTION")
  )
  ```
- **`writeLines()` input**: Pass a character vector (one element per line),
  never a single `\n`-delimited string:
  ```r
  writeLines(
    c("importFrom(stats, median)", "importFrom(utils, head)"),
    file.path(pkg_dir, "NAMESPACE")
  )
  ```
- **Dedicated `# nofuzz` block for package fixtures**:
  ```r
  test_that("namespace_linter detects functions already imported in NAMESPACE", { # nofuzz
    pkg_dir <- withr::local_tempdir("testpkg")
    ...
  })
  ```
- **Windows path/cache normalization**: Pass file paths through
  `normalize_path(file)` before computing SHA1 cache hashes or comparing
  filesystem paths so Windows `\` separators and 8.3 short names (`~1.TMP`) do
  not fail on Windows CI.
