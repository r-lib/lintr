---
name: developing-linters
description: >-
  Guidelines and best practices for creating, extending, and refactoring linters
  in the r-lib/lintr package. Use ONLY when implementing or modifying linter
  functions (`R/*_linter.R`), their internal linter helpers, or linter roxygen
  `@examples`. Don't use for general non-linter `R/` utility refactors, XPath
  query composition details (see `xpath-style`), unit test structure (see
  `testing-linters`), or literate document extraction (see
  `literate-r-formats`).
---

# Developing Linters in `r-lib/lintr`

Follow repository-wide rules in [`.agents/AGENTS.md`](../../AGENTS.md) alongside
these linter-specific guidelines:

## 1. API Design, Defaults & Scope

- **Avoid gratuitous configuration knobs**: Do not add boolean sub-check toggles
  (like `check_imports = TRUE`) unless users have a clear need to opt out
  independently. Keep existing signatures stable and use `lintr_deprecated()`
  (`R/deprecated.R`) for deprecations.
- **Bleeding-edge upstream R toggles (`TODO(R>=x.y.z)`)**: When recommending
  syntax/arguments from a recent or upcoming R release (e.g., `fixed = TRUE` in
  `list.files()` in R 4.6.0), provide an opt-out parameter annotated right above
  the function signature:
  `# TODO(R>=4.6.0): Deprecate check_file_listing once R 4.6.0 is the minimum supported version.`
- **Unconditional zero-lint fallbacks**: Run checks unconditionally when
  inapplicable inputs produce zero lints without extra flags (e.g.,
  `namespace_imports(NULL)` returns `empty_namespace_data()`).
- **Incremental scope, separation of concerns & release cadence**:
  - Split large multi-rule linters into incremental stacked PRs, and prefer
    declarative XPath + direct `xml_nodes_to_lints()` over R-level loop
    scaffolding.
  - Respect linter boundaries (do not duplicate `nzchar_linter()`,
    `undesirable_function_linter()`, or `whitespace_linter()` inside another
    linter) and EAFP patterns (`tryCatch()` runtime recovery vs. `try()`).
  - Keep minor releases free of breaking changes; defer umbrella consolidations
    (such as `numeric_literal_linter()`) to major releases. `default_linters`
    aligns weakly with the Tidyverse style guide: rules outside the guide
    default to off, while exclusion comments remain linted.

## 2. Helper Design, Lazy Messages & Performance

- **Scope single-linter helpers inside the factory**: Keep helpers used by one
  linter inside `foo_linter <- function() { ... }` (see
  [`.agents/AGENTS.md`](../../AGENTS.md) for the `cyclocomp_linter()`
  `gaborcsardi/cyclocomp#30` annotation). Encapsulate non-trivial logic (such as
  message formatting or metadata assembly) in helpers even if called once;
  rename helpers and variables when scope broadens.
- **Minimalist return types & lazy `lint_message`**: Message-formatting helpers
  should return a plain `character()` vector (use an internal `data.frame` only
  as private working state). Because `xml_nodes_to_lints()` evaluates
  `lint_message` lazily (only when `length(xml) > 0L`) and accepts a function
  taking `xml`, pass a concise expression or factory-scoped helper directly
  (`xml_nodes_to_lints(seq_expr, source_expression, get_seq_lint_message, type = "warning")`)
  instead of computing messages eagerly or nesting large `{ ... }` blocks.
- **Early returns on expensive domain work (not routine empty nodesets)**:
  Push type/precondition guards inside helpers (lazy `lint_message` functions do
  not need a `length(xml) == 0L` guard). Use early returns before expensive
  domain work (`nrow(ns_imports) == 0L`, `glue()`/regex in helpers), but do
  **not** add repetitive per-linter `if (length(calls) == 0L) return(list())`
  guards when `xml_find_all_()` and lazy `lint_message` already handle empty
  nodesets, and do not trade readability for minor micro-optimizations.
- **Hoist `glue()` out of `Linter()` callbacks and per-expression helpers**:
  Precompute static XPaths in the linter factory; running `glue()` per
  expression causes major slowdowns (#3240, #3250).
- **Fix shared helpers independently**: When a linter hits a bug in a shared
  helper (`xml2lang()`, #3257/#3258) or upstream package (`{xml2}`), fix it
  independently rather than working around it with `tryCatch()` or bespoke code.
- **Small idioms & defensive-bloat limits**:
  - Use sequential early-return `identical()` guards over `identical(list(...), list(...))`.
  - Inline conditional vector items in `c()` (`c("strsplit", if (flag) c("dir", "list.files"))`).
  - Make call-name exclusions namespace-aware (`!grepl("(^|::)n\\(\\)", calls)`).
  - Use numbered `sprintf()` specifiers (`%1$s`, `%2$s`) when repeating variables.
  - Skip 0-line file guards (`length(file_lines) == 0L`), redundant `trimws()`
    on XML text, and wrappers around `NULL`-safe helpers.
- **Actionable, non-prescriptive lint messages**: Avoid extra message classes
  that add no distinct user guidance, and avoid over-prescriptive wording when
  multiple fixes are valid (e.g., do not require `skip_if()` only "inside
  `test_that()`" when file-level `skip_if()` is also valid).

## 3. Contract Boundaries & Pragmatic AST Scope

- **Avoid unexported internals (`:::` / `%:::%`)**: Look for exported `base`
  or imported alternatives (`xfun::csv_options()`, `xfun::divide_chunk()`,
  `xfun::file_ext()`); ~95% practical correctness via stable exported APIs beats
  fragile private calls.
- **Pragmatic AST scope**: Do not add verbose namespace guards for standard base
  functions (`is.numeric`, `c`, `length`) unless third-party masking is realistic.
  Do not overcomplicate linters to handle backticked standard calls (`` `as` ``,
  `` `skip_if` ``) or speculative `quote()`/`bquote()`/`expression()`/`substitute()`
  barriers not seen in practice.

## 4. Documentation & `@examples`

- **Concise conceptual prose**: Summarize spiritually equivalent patterns at a
  high level in `@description`, `@param`, and `@details` rather than enumerating
  every syntax variant or long built-in function list. Omit internal
  implementation guarantees (such as lazy evaluation mechanics), obvious
  `= NULL` opt-out sentences, and non-essential upstream version parentheticals.

### Roxygen `@examples` & Footer Conventions

Adhere strictly to `{lintr}`'s standard roxygen `@examples` layout:

1. **Section division**: Partition `@examples` into `# will produce lints`
   followed by `# okay`.
2. **Explicit `lint()` calls**: Format each call across lines with explicit
   `text =` and `linters =`:
   ```r
   #' lint(
   #'   text = "list.files(pattern = 'RDS')",
   #'   linters = fixed_regex_linter()
   #' )
   ```
3. **Multi-line or heavily escaped code (`writeLines`)**: Pass `text = "..."`
   directly for simple single-line snippets. For multi-line snippets (`\n`) or
   heavy backslash escaping (`"\\\\."`), bind `code_lines <- "..."`, print
   with `writeLines(code_lines)`, and pass `text = code_lines`:
   ```r
   #' code_lines <- 'gsub("\\\\.", "", x)'
   #' writeLines(code_lines)
   #' lint(
   #'   text = code_lines,
   #'   linters = fixed_regex_linter()
   #' )
   ```
4. **Mirrored 1:1 pairs**: Keep strict 1:1 correspondence and ordering between
   cases under `# will produce lints` and their fixes under `# okay` (no orphan
   or duplicate examples).
5. **Standard footer tags**: End linter roxygen blocks right after `@examples`
   with:
   ```r
   #' @evalRd rd_tags("<linter_name>")
   #' @seealso [linters] for a complete list of linters available in lintr.
   #' @export
   ```
