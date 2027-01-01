# `{lintr}` Repository Agent Guidelines

## 1. Specialized Skills & Subagents

Load the relevant domain skill from `.agents/skills/` before starting work:

- [`developing-linters`](skills/developing-linters/SKILL.md): Creating,
  extending, or refactoring linters, helper design, and roxygen `@examples`.
- [`xpath-style`](skills/xpath-style/SKILL.md): Writing, composing, optimizing,
  and formatting XPath 1.0 queries on R parse trees (`xmlparsedata`).
- [`testing-linters`](skills/testing-linters/SKILL.md): Writing `testthat` unit
  tests with `expect_lint()`, `expect_no_lint()`, `trim_some()`, and `# nofuzz`.
- [`literate-r-formats`](skills/literate-r-formats/SKILL.md): Modifying
  `R/extract.R` or handling `.Rmd`, `.qmd`, `.Rnw`, `.Rhtml`, `.Rtex`, `.Rrst`,
  and `.Rtxt` files.

### PR, Branch & Commit-Stack Reviews

- **Always delegate reviews to [`pr-reviewer`](agents/pr-reviewer.md)**:
  Whenever asked to review a PR (including a bare GitHub PR URL), branch, commit,
  or commit chain, delegate to the `pr-reviewer` subagent rather than reviewing
  inline.
  After calling `invoke_subagent("pr-reviewer", ...)`, immediately end your turn
  with no further tool calls (do not also read the diff, load skills, run R
  checks, or poll `manage_subagents`/`schedule`); wait for its reply.
- **Multi-reviewer fan-out**: When asked to launch multiple (3–5+) reviewer
  subagents in parallel on a branch or commit chain, assign each subagent a
  distinct focus angle to avoid redundant findings:
  1. **XPath & AST edge cases**: `xpath-style` compliance, operator precedence,
     `<-` vs `=`, `function()` vs `\()`, `$` vs `@`, and injected comments.
  2. **R runtime, caching & helper reuse**: `get_source_expressions()` caching,
     `get_r_string()`, `xml_find_function_calls()`, `xp_is_setter_call()`, and
     avoiding redundant XML traversals.
  3. **Test completeness & fuzzing**: `testing-linters` style, metadata
     assertions, getter/setter parity (`foo()` vs `foo<-`), `# nofuzz` isolation,
     and R version guards.
  4. **API design, docs, `NEWS.md` & stack hygiene**: Function signatures,
     roxygen docs, `NEWS.md` formatting, and commit-chain atomicity (ensuring
     opportunistic refactors are in separate commits from feature/bugfix work).

---

## 2. `{lintr}` R Code Conventions

- **Explicit logical comparisons in `if ()`**:
  Always write `if (length(x) == 0L)` or `if (nrow(x) > 0L)`. Never rely on
  implicit integer truthiness such as `if (!length(x))` or `if (length(x))`.
- **Function assignment**:
  Always use `<-` (never `=`) when assigning functions
  (`helper <- function(x) ...`), including local helpers inside another function.
- **Environment & namespace lookups**:
  - Use `get0(key, envir = ..., inherits = FALSE)` instead of
    `if (exists(...)) get(...)`.
  - Avoid `delayedAssign()` when the value is evaluated in normal multi-linter
    runs. When `delayedAssign()` is justified for a rarely accessed cache (such
    as `s4_slot_cache`), include an inline comment explaining why.
  - Push type/precondition guards (`if (!is.function(fun)) {\n  return(FALSE)\n}`)
    inside helper functions rather than repeating them at call sites.
  - When an upstream function is used several times across the package (e.g.,
    `stats::setNames`), import it via `@importFrom` in `R/lintr-package.R` and
    run `roxygen2::roxygenize()` rather than repeating `pkg::fun`.
- **Self-linting & dogfooding (`.lintr.R`)**:
  - Keep `{lintr}` 100% lint-free on touched files. Only dogfood across the
    entire repo (`lint_dir("R", ...)` / `lint_dir("tests/testthat", ...)`) when
    adding a new linter or tightening a linter rule (skip repo-wide dogfooding
    for test-only, message-only, or utility refactors).
  - Never write contorted code or `assign(..., envir = parent.frame())` just to
    bypass `cyclocomp_linter()` or `object_usage_linter()`. Extract a named
    helper function or store state on an existing environment.
  - Keep helpers used only by a single linter inside that linter's factory
    (`foo_linter <- function() { ... }`) rather than exporting them to the
    package namespace; never move a single-linter helper to the top-level
    package namespace just to evade `cyclocomp_linter()`. When local helpers
    inside a factory inflate cyclomatic complexity due to
    `gaborcsardi/cyclocomp#30` and complexity cannot be cleanly reduced
    otherwise, annotate the linter with:
    `# nolint next: cyclocomp_linter. Helpers in factory inflate complexity (gaborcsardi/cyclocomp#30).`
- **VCS branch / bookmark & commit naming**:
  - Choose short, descriptive bookmark names that convey the feature or fix
    (e.g., `any-duplicated-highlight-range`, `unreachable-switch`,
    `indent-method-chain`), never generic `fix-issue-NNNN`.

---

## 3. Core AST & Source Expression Utilities

Reuse `{lintr}`'s built-in extraction and caching helpers rather than writing
ad-hoc string or XML manipulation:

- **`get_r_string(node, xpath = NULL)` (`R/utils.R`)**:
  Extracts R string values or symbol names from XML nodes. It handles
  `STR_CONST` (including raw strings `R"(...)"` and escapes) as well as
  backtick-quoted `SYMBOL`, `SYMBOL_SUB`, `SYMBOL_FORMALS`,
  `SYMBOL_FUNCTION_CALL`, and `SLOT`. Never write manual `gsub("^`|`$", ...)`,
  `strip_quotes()`, or custom unquoting tables.
- **`source_expression$xml_find_function_calls(function_names, keep_names = ...)` (`R/source_utils.R`)**:
  Returns pre-cached `//SYMBOL_FUNCTION_CALL/parent::expr` nodes.
  - Pass `keep_names = TRUE` when matching dynamic or user-supplied function
    names not pre-listed in `R/source_utils.R`.
  - The cache automatically resolves replacement/setter calls (`foo(x) <- 1` and
    `x |> foo() <- 1` are indexed under `"foo<-"`) and unquotes backticked or
    string-literal function calls.
- **`xp_is_setter_call()` (`R/xp_utils.R`), `xml_find_lgl_()`, `unwrap_parens()` & `strip_comments_from_subtree()` (`R/xml_utils.R`)**:
  Use `xp_is_setter_call()` in XPath or `xml_find_lgl_()` to test node
  predicates, `unwrap_parens()` to strip enclosing parentheses, and
  `strip_comments_from_subtree()` to strip `<COMMENT>` nodes on small candidate
  nodesets. Never compare `xml2` nodesets using `nodes1 %in% nodes2`.
- **Shared tables & namespace caching (`R/shared_constants.R`, `R/object_overwrite_linter.R`)**:
  Reuse `infix_metadata` for infix token/operator metadata and factory-time
  namespace caching (`with_namespace_cache` / `object_overwrite_linter()`)
  instead of repeating namespace lookups per expression.

---

## 4. `NEWS.md` Conventions

- **When a `NEWS.md` entry is needed**:
  Add an entry under `# lintr (in development)` for new linters, user-facing
  enhancements, new parameters/messages, deprecations, breaking changes, or
  user-visible bug fixes. Internal range/span highlighting tweaks or test-only
  changes do **not** require a `NEWS.md` entry.
- **Only reference exported functions**:
  `NEWS.md` is user-facing: always frame entries around **exported** functions
  (e.g., `lint()`, `object_name_linter()`, `get_source_expressions()`), never
  unexported internal helpers (such as `find_package()` or `get_pkg_depends()`),
  even when the code change lives inside an internal helper.
- **Section hierarchy**:
  Nest entries under the standard level-2 (`##`) and level-3 (`###`) headings
  (e.g., `## New and improved features` -> `### New linters` or
  `### Linter improvements`; or `## Bug fixes`). Never place uncategorized
  top-level bullets directly under `# lintr (in development)`.
- **Group multiple changes to the same function**:
  When more than one bullet applies to the same linter or function (e.g.,
  `get_source_expressions():`, `lint():`, `indentation_linter():`,
  `seq_linter():`), group them under a single parent bullet
  ``* `func_name()`:`` with indented `+` sub-bullets.
- **Attribution**:
  Include the issue number `#XXXX` or PR number `#YYYY` (if no issue yet exists)
  alongside the author's public GitHub handle (e.g., `@MichaelChirico`,
  `@AshesITR`): `(#1234, #5678, @username)`.
- **Formatting names**:
  Wrap R package names in braces (`{styler}`, `{cli}`, `{xml2}`) and non-R CLI
  tools or external programs in backticks (`` `air` ``, never `{air}`).
- **Migration guidance & conciseness**:
  When changing default behavior or linter scope, include a concise sentence
  showing users how to opt in/out or migrate (e.g.,
  ```Use ``undesirable_function_linter(c(foo = NA, `foo<-` = NA))`` to lint both```).
  Omit obvious opt-out sentences (`Set foo_linter = NULL in .lintr`) and
  internal implementation details (such as lazy evaluation mechanics).

---

## 5. Verification & `.dev/` Reference Scripts

- **Default verification (required on every code change)**:
  1. Run targeted unit tests:
     `Rscript -e "pkgload::load_all(); testthat::test_file('tests/testthat/test-<name>.R')"`
  2. Lint all touched `R/` and `tests/testthat/` files:
     `Rscript -e "pkgload::load_all(); print(lint('R/<name>.R')); print(lint('tests/testthat/test-<name>.R'))"`
  3. If roxygen comments, exports, or imports changed, regenerate docs:
     `Rscript -e "roxygen2::roxygenize()"`
- **Optional `.dev/` CI validation scripts** (full-suite pre-PR CI checks via
  `callr::rscript(".dev/<script>.R")`; do **not** run during read-only reviews
  or small single-file edits; `.dev/lint_metadata_test.R` temporarily edits
  `R/lint.R` on disk and runs all ~100 linter test files):
  - `.dev/unused_helpers_test.R`: Checks that all unexported objects in `R/`
    have internal callers.
  - `.dev/roxygen_test.R`: Verifies `man/*.Rd` output is idempotent across
    locales (`C`, `en_US.utf8`, `hu_HU.utf8`, `ja_JP.utf8`).
  - `.dev/defunct_linters_test.R`: Verifies defunct linter stubs.
  - `.dev/lint_metadata_test.R`: Full-suite check ensuring every linter tests
    lint metadata (`line_number`, `column_number`).
  - `.dev/ast_fuzz_test.R`: Full-suite AST equivalence fuzzer (`<-` vs `=`,
    `function()` vs `\()`, comment injection).
