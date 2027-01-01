---
name: xpath-style
description: >-
  Guidelines and conventions for writing, composing, optimizing, and formatting
  XPath 1.0 expressions in the r-lib/lintr package. Use when writing or
  analyzing XPath queries in `R/*_linter.R`, `R/xp_utils.R`, or
  `R/get_source_expressions.R`. Don't use for non-XPath R linter scaffolding
  (see `developing-linters`) or test files (see `testing-linters`).
---

# XPath Style & Performance in `{lintr}`

## 1. Composition, Helpers & Formatting

- **Direct predicates over `self::*`**: Put structural parent checks directly
  inside sibling/child predicates (`following-sibling::*[parent::expr/OP-LEFT-BRACE and not(self::OP-RIGHT-BRACE)][1]`)
  rather than prepending `self::*[parent::expr[...]]/`.
- **Modular `glue()` in the linter factory only**: Decompose complex queries
  into well-named variables and assemble them with `glue()` inside the linter
  factory. Never call `glue()` inside `Linter()` callbacks or per-expression
  helpers.
- **Parenthesize compound unions before `/` or `//`**: Wrap multi-branch unions
  like `({a} | {b})//expr[...]` explicitly.
- **Built-in `{lintr}` helpers (`R/xp_utils.R`)**:
  - Use `xp_or()`, `xp_and()`, and `xp_text_in_table()` for **3+** items; write
    literal `text() = 'a' or text() = 'b'` for 2 items.
  - Use `xp_is_setter_call()` for replacement calls (`foo(x) <- val`) and
    `xp_call_name()` for called function names.
- **Clean boolean structure**:
  - Factor shared conjuncts out of `or`: `STR_CONST and (branch_A or branch_B)`.
  - Place single unnested conditions ahead of parenthesized compound branches
    inside `or` to avoid `((...))` indentation.
  - Whitelist allowed named arguments via De Morgan's law with an explanatory
    comment: `not(SYMBOL_SUB[text() != 'from' and text() != 'to'])`.
- **Multi-line formatting & comments**: Use literal multi-line strings (never
  `paste()`), 2-space indentation matching `[`...`]` depth, and lead
  continuation lines with `and`, `or`, `|`, or `/axis::`. Comment non-obvious
  structural splits and syntax exclusions (with issue refs) directly above them.

## 2. Entry Points & Fast `{xml2}` Idioms

- **Never use `//*` or `//expr` entry points**: Anchor on specific syntax nodes
  (`//IF`, `//FOR`, `//RIGHT_ASSIGN`, `//EQ_SUB`) or use
  `source_expression$xml_find_function_calls()` instead of
  `//SYMBOL_FUNCTION_CALL` (pass `keep_names = TRUE` for dynamic names).
- **Never compare nodesets with `%in%`**: Use `xml_find_lgl_()` or XPath
  predicates (`xp_is_setter_call()`) instead of `nodes1 %in% nodes2`.

| Goal | Prefer | Avoid / Gotcha |
|---|---|---|
| Presence / absence | `xml_find_lgl_(x, "boolean(...)")` / `"not(...)"` | `!is.na(xml_find_first_())` or `!xml_find_lgl_(..., "boolean(...)")`. Must return XPath boolean; returns `logical(0)` on `xml_missing()` (guard scalar `if` with `isTRUE()`). |
| Node tag name | `xml_name_(x) == "TAG"` or `xml_find_chr_(x, "name(*[2])")` | `self::TAG` or `xml_name_(xml_find_first_())`. |
| Text extraction | `xml_find_chr_(x, "string(XPATH)")` | `xml_text(xml_find_first_())`. Returns `""` (not `NA`) on empty nodeset. Find node once if reading multiple attrs/properties; use `get_r_string()` for R strings/symbols/slots. |
| Counting nodes | `as.integer(xml_find_num_(x, "count(...)"))` | `vapply(x, \(n) length(xml_find_all_(n, ...)), integer(1L))` or `xml_find_chr_(..., "string(count(...))")`. |

## 3. Argument, Literal & Sibling Matching

- **Named keyword argument values**: Go directly to the second preceding
  non-comment sibling without double-hopping through `EQ_SUB`:
  `preceding-sibling::*[not(self::COMMENT)][2][self::SYMBOL_SUB[text() = 'domain']]`.
- **Quoted keyword names (`foo("a" = 1)`)**: Anchor on `EQ_SUB` rather than
  `SYMBOL_SUB` when matching all named arguments, because string-literal arg
  names parse as `STR_CONST`.
- **Never match `STR_CONST` values with raw quotes**: `STR_CONST[text() = "'foo'" or text() = '"foo"']`
  fails on raw strings `R"(foo)"`. Extract values with `get_r_string()`.
- **Lone `STR_CONST` check**: Use `count(*) = 1` (not `not(EQ_SUB)`) to ensure
  `<expr>` is a standalone string rather than `x$"a"`, `x@"b"`, or `pkg::"c"`.
- **Exact symbol matching**: Always write `expr[SYMBOL[text() = '.N']]`, never
  loose `expr[SYMBOL = '.N']`.
- **Handle `<COMMENT>` nodes**: On raw trees, filter `*` sibling axes with
  `[not(self::COMMENT)][1]`. When matching subtree equality or multiple sibling
  axes on a small candidate nodeset, `strip_comments_from_subtree(nodes)` is a
  clean idiomatic alternative.

## 4. R `xmlparsedata` Grammar Reference

Key AST representations in `xmlparsedata` that frequently cause subtle XPath bugs:

- **`=` assignments vs `<-`**: Depending on the R version, `a = 1` wraps in
  `<equal_assign>` or `<expr_or_assign_or_help>` rather than `<expr>`, so
  `preceding-sibling::expr[1]` can jump over `=` assignments.
- **Semicolon sequences (`<exprlist>`)**: Statements separated by `;`
  (`return(x); y <- 2` or `{ foo(); }`) sit inside `<exprlist>` containing
  `<OP-SEMICOLON>` rather than direct `<expr>` siblings.
- **Unary `-` and `+`**: `-1` and `+1` wrap the literal in a nested `<expr>`:
  `<expr><OP-MINUS>-</OP-MINUS><expr><NUM_CONST>1</NUM_CONST></expr></expr>`.
  Direct `expr[NUM_CONST[text() = '1']]` matches only `1`, while `.//NUM_CONST`
  matches both `1` and `-1`.
- **Logical literals vs shorthands**: `TRUE` / `FALSE` are `<NUM_CONST>`, while
  `T` / `F` are `<SYMBOL>`.
- **Pipes (`|>` vs `%>%`)**: Native `|>` parses as `<PIPE>`; magrittr `%>%`
  parses as `<SPECIAL>` alongside custom infixes (`%%`, `%in%`, `%*%`), so check
  `SPECIAL[text() = '%>%']` explicitly. Remember `x |> f(arg)` shifts `arg` to
  positional argument 2.
- **`for` loops**: Header tokens live inside `<forcond>` (`OP-LEFT-PAREN`,
  `SYMBOL`, `IN`, `expr`, `OP-RIGHT-PAREN`).
- **S4 `@` vs `$` access**: For `x$y`, properties use `SYMBOL`/`STR_CONST` and
  methods use `SYMBOL_FUNCTION_CALL`/`STR_CONST`. For `x@y` / `x@y()`, the RHS
  is always `<SLOT>` (or `<STR_CONST>` for `x@"y"()`). Distinguish calls from
  property access across `@` or quoted `$` by checking for a following
  `<OP-LEFT-PAREN>` sibling on the parent `<expr>`.
- **Subtree equality (`<expr1> = <expr2>`)**: XPath `=` compares concatenated
  descendant text including `<COMMENT>` nodes; strip or guard against embedded
  comments before testing structural equality.
- **Multi-argument positional/named role checks**: For 2-arg functions where
  args may be positional, named, or reversed (e.g., `seq(to = 10, from = 1)`),
  identify a role on `expr[2]` via
  `./expr[2]/preceding-sibling::SYMBOL_SUB[text() = 'to'] | ./expr[2]/following-sibling::SYMBOL_SUB[text() = 'from']`.

## 5. Boundary-Safe Multi-Hop XPath Traversal

Unbounded axes (`ancestor::`, `ancestor-or-self::`, `descendant::`,
`descendant-or-self::`, `.//`, `following::`, `preceding::`) silently cross
syntactic and scope boundaries (`{ ... }`, `function()` / `\()`, `foo(...)`
arguments, parentheses, `quote(...)`) and cause 2x-3x slowdowns in `libxml2`
when evaluated inside predicates on frequent nodes.

1. **Prefer direct child/parent steps (`*`, `expr`, `parent::expr`)**:
   Before using any multi-hop axis, ask whether the query should still match if
   `{ ... }`, `\(x) ...`, or `foo(...)` sits in between.
   - *Pipe LHS (#3147)*: Use `preceding-sibling::expr[1]/*[self::PIPE or ...]`,
     never `descendant::*` (which enters `\(x) a |> b` or `foo(a |> b)`).
   - *Setter call LHS (#3157)*: Use
     `preceding-sibling::expr/expr[1][following-sibling::OP-LEFT-PAREN]`, never
     `descendant::SYMBOL_FUNCTION_CALL` (which hits `bar` in `foo(bar(x)) <- 1`).
   - *Line spans (`@line1`, `@line2`)*: Read directly on `<expr>`
     (`preceding-sibling::expr[1]/@line2`), never `descendant-or-self::expr/@line2`
     (which turns `=` into an existential `any()` across nested expressions).

2. **Bound upward chains with a reverse-axis `[1]` stop-condition**:
   `ancestor-or-self::expr[P]` tests *any* enclosing `<expr>` up to the root
   regardless of intermediate blocks or functions. Stop at the boundary of the
   contiguous chain or scope using `[1]` (reverse-axis order selects the
   innermost matching ancestor in O(1) for non-chained nodes):
   ```xpath
   ancestor-or-self::expr[
     not(preceding-sibling::LEFT_ASSIGN[text() != ':='] or following-sibling::RIGHT_ASSIGN)
   ][1][
     <condition checked only on the chain root>
   ]
   ```

3. **Guard `following::` / `preceding::` / `//` against self-containment**:
   When checking for intervening expressions between two calls (e.g., between
   two `library()` calls, #3128), `following::` and `//` also visit nodes inside
   the first call's own arguments (`exclude = c(...)`). Use sibling axes or
   exclude descendants of the outer call (`not(ancestor::expr[...])`).
