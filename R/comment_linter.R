#' Comment linter
#'
#' Check the spacing between the comment marker (`#`, `##`, `#'`, ...) and the
#' comment text, which by default must be at least one space. The spacing can be
#' set per marker.
#'
#' Comments without a letter or digit after the marker (e.g. `#`, `####` or
#' `#=====`) are not linted. Neither are a shebang (`#!`) on the first line and
#' R's `#line` directives, since a space would stop them from working.
#'
#' @param spacing_style Spacing style after comment markers not listed in
#'   `spacing_overrides`:
#'
#'   - `"one_or_more"` (the default) requires at least one space, so that text
#'     inside a comment can be indented.
#'   - `"one"` requires exactly one space.
#'   - `"one_or_hanging"` requires exactly one space, except on a line continuing
#'     a hanging indent, where any number of spaces is allowed. A line continues
#'     a hanging indent if the line above has a comment with the same marker in
#'     the same column. The indentation can differ between lines.
#'
#'   A tab counts as a space for `"one_or_more"` and in a hanging indent, but not
#'   where exactly one space is required.
#' @param spacing_overrides Optional named list of character vectors assigning a
#'   spacing style to specific comment markers. Names are the style, one of
#'   `"one_or_more"`, `"one"`, `"one_or_hanging"` or `"any"` (not linted), and
#'   values are the markers. Each marker can appear only once.
#'
#'   The default skips the special comments used by [knitr::spin()] (`#+` and
#'   `#-`), Quarto chunk options (`#|`), `{xaringan}` (`#<<`) and printed output
#'   (`#>`). Passing a list replaces the default, so include these markers to
#'   keep skipping them.
#'
#'   A marker is one or more `#`, optionally followed by other punctuation. If
#'   several markers match a comment, the longest is used. `"#"` does not cover
#'   `##`, `#'` (roxygen) or `#*` (plumber), which are always separate markers.
#'
#'   A shebang on the first line and R's `#line` directives are never linted,
#'   even if `spacing_overrides` includes `"#!"`.
#'
#' @examples
#' # will produce lints
#' lint(
#'   text = "#comment",
#'   linters = comment_linter()
#' )
#'
#' lint(
#'   text = "x <- 1 #comment",
#'   linters = comment_linter()
#' )
#'
#' lint(
#'   text = "#  comment",
#'   linters = comment_linter(spacing_style = "one")
#' )
#'
#' lint(
#'   text = "#'@export",
#'   linters = comment_linter()
#' )
#'
#' code <- paste(
#'   "#' @param x A number,",
#'   "#'   or a string.",
#'   sep = "\n"
#' )
#' writeLines(code)
#' lint(
#'   text = code,
#'   linters = comment_linter(spacing_style = "one")
#' )
#'
#' # okay
#' lint(
#'   text = "# comment",
#'   linters = comment_linter()
#' )
#'
#' lint(
#'   text = "x <- 1 # comment",
#'   linters = comment_linter()
#' )
#'
#' lint(
#'   text = "# comment",
#'   linters = comment_linter(spacing_style = "one")
#' )
#'
#' lint(
#'   text = "#'@export",
#'   linters = comment_linter(spacing_overrides = list(any = "#'"))
#' )
#'
#' code <- paste(
#'   "#' @param x A number,",
#'   "#'   or a string.",
#'   sep = "\n"
#' )
#' writeLines(code)
#' lint(
#'   text = code,
#'   linters = comment_linter(spacing_style = "one_or_hanging")
#' )
#'
#' @evalRd rd_tags("comment_linter")
#' @seealso
#'  - [linters] for a complete list of linters available in lintr.
#'  - <https://style.tidyverse.org/syntax.html#comments>
#' @export
comment_linter <- function(spacing_style = c("one_or_more", "one", "one_or_hanging"),
                           spacing_overrides = list(any = c("#+", "#-", "#|", "#<<", "#>"))) {
  spacing_style <- match.arg(spacing_style)

  valid_styles <- c("one_or_more", "one", "one_or_hanging", "any")
  is_valid <- is.null(spacing_overrides) || (
    is.list(spacing_overrides) &&
      all(names2(spacing_overrides) %in% valid_styles) &&
      anyDuplicated(names(spacing_overrides)) == 0L &&
      all(vapply(spacing_overrides, function(markers) is.null(markers) || is.character(markers), logical(1L)))
  )
  if (!is_valid) {
    cli_abort(
      "{.arg spacing_overrides} must be a list of character vectors, with unique names from {.val {valid_styles}}."
    )
  }
  markers <- as.character(unlist(spacing_overrides, use.names = FALSE))
  valid_idx <- grepl("^#+[^[:alnum:][:space:]]*$", markers)
  if (!all(valid_idx)) {
    cli_abort("Unknown comment marker{?s} {.val {markers[!valid_idx]}} in {.arg spacing_overrides}.")
  }
  dup_idx <- duplicated(markers)
  if (any(dup_idx)) {
    cli_abort(
      "Comment marker{?s} {.val {unique(markers[dup_idx])}} {?is/are} given more than once in {.arg spacing_overrides}."
    )
  }
  marker_styles <- rep(names2(spacing_overrides), lengths(spacing_overrides))
  names(marker_styles) <- markers

  # shortest first, so that the longest marker matching a comment is kept
  markers <- markers[order(nchar(markers))]

  # file level, since a hanging indent continues a comment on the line above,
  #   which may belong to another expression
  Linter(linter_level = "file", function(source_expression) {
    xml <- source_expression$full_xml_parsed_content

    comment_expr <- xml_find_all_(xml, "//COMMENT")
    comment_text <- xml_text(comment_expr)
    line1 <- as.integer(xml_attr_(comment_expr, "line1"))
    col1 <- as.integer(xml_attr_(comment_expr, "col1"))

    # a space would stop these from working; R only reads #line at the start of a line
    is_shebang <- startsWith(comment_text, "#!") & line1 == 1L
    is_line_directive <- grepl("^#line[ \t]*[0-9]", comment_text)
    is_code <- (is_shebang | is_line_directive) & col1 == 1L

    comment_expr <- comment_expr[!is_code]
    comment_text <- comment_text[!is_code]
    line1 <- line1[!is_code]
    col1 <- col1[!is_code]

    # without an override, at most one ' or *, so that e.g. #'*italic* has the marker #'
    marker <- re_matches(comment_text, "^(?<marker>#+['*]?)")$marker
    for (override in markers) {
      marker[startsWith(comment_text, override) & nchar(override) > nchar(marker)] <- override
    }
    after_marker <- substring(comment_text, nchar(marker) + 1L)

    style <- marker_styles[marker]
    style[is.na(style)] <- spacing_style

    needs_one <- style == "one"
    is_hanging <- style == "one_or_hanging"
    if (any(is_hanging)) {
      is_continuation <- paste(line1 - 1L, col1, marker) %in% paste(line1, col1, marker)
      needs_one <- needs_one | (is_hanging & !is_continuation)
    }

    is_missing <- !grepl("^[ \t]", after_marker)
    is_lint <- style != "any" & (is_missing | (needs_one & !grepl("^ [^ \t]", after_marker)))
    # skip comments without text, e.g. #=====
    is_lint[is_lint] <- grepl("[[:alnum:]]", after_marker[is_lint])

    xml_nodes_to_lints(
      comment_expr[is_lint],
      source_expression = source_expression,
      lint_message = sprintf(
        "Put %s space after the comment marker `%s`.",
        ifelse(is_missing[is_lint], "a", "only one"),
        marker[is_lint]
      ),
      type = "style"
    )
  })
}
