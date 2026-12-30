#' Comment linter
#'
#' Check the spacing between the comment marker (`#`, `##`, `#'`, ...) and the
#' comment text, which by default must be at least one space. The spacing can be
#' set per marker.
#'
#' Comments consisting only of the marker (e.g. `#` or `####`) are not linted,
#' nor are a shebang on the first line, R's `#line` directives or the special
#' comments used by [knitr::spin()], Quarto chunk options, `{xaringan}` and
#' printed output (`#+`, `#-`, `#|`, `#<<` and `#>`).
#'
#' @param spacing_style Spacing style after comment markers not listed in
#'   `spacing_overrides`. `"one_or_more"` (the default) requires at least one
#'   space, so that text inside a comment can be indented; `"one"` requires
#'   exactly one space; `"one_or_hanging"` requires exactly one space, except on
#'   a line continuing a comment with the same marker in the same column on the
#'   line above, as in a hanging indent.
#' @param spacing_overrides Named list of character vectors assigning a spacing
#'   style to specific comment markers. Names are the style, one of
#'   `"one_or_more"`, `"one"`, `"one_or_hanging"` or `"any"` (not linted), and
#'   values are the markers, e.g. `list(any = "#'")` to skip roxygen comments. A
#'   marker is one or more `#`, optionally followed by one `'` (roxygen) or `*`
#'   (plumber). It matches exactly, so `"#"` does not cover `"##"`. Each marker
#'   can appear only once.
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
comment_linter <- function(spacing_style = c("one_or_more", "one", "one_or_hanging"), spacing_overrides = NULL) {
  spacing_style <- match.arg(spacing_style)

  # largest number of spaces allowed after the marker, by style
  max_spaces <- c(one_or_more = Inf, one = 1L, one_or_hanging = 1L, any = Inf)

  valid_styles <- names(max_spaces)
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
  invalid_markers <- markers[!grepl("^#+['*]?$", markers)]
  if (length(invalid_markers) > 0L) {
    cli_abort("Unknown comment marker{?s} {.val {invalid_markers}} in {.arg spacing_overrides}.")
  }
  repeated_markers <- unique(markers[duplicated(markers)])
  if (length(repeated_markers) > 0L) {
    cli_abort(
      "Comment marker{?s} {.val {repeated_markers}} {?is/are} given more than once in {.arg spacing_overrides}."
    )
  }
  marker_styles <- rep(as.character(names(spacing_overrides)), lengths(spacing_overrides))
  names(marker_styles) <- markers

  # at most one ' or *, so that e.g. #'*italic* has the marker #'
  comment_regex <- "^(?<marker>#++['*]?+)(?<spaces>[ \t]*)(?<text>.*)$"
  needs_hanging <- "one_or_hanging" %in% c(spacing_style, marker_styles)

  lint_messages <- c(
    missing = "Put a space after the comment marker `%s`.",
    extra = "Put only one space after the comment marker `%s`.",
    # e.g. a tab under "one", where adding a space would leave too much whitespace
    replace = "Replace the whitespace after the comment marker `%s` with one space."
  )

  # file level, since a hanging indent continues a comment on the line above,
  #   which may belong to another expression
  Linter(linter_level = "file", function(source_expression) {
    xml <- source_expression$full_xml_parsed_content

    comment_expr <- xml_find_all_(xml, "//COMMENT")
    if (length(comment_expr) == 0L) {
      return(list())
    }
    comment_text <- xml_text(comment_expr)
    line1 <- as.integer(xml_attr_(comment_expr, "line1"))
    col1 <- as.integer(xml_attr_(comment_expr, "col1"))

    is_shebang <- startsWith(comment_text, "#!") & line1 == 1L & col1 == 1L
    # R's parser only reads these at the start of a line
    is_line_directive <- grepl("^#line[ \t]*[0-9]", comment_text) & col1 == 1L
    is_special <- is_shebang | is_line_directive | grepl("^#([-+|>]|<<)", comment_text)
    comment_parts <- re_matches(comment_text, comment_regex)
    marker <- comment_parts$marker
    n_spaces <- nchar(comment_parts$spaces)
    starts_with_space <- startsWith(comment_parts$spaces, " ")
    has_text <- grepl("\\S", comment_parts$text)

    style <- marker_styles[marker]
    style[is.na(style)] <- spacing_style

    max_allowed <- max_spaces[style]
    if (needs_hanging) {
      # special comments don't start a block that later lines can continue
      comment_position <- paste(line1, col1, marker)[!is_special]
      is_continuation <- paste(line1 - 1L, col1, marker) %in% comment_position
      max_allowed[style == "one_or_hanging" & is_continuation] <- Inf
    }

    problem <- rep(NA_character_, length(comment_text))
    problem[n_spaces > max_allowed] <- "extra"
    # the required space must be a space, not a tab
    is_missing <- style != "any" & !starts_with_space
    problem[is_missing] <- ifelse(n_spaces[is_missing] >= max_allowed[is_missing], "replace", "missing")
    problem[!has_text | is_special] <- NA_character_

    is_lint <- !is.na(problem)
    xml_nodes_to_lints(
      comment_expr[is_lint],
      source_expression = source_expression,
      lint_message = sprintf(lint_messages[problem[is_lint]], marker[is_lint]),
      type = "style"
    )
  })
}
