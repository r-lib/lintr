#' Infix spaces linter
#'
#' Check that infix operators are surrounded by spaces. Enforces the corresponding Tidyverse style guide rule;
#'   see <https://style.tidyverse.org/syntax.html#infix-operators>. Spacing can be customized per operator,
#'   e.g. to require no space around `=` in named arguments as in the Bioconductor style guide.
#'
#' @param default_style Spacing style for operators not listed in `overrides`. `"one_or_more"` (the default)
#'   requires at least one space on each side, so that usage like `x  =  2` is allowed for code alignment;
#'   `"one"` requires exactly one space on each side.
#' @param overrides Named list of character vectors assigning a spacing style to specific operators. Names are
#'   the style, one of `"one_or_more"`, `"one"`, `"none"` (no space on either side) or `"any"` (not linted), and
#'   values are the operators, e.g. `list(none = c("EQ_SUB", "EQ_FORMALS"), any = "%%")`. Each operator can
#'   appear only once.
#'   The linter considers the following "low-precedence" operators:
#'   `+`, `-`, `~`, `>`, `>=`, `<`, `<=`, `==`, `!=`, `&`, `&&`, `|`, `||`, `<-`, `:=`, `<<-`, `->`, `->>`,
#'   `=`, `/`, `*`, `|>`, and any infix operator (refer to infixes by `"%%"`). Note that `"="` here includes
#'   three different operators, from the parser's point of view. To target only some of these, pass the
#'   corresponding parse tags (i.e., some of `"EQ_ASSIGN"`, `"EQ_SUB"`, and `"EQ_FORMALS"`; see
#'   [utils::getParseData()]).
#' @param exclude_operators (Deprecated) Use `overrides = list(any = ...)` instead.
#' @param allow_multiple_spaces (Deprecated) Use `default_style = "one"` instead of `FALSE`.
#'
#' @examples
#' # will produce lints
#' lint(
#'   text = "x<-1L",
#'   linters = infix_spaces_linter()
#' )
#'
#' lint(
#'   text = "1:4 %>%sum()",
#'   linters = infix_spaces_linter()
#' )
#'
#' code_lines <- "
#' ab     <- 1L
#' abcdef <- 2L
#' "
#' writeLines(code_lines)
#' lint(
#'   text = code_lines,
#'   linters = infix_spaces_linter(default_style = "one")
#' )
#'
#' lint(
#'   text = "a||b",
#'   linters = infix_spaces_linter()
#' )
#'
#' lint(
#'   text = "sum(1:10, na.rm = TRUE)",
#'   linters = infix_spaces_linter(overrides = list(none = c("EQ_SUB", "EQ_FORMALS")))
#' )
#'
#' # okay
#' lint(
#'   text = "x <- 1L",
#'   linters = infix_spaces_linter()
#' )
#'
#' lint(
#'   text = "1:4 %>% sum()",
#'   linters = infix_spaces_linter()
#' )
#'
#' lint(
#'   text = code_lines,
#'   linters = infix_spaces_linter(default_style = "one_or_more")
#' )
#'
#' lint(
#'   text = "a||b",
#'   linters = infix_spaces_linter(overrides = list(any = "||"))
#' )
#'
#' lint(
#'   text = "sum(1:10, na.rm=TRUE)",
#'   linters = infix_spaces_linter(overrides = list(none = c("EQ_SUB", "EQ_FORMALS")))
#' )
#'
#' @evalRd rd_tags("infix_spaces_linter")
#' @seealso
#' - [linters] for a complete list of linters available in lintr.
#' - <https://style.tidyverse.org/syntax.html#infix-operators>
#' - <https://contributions.bioconductor.org/r-code.html#use-of-space>
#' @export
infix_spaces_linter <- function(default_style = c("one_or_more", "one"),
                                overrides = NULL,
                                exclude_operators = NULL,
                                allow_multiple_spaces = NULL) {
  if (!is.null(allow_multiple_spaces)) {
    if (!missing(default_style)) {
      cli_abort("Supply only one of {.arg default_style} and {.arg allow_multiple_spaces}, which is deprecated.")
    }
    lintr_deprecated(
      "allow_multiple_spaces",
      "default_style",
      version = "3.5.0",
      type = "Argument"
    )
    default_style <- if (allow_multiple_spaces) "one_or_more" else "one"
  }
  default_style <- match.arg(default_style)
  validate_infix_overrides(overrides)
  if (!is.null(exclude_operators)) {
    lintr_deprecated(
      "exclude_operators",
      "overrides = list(any = ...)",
      version = "3.5.0",
      type = "Argument"
    )
  }

  operator_styles <- resolve_infix_styles(default_style, overrides, exclude_operators)

  # NB: preceding-sibling::* and not preceding-sibling::expr because
  #   of the foo(a=1) case, where the tree is <SYMBOL_SUB><EQ_SUB><expr>
  # NB: parent::*[count(expr | SYMBOL_SUB)) > 1] for the unary case, e.g. x[-1]
  #  SYMBOL_SUB for case with missing argument like alist(a =)
  # NB: any number of spaces can separate an operator from a trailing comment
  # NB: a< -1 needs its space, since a<-1 is an assignment
  # NB: the last not() disables lints inside box::use() declarations
  xpath_template <- "({global_xpath})[
    parent::*[count(expr | SYMBOL_SUB) > 1]
    and (
      (
        @line1 = preceding-sibling::*[1]/@line2
        and @start {op} preceding-sibling::*[1]/@end + 2
      ) or (
        @line1 = following-sibling::*[1]/@line1
        and following-sibling::*[1]/@start {op} @end + 2
        and not(following-sibling::*[1][self::COMMENT]/@start > @end + 1)
        and not(self::LT and following-sibling::*[1][starts-with(., '-')]/@start = @end + 2)
      )
    )
    and not(
      self::OP-SLASH[
        ancestor::expr/preceding-sibling::OP-LEFT-PAREN/preceding-sibling::expr[
          ./SYMBOL_PACKAGE[text() = 'box'] and
          ./SYMBOL_FUNCTION_CALL[text() = 'use']
        ]
      ]
    )
  ]"

  # op compares the gap to a neighboring token (@start - @end == 1 means adjacent) to find a lint
  style_metadata <- list(
    one_or_more = list(op = "<", lint_message = "Put spaces around `%s`."),
    one = list(op = "!=", lint_message = "Put exactly one space on each side of `%s`."),
    none = list(op = ">=", lint_message = "Put no spaces around `%s`.")
  )

  xpaths <- lapply(names(style_metadata), function(style) {
    infix_tokens <- names(operator_styles)[operator_styles == style]
    if (length(infix_tokens) == 0L) {
      return(NULL)
    }
    glue(
      xpath_template,
      global_xpath = paste0("//", infix_tokens, collapse = "|"),
      op = style_metadata[[style]]$op
    )
  })
  names(xpaths) <- names(style_metadata)
  xpaths <- xpaths[lengths(xpaths) > 0L]
  any_style_xpath <- paste(xpaths, collapse = " | ")

  Linter(linter_level = "expression", function(source_expression) {
    xml <- source_expression$xml_parsed_content

    # most expressions have no lints, so check all styles at once before finding which one applies
    if (length(xpaths) == 0L || length(xml_find_all_(xml, any_style_xpath)) == 0L) {
      return(list())
    }

    lints <- lapply(names(xpaths), function(style) {
      bad_expr <- xml_find_all_(xml, xpaths[[style]])
      lint_message <- sprintf(style_metadata[[style]]$lint_message, xml_text(bad_expr))
      xml_nodes_to_lints(
        bad_expr,
        source_expression = source_expression,
        lint_message = lint_message,
        type = "style"
      )
    })
    unlist(lints, recursive = FALSE)
  })
}

# style for each low-precedence operator, named by xml_tag_exact
resolve_infix_styles <- function(default_style, overrides, exclude_operators) {
  low_precedence <- infix_metadata[infix_metadata$low_precedence, ]
  styles <- rep(default_style, nrow(low_precedence))
  names(styles) <- low_precedence$xml_tag_exact
  matched <- logical(nrow(low_precedence))
  for (style in names(overrides)) {
    for (operator in overrides[[style]]) {
      # parse_tag, not xml_tag, since the former is easier for the user to discover with getParseData()
      is_operator <- low_precedence$string_value %in% operator | low_precedence$parse_tag %in% operator
      if (!any(is_operator)) {
        cli_abort("Unknown operator {.val {operator}} in {.arg overrides}.")
      }
      if (any(matched & is_operator)) {
        cli_abort("Operator {.val {operator}} is given more than once in {.arg overrides}.")
      }
      matched <- matched | is_operator
      styles[is_operator] <- style
    }
  }
  # deprecated, so unknown and repeated operators are still accepted
  is_excluded <- low_precedence$string_value %in% exclude_operators | low_precedence$parse_tag %in% exclude_operators
  styles[is_excluded] <- "any"
  styles
}

validate_infix_overrides <- function(overrides) {
  styles <- c("one_or_more", "one", "none", "any")
  is_valid <- is.null(overrides) || (
    is.list(overrides) &&
      all(names2(overrides) %in% styles) &&
      anyDuplicated(names(overrides)) == 0L &&
      all(vapply(overrides, function(ops) is.null(ops) || is.character(ops), logical(1L)))
  )
  if (!is_valid) {
    cli_abort("{.arg overrides} must be a list of character vectors, with unique names from {.val {styles}}.")
  }
}
