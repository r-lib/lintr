#' Check for common mistakes around sorting vectors
#'
#' This linter checks for some common mistakes when using [order()] or [sort()].
#'
#' First, it requires usage of `sort()` over `.[order(.)]`.
#'
#' [sort()] is the dedicated option to sort a list or vector. It is more legible
#' and around twice as fast as `.[order(.)]`, with the gap in performance
#' growing with the vector size.
#'
#' Second, it requires usage of [is.unsorted()] over equivalents using `sort()`.
#'
#' The base function `is.unsorted()` exists to test the sortedness of a vector.
#'   Prefer it to inefficient and less-readable equivalents like
#'   `x != sort(x)`. The same goes for checking `x == sort(x)` -- use
#'   `!is.unsorted(x)` instead.
#'
#' Moreover, use of `x == sort(x)` can be risky because [sort()] drops missing
#'   elements by default, meaning `==` might end up trying to compare vectors
#'   of differing lengths.
#'
#' @examples
#' # will produce lints
#' lint(
#'   text = "x[order(x)]",
#'   linters = sort_linter()
#' )
#'
#' lint(
#'   text = "x[order(x, decreasing = TRUE)]",
#'   linters = sort_linter()
#' )
#'
#' lint(
#'   text = "sort(x) == x",
#'   linters = sort_linter()
#' )
#'
#' lint(
#'   text = "rev(sort(x))",
#'   linters = sort_linter()
#' )
#'
#' # okay
#' lint(
#'   text = "x[sample(order(x))]",
#'   linters = sort_linter()
#' )
#'
#' lint(
#'   text = "y[order(x)]",
#'   linters = sort_linter()
#' )
#'
#' lint(
#'   text = "sort(x, decreasing = TRUE) == x",
#'   linters = sort_linter()
#' )
#'
#' lint(
#'   text = "sort(x, decreasing = TRUE)",
#'   linters = sort_linter()
#' )
#'
#' # If you are sorting several objects based on the order of one of them, such
#' # as:
#' x <- sample(1:26)
#' y <- letters
#' newx <- x[order(x)]
#' newy <- y[order(x)]
#' # This will be flagged by the linter. However, in this very specific case,
#' # it would be clearer and more efficient to run order() once and assign it
#' # to an object, rather than mix and match order() and sort()
#' index <- order(x)
#' newx <- x[index]
#' newy <- y[index]
#'
#' @evalRd rd_tags("sort_linter")
#' @seealso [linters] for a complete list of linters available in lintr.
#' @export
sort_linter <- function() {
  # NB: assumes COMMENTs stripped
  non_keyword_arg <- "expr[position() > 1 and not(preceding-sibling::*[1][self::EQ_SUB])]"
  order_xpath <- glue("
  self::expr[
    expr[1] = expr/{non_keyword_arg}
  ]
    /OP-LEFT-BRACKET
    /following-sibling::expr[1][
      count({non_keyword_arg}) = 1
    ]
  ")

  sorted_xpath <- "
  expr[
    (EQ or NE)
    and expr/expr = expr
    and not(expr/EQ_SUB)
  ]"
  sorted_identical_xpath <- "
  expr[
    expr/SYMBOL_FUNCTION_CALL[text() = 'identical']
    and expr/expr = expr
  ]
  "

  arguments_xpath <-
    ".//SYMBOL_SUB[text() = 'method' or text() = 'decreasing' or text() = 'na.last']"

  arg_values_xpath <- glue("{arguments_xpath}/following-sibling::expr[1]")

  get_order_message <- function(order_expr) {
    variable <- xml_find_chr_(
      order_expr,
      "string(.//SYMBOL_FUNCTION_CALL[text() = 'order']/parent::expr[1]/following-sibling::expr[1])"
    )
    orig_call <- sprintf("%s[%s]", variable, get_r_string(order_expr))

    # Reconstruct new argument call for each expression separately
    arguments <- vapply(order_expr, function(e) {
      arg_names <- xml_text(xml_find_all_(e, arguments_xpath))
      arg_values <- xml_text(xml_find_all_(e, arg_values_xpath))
      if (!"na.last" %in% arg_names) {
        arg_names <- c(arg_names, "na.last")
        arg_values <- c(arg_values, "TRUE")
      }
      paste(arg_names, "=", arg_values, collapse = ", ")
    }, character(1L))

    new_call <- sprintf("sort(%s, %s)", variable, arguments)
    paste0(
      new_call, " is better than ", orig_call, ". ",
      "Note that it's always preferable to save the output of order() for the same variable ",
      "as a local variable than to re-compute it."
    )
  }

  get_rev_sort_message <- function(rev_sort_calls) {
    na_last <- xml_find_chr_(
      rev_sort_calls,
      "string(expr[2]/SYMBOL_SUB[text() = 'na.last']/following-sibling::expr[1]/NUM_CONST)"
    )
    ifelse(
      na_last %in% c("TRUE", "FALSE", "NA"),
      sprintf(
        "Use sort(x, decreasing = TRUE, na.last = %s) instead of rev(sort(x, na.last = %s)).",
        c(`TRUE` = "FALSE", `FALSE` = "TRUE", `NA` = "NA")[na_last],
        na_last
      ),
      "Use sort(x, decreasing = TRUE) instead of rev(sort(x)). If present, `na.last` value needs to be flipped"
    )
  }

  Linter(linter_level = "expression", function(source_expression) {
    order_calls <- source_expression$xml_find_function_calls("order") |>
      xml_find_all_("parent::*/parent::*") |>
      strip_comments_from_subtree()

    order_expr <- xml_find_all_(order_calls, order_xpath)

    order_lints <- xml_nodes_to_lints(
      order_expr,
      source_expression = source_expression,
      lint_message = get_order_message(order_expr),
      type = "warning"
    )

    sort_calls <- source_expression$xml_find_function_calls("sort") |>
      xml_find_all_("parent::*/parent::*/parent::*") |>
      strip_comments_from_subtree()
    sorted_expr <- xml_find_all_(sort_calls, sorted_xpath)
    sorted_identical_expr <- xml_find_all_(sort_calls, sorted_identical_xpath)

    sorted_lints <- c(
      xml_nodes_to_lints(
        sorted_expr,
        source_expression = source_expression,
        lint_message = ifelse(
          xml_find_chr_(sorted_expr, "string(*[2])") == "==",
          "Use !is.unsorted(x) to test the sortedness of a vector.",
          "Use is.unsorted(x) to test the unsortedness of a vector."
        ),
        type = "warning"
      ),
      xml_nodes_to_lints(
        sorted_identical_expr,
        source_expression = source_expression,
        lint_message = ifelse(
          xml_find_lgl_(sorted_identical_expr, "boolean(preceding-sibling::OP-EXCLAMATION)"),
          "Use is.unsorted(x) to test the unsortedness of a vector.",
          "Use !is.unsorted(x) to test the sortedness of a vector."
        ),
        type = "warning"
      )
    )

    rev_sort_calls <- xml_find_all_(sort_calls, "expr[1][expr[1]/SYMBOL_FUNCTION_CALL[text() = 'rev']]")
    rev_sort_lints <- xml_nodes_to_lints(
      rev_sort_calls,
      source_expression = source_expression,
      lint_message = get_rev_sort_message(rev_sort_calls),
      type = "warning"
    )

    c(order_lints, sorted_lints, rev_sort_lints)
  })
}
