#' Block usage of `ifelse()` where `pmin()` or `pmax()` is more appropriate
#'
#' `ifelse(x > M, M, x)` is the same as `pmin(x, M)`, but harder
#'   to read and requires several passes over the vector.
#'
#' The same goes for other similar ways to censor a vector, e.g.
#'   `ifelse(x <= M, x, M)` is `pmin(x, M)`,
#'   `ifelse(x < m, m, x)` is `pmax(x, m)`, and
#'   `ifelse(x >= m, x, m)` is `pmax(x, m)`.
#'
#' @examples
#' # will produce lints
#' lint(
#'   text = "ifelse(5:1 < pi, 5:1, pi)",
#'   linters = ifelse_censor_linter()
#' )
#'
#' lint(
#'   text = "ifelse(x > 0, x, 0)",
#'   linters = ifelse_censor_linter()
#' )
#'
#' # okay
#' lint(
#'   text = "pmin(5:1, pi)",
#'   linters = ifelse_censor_linter()
#' )
#'
#' lint(
#'   text = "pmax(x, 0)",
#'   linters = ifelse_censor_linter()
#' )
#'
#' @evalRd rd_tags("ifelse_censor_linter")
#' @seealso [linters] for a complete list of linters available in lintr.
#' @export
ifelse_censor_linter <- function() {
  unwrap_parens <- function(xp) {
    sprintf("(%1$s | %1$s[*[1][self::OP-LEFT-PAREN]]/expr)", xp)
  }
  expr1 <- unwrap_parens("expr[1]")
  expr2 <- unwrap_parens("expr[2]")
  branch <- unwrap_parens("following-sibling::expr")
  first_branch <- unwrap_parens("following-sibling::expr[1]")

  xpath <- glue("
  self::*[expr[
    (LT or GT or LE or GE)
    and {expr1} = {branch}
    and {expr2} = {branch}
  ]]")
  match_first_xpath <- glue("boolean(expr[2][{expr1} = {first_branch}])")

  get_lint_message <- function(bad_expr) {
    matched_call <- xp_call_name(bad_expr)
    operator <- xml_find_chr_(bad_expr, "string(expr[2]/*[2])")
    match_first <- xml_find_lgl_(bad_expr, match_first_xpath)
    optimizer <- ifelse((operator %in% c("<", "<=")) == match_first, "pmin", "pmax")
    first_var <- rep_len("x", length(match_first))
    second_var <- rep_len("y", length(match_first))
    first_var[!match_first] <- "y"
    second_var[!match_first] <- "x"
    sprintf(
      "%s(x, y) is preferable to %s(x %s y, %s, %s).",
      optimizer, matched_call, operator, first_var, second_var
    )
  }

  Linter(linter_level = "expression", function(source_expression) {
    # nolint next: undesirable_function_name_linter.
    ifelse_calls <- xml_parent(source_expression$xml_find_function_calls(ifelse_funs))
    ifelse_calls <- strip_comments_from_subtree(ifelse_calls)
    bad_expr <- xml_find_all_(ifelse_calls, xpath)

    xml_nodes_to_lints(
      bad_expr,
      source_expression = source_expression,
      lint_message = get_lint_message(bad_expr),
      type = "warning"
    )
  })
}
