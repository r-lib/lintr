#' Block usage of anonymous functions in iteration functions when unnecessary
#'
#' Using an anonymous function in, e.g., [lapply()] is not always necessary,
#'   e.g. `lapply(DF, sum)` is the same as `lapply(DF, function(x) sum(x))` and
#'   the former is more readable.
#'
#' Cases like `lapply(x, \(xi) grep("ptn", xi))` are excluded because, though
#'   the anonymous function _can_ be avoided, doing so is not always more
#'   readable.
#'
#' @param allow_comparison Logical, default `FALSE`. If `TRUE`, lambdas like
#'   `function(x) foo(x) == 2`, where `foo` can be extracted to the "mapping"
#'   function and `==` vectorized instead of called repeatedly, are linted.
#'
#' @examples
#' # will produce lints
#' lint(
#'   text = "lapply(list(1:3, 2:4), function(xi) sum(xi))",
#'   linters = unnecessary_lambda_linter()
#' )
#'
#' lint(
#'   text = "sapply(x, function(xi) xi == 2)",
#'   linters = unnecessary_lambda_linter()
#' )
#'
#' lint(
#'   text = "sapply(x, function(xi) sum(xi) > 0)",
#'   linters = unnecessary_lambda_linter()
#' )
#'
#' # okay
#' lint(
#'   text = "lapply(list(1:3, 2:4), sum)",
#'   linters = unnecessary_lambda_linter()
#' )
#'
#' lint(
#'   text = 'lapply(x, function(xi) grep("ptn", xi))',
#'   linters = unnecessary_lambda_linter()
#' )
#'
#' lint(
#'   text = "lapply(x, function(xi) data.frame(col = xi))",
#'   linters = unnecessary_lambda_linter()
#' )
#'
#' lint(
#'   text = "sapply(x, function(xi) xi == 2)",
#'   linters = unnecessary_lambda_linter(allow_comparison = TRUE)
#' )
#'
#' lint(
#'   text = "sapply(x, function(xi) sum(xi) > 0)",
#'   linters = unnecessary_lambda_linter(allow_comparison = TRUE)
#' )
#'
#' lint(
#'   text = "sapply(x, function(xi) sum(abs(xi)) > 10)",
#'   linters = unnecessary_lambda_linter()
#' )
#'
#' lint(
#'   text = "sapply(x, sum) > 0",
#'   linters = unnecessary_lambda_linter()
#' )
#'
#' @evalRd rd_tags("unnecessary_lambda_linter")
#' @seealso [linters] for a complete list of linters available in lintr.
#' @export
unnecessary_lambda_linter <- function(allow_comparison = FALSE) {
  # include any base function like those where FUN is an argument
  #   and ... follows positionally directly afterwards (with ...
  #   being passed on to FUN). That excludes functions like
  #   Filter/Reduce (which don't accept ...), as well as functions
  #   like sweep() (where check.margin comes between FUN and ...,
  #   and thus would need to be supplied in order to replicate
  #   positional arguments). Technically, these latter could
  #   be part of the linter logic (e.g., detect if the anonymous
  #   call is using positional or keyword arguments -- we can
  #   throw a lint for sweep() lambdas where the following arguments
  #   are all named) but for now it seems like overkill.
  apply_funs <- c(
    "lapply", "sapply", "vapply", "apply",
    "tapply", "rapply", "eapply", "dendrapply",
    "mapply", "by", "outer",
    "mclapply", "mcmapply", "parApply", "parCapply", "parLapply",
    "parLapplyLB", "parRapply", "parSapply", "parSapplyLB", "pvec",
    purrr_mappers
  )

  # OP-PLUS: condition for complex literal, e.g. 0+2i.
  # NB: this includes 0+3 and TRUE+FALSE, which are also fine.
  inner_comparison_xpath <- glue("
  parent::expr
    /expr[FUNCTION or OP-LAMBDA]
    /expr[
      ({ xp_or(infix_metadata$xml_tag[infix_metadata$comparator]) })
      and expr[
        expr/SYMBOL_FUNCTION_CALL
        and expr/SYMBOL
      ]
      and expr[
        NUM_CONST
        or STR_CONST
        or (OP-PLUS and count(expr/NUM_CONST) = 2)
      ]
    ]
  ")

  # outline:
  #   1. match one of the identified mappers
  #   2. match an anonymous function that can be "symbol-ized"
  #     a. it has at least one formal argument and no default values
  #     b. the function is a single call
  #     c. that call's leading arguments are just the function arguments (SYMBOLs) in order
  #       - the first argument must be passed positionally; subsequent arguments must match
  #         how they are passed in the outer call (positional or by matching keyword)
  #     d. the function arguments don't appear elsewhere in the call
  unary_op <- infix_metadata$xml_tag[infix_metadata$unary]
  default_fun_xpath <- glue("
  following-sibling::expr[
    (FUNCTION or OP-LAMBDA)
    and SYMBOL_FORMALS
    and not(EQ_FORMALS)
    and count(../expr) - 2 + count(../preceding-sibling::*[self::PIPE or self::SPECIAL]) >=
      count(SYMBOL_FORMALS[text() != '...'])
  ]
    /expr[last()][
      count(.//SYMBOL_FUNCTION_CALL[text() != 'return']) = 1
      and not(
        ({ xp_or(unary_op) })
        or (
          *[not(self::COMMENT)][1][self::OP-LEFT-PAREN or self::OP-LEFT-BRACE]
          and expr[{ xp_or(unary_op) }]
        )
      )
      and preceding-sibling::SYMBOL_FORMALS[last()] =
        .//expr[
          position() = 2
          and preceding-sibling::expr/SYMBOL_FUNCTION_CALL
          and not(preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB])
          and not(parent::expr[
            preceding-sibling::expr[not(SYMBOL_FUNCTION_CALL)]
            or following-sibling::*[not(
              self::OP-RIGHT-PAREN
              or self::OP-RIGHT-BRACE
              or self::COMMENT
            )]
          ])
        ]/SYMBOL
    ]
    /parent::expr
  ")

  # purrr-style inline formulas-as-functions, e.g. ~foo(.x)
  # logic is basically the same as that above, except we need
  #   1. a formula (OP-TILDE)
  #   2. the lone argument marker `.x` or `.`
  purrr_symbol <- "SYMBOL[text() = '.x' or text() = '.']"
  purrr_fun_xpath <- glue("
  following-sibling::expr[
    OP-TILDE
    and expr
      /OP-LEFT-PAREN
      /following-sibling::expr[1][
        not(preceding-sibling::*[not(self::COMMENT)][2][self::SYMBOL_SUB])
      ]
      /{purrr_symbol}
    and not(expr/OP-LEFT-PAREN/following-sibling::expr[position() > 1]//{purrr_symbol})
  ]")

  # path to calling function symbol from the matched expressions
  fun_xpath <- "string(parent::expr/expr/SYMBOL_FUNCTION_CALL)"
  # path to the symbol of the simpler function that avoids a lambda
  symbol_xpath <- "string(expr[last()]//expr[SYMBOL_FUNCTION_CALL[text() != 'return']])"

  has_matching_formals <- function(fun_expr) {
    formal_args <- get_r_string(xml_find_all_(fun_expr, "SYMBOL_FORMALS"))
    n_formals <- length(formal_args)
    all_body_syms <- get_r_string(xml_find_all_(fun_expr, "expr[last()]//SYMBOL"))
    if (sum(all_body_syms %in% formal_args) != n_formals) {
      return(FALSE)
    }
    if (n_formals == 1L) {
      return(TRUE)
    }
    inner_call <- xml_find_first_(
      fun_expr,
      "expr[last()]/descendant-or-self::expr[expr[1]/SYMBOL_FUNCTION_CALL[text() != 'return']]"
    )
    first_k <- head(xml_find_all_(inner_call, "expr[position() > 1]"), n_formals)
    arg_syms <- get_r_string(first_k, "SYMBOL")
    if (!identical(arg_syms, formal_args)) {
      return(FALSE)
    }
    inner_kw <- get_r_string(
      first_k,
      "preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB]/preceding-sibling::*[not(self::COMMENT)][1]"
    )
    outer_kw <- get_r_string(xml_find_all_(fun_expr, "parent::expr/SYMBOL_SUB"))
    identical(inner_kw, outer_kw[match(formal_args, outer_kw)])
  }

  Linter(linter_level = "expression", function(source_expression) {
    default_calls <- source_expression$xml_find_function_calls(apply_funs)
    default_fun_expr <- xml_find_all_(default_calls, default_fun_xpath)
    default_fun_expr <- default_fun_expr[vapply(default_fun_expr, has_matching_formals, logical(1L))]

    # TODO(#2478): Give a specific recommendation in the message.
    default_fun_lints <- xml_nodes_to_lints(
      default_fun_expr,
      source_expression = source_expression,
      lint_message = {
        default_call_fun <- xml_find_chr_(default_fun_expr, fun_xpath)
        default_symbol <- xml_find_chr_(default_fun_expr, symbol_xpath)
        paste0(
          "Pass ", default_symbol, " directly as a symbol to ", default_call_fun, "() ",
          "instead of wrapping it in an unnecessary anonymous function. ",
          "For example, prefer lapply(DF, sum) to lapply(DF, function(x) sum(x))."
        )
      },
      type = "warning"
    )

    inner_comparison_lints <- NULL
    if (!allow_comparison) {
      sapply_vapply_calls <- source_expression$xml_find_function_calls(c("sapply", "vapply"))
      inner_comparison_expr <- xml_find_all_(sapply_vapply_calls, inner_comparison_xpath)

      inner_comparison_lints <- xml_nodes_to_lints(
        inner_comparison_expr,
        source_expression = source_expression,
        lint_message = {
          mapper <- xml_find_chr_(
            inner_comparison_expr,
            "string(parent::expr/parent::expr/expr/SYMBOL_FUNCTION_CALL)"
          )
          fun_value <- ifelse(mapper == "sapply", "", ", FUN.VALUE = <intermediate>")
          inner_fun <- xml_find_chr_(inner_comparison_expr, "string(expr/expr/SYMBOL_FUNCTION_CALL)")
          comparator <- xml_find_chr_(inner_comparison_expr, "string(*[not(self::expr or self::COMMENT)])")
          to_compare <- xml_find_chr_(
            strip_comments_from_subtree(inner_comparison_expr),
            "string(expr[not(expr/SYMBOL_FUNCTION_CALL)])"
          )
          sprintf(
            paste(
              "Compare to a constant after calling %1$s() to get the full benefits of vectorization.",
              "Prefer %1$s(x, %3$s%2$s) %4$s %5$s over %1$s(x, function(xi) %3$s(xi) %4$s %5$s, logical(1L))."
            ),
            mapper, fun_value, inner_fun, comparator, to_compare
          )
        },
        type = "warning"
      )
    }

    purrr_calls <- source_expression$xml_find_function_calls(purrr_mappers)
    purrr_fun_expr <- xml_find_all_(purrr_calls, purrr_fun_xpath)

    purrr_fun_lints <- xml_nodes_to_lints(
      purrr_fun_expr,
      source_expression = source_expression,
      lint_message = {
        purrr_call_fun <- xml_find_chr_(purrr_fun_expr, fun_xpath)
        purrr_symbol <- xml_find_chr_(purrr_fun_expr, symbol_xpath)
        paste0(
          "Pass ", purrr_symbol, " directly as a symbol to ", purrr_call_fun, "() ",
          "instead of wrapping it in an unnecessary anonymous function. ",
          "For example, prefer purrr::map(DF, sum) to purrr::map(DF, ~sum(.x))."
        )
      },
      type = "warning"
    )

    c(default_fun_lints, inner_comparison_lints, purrr_fun_lints)
  })
}
