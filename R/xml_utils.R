# utils for working with XML

#' str2lang, but for xml children.
#'
#' [xml2::xml_text()] collapses whitespace across tokens and lines, breaking
#'   keyword separation (e.g., `else`, #2131), comments (#1919), and multi-line
#'   blocks (#3257). Reconstructing from leaf tokens while restoring newlines
#'   between tokens on different lines (except before `ELSE`) avoids both
#'   container-node duplication (`<equal_assign>`, `<forcond>`, `<exprlist>`)
#'   and collapsed multi-line statements.
#'
#' @noRd
xml2lang <- function(x) {
  leaves <- xml_find_all_(x, "descendant-or-self::*[not(*) and not(self::COMMENT)]")
  line1 <- as.integer(xml_attr_(leaves, "line1"))
  line2 <- as.integer(xml_attr_(leaves, "line2"))
  sep <- ifelse(
    line1[-1L] <= line2[-length(leaves)] | xml_name_(leaves[-1L]) == "ELSE",
    " ",
    "\n"
  )
  str2lang(paste0(xml_text(leaves), c(sep, ""), collapse = ""))
}

# TODO(r-lib/xml2#341): Use xml_clone() instead.
clone_xml_ <- function(x) {
  tmp_doc <- tempfile()
  on.exit(unlink(tmp_doc))

  doc <- xml2::xml_new_root("root")
  for (ii in seq_along(x)) {
    xml2::write_xml(x[[ii]], tmp_doc)
    xml2::xml_add_child(doc, xml2::read_xml(tmp_doc))
  }
  xml_find_all_(doc, "*")
}

# caveat: whether this is a copy or not is inconsistent. assume the output is read-only!
strip_comments_from_subtree <- function(expr) {
  if (length(expr) == 0L || !any(xml_find_lgl_(expr, "boolean(.//COMMENT)"))) {
    return(expr)
  }
  expr <- clone_xml_(expr)
  for (comment in xml_find_all_(expr, ".//COMMENT")) xml2::xml_remove(comment)
  expr
}

safe_parse_to_xml <- function(parsed_content) {
  if (is.null(parsed_content)) {
    return(xml_missing())
  }
  tryCatch(
    xml2::read_xml(xmlparsedata::xml_parse_data(parsed_content)),
    # use xml_missing so that code doesn't always need to condition on XML existing
    error = \(e) xml_missing()
  )
}

#' XPath for identifying simple `(expr)` paren-wrapped expressions.
#'
#' These must sometimes be distinguished from other uses of `OP-LEFT-PAREN`,
#'   namely `foo(expr)` function calls (`foo` is itself an `expr`) and
#'   lambdas (where the first node is instead `FUNCTION` or `OP-LAMBDA`).
#' @noRd
is_paren_expr_xpath <- "
  boolean(self::expr[
    *[not(self::COMMENT)][1][self::OP-LEFT-PAREN]
    and count(expr) = 1
    and count(*[not(self::COMMENT)]) = 3
  ])
"

#' Strip out nested `(((((...)))))` to get to the actual expression.
#' @noRd
unwrap_parens <- function(node) {
  while (xml_find_lgl_(node, is_paren_expr_xpath)) {
    node <- xml_find_first_(node, "expr")
  }
  node
}

is_node <- function(xml) inherits(xml, "xml_node")
is_nodeset <- function(xml) inherits(xml, "xml_nodeset")
is_nodeset_like <- function(xml) {
  is_nodeset(xml) ||
    (is.list(xml) && all(vapply(xml, is_node, logical(1L))))
}

# TODO(r-lib/xml2#327): Remove this workaround if upstream bottleneck is resolved.
# nolint start: undesirable_function_name_linter.
# placeholder xml_ns() object to skip this call on xml2 invocations
empty_namespace <- character()
names(empty_namespace) <- character()
class(empty_namespace) <- "xml_namespace"

# placeholder empty xml_nodeset objects to avoid xml2 S3 dispatch and allocation on empty inputs
empty_nodeset <- empty_named_nodeset <- list()
class(empty_nodeset) <- class(empty_named_nodeset) <- "xml_nodeset"
names(empty_named_nodeset) <- character()

# Only xml_find_all_() short-circuits empty inputs: ~50 linters chain xml_find_function_calls() into xml_find_all_(),
#   making it the primary empty-nodeset hot path. Empty hits in xml_find_{first,chr,num,lgl}_() overwhelmingly come
#   from eager lint_message construction and are better avoided via lazy evaluation in xml_nodes_to_lints();
#   xml_attr_() and xml_name_() are already cheaper in {xml2} than an R-level guard.
xml_find_all_ <- function(x, xpath, ns = empty_namespace, ...) {
  if (length(x) == 0L) {
    return(empty_nodeset)
  }
  xml_find_all(x, xpath, ns = ns, ...)
}

xml_find_first_ <- function(x, xpath, ns = empty_namespace) {
  xml_find_first(x, xpath, ns = ns)
}

xml_find_chr_ <- function(x, xpath, ns = empty_namespace) {
  xml_find_chr(x, xpath, ns = ns)
}

xml_find_num_ <- function(x, xpath, ns = empty_namespace) {
  xml_find_num(x, xpath, ns = ns)
}

xml_find_lgl_ <- function(x, xpath, ns = empty_namespace) {
  xml_find_lgl(x, xpath, ns = ns)
}

xml_attr_ <- function(x, attr, ns = empty_namespace, default = NA_character_) {
  xml_attr(x, attr, ns = ns, default = default)
}

xml_attrs_ <- function(x, ns = empty_namespace) {
  xml_attrs(x, ns = ns)
}

xml_child_ <- function(x, search = 1L, ns = empty_namespace) {
  xml_child(x, search = search, ns = ns)
}

xml_name_ <- function(x, ns = empty_namespace) {
  xml_name(x, ns = ns)
}
# nolint end: undesirable_function_name_linter.
