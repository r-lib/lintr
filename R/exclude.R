#' Exclude lines or files from linting
#'
#' @param lints that need to be filtered.
#' @param exclusions manually specified exclusions
#' @param linter_names character vector of names of the active linters, used for parsing inline exclusions.
#' @param logical_filenames Optional named list mapping normalized filenames to character vectors of
#'   candidate logical (pre-symlink) paths.
#' @param ... additional arguments passed to [parse_exclusions()]
#' @eval c(
#'   # we use @eval for the details section to avoid a literal nolint exclusion tag with non-existing linter names
#'   # those produce a warning from [parse_exclusions()] otherwise. See #1219 for details.
#'   "@details",
#'   "Exclusions can be specified in three different ways.",
#'   "",
#'   "1. Single line in the source file. default: `# nolint`, possibly followed by a listing of linters to exclude.",
#'   "   If the listing is missing, all linters are excluded on that line. The default listing format is",
#'   paste(
#'     "   `#",
#'     "nolint: linter_name, linter2_name.`. There may not be anything between the colon and the line exclusion tag"
#'   ),
#'   "   and the listing must be terminated with a full stop (`.`) for the linter list to be respected.",
#'   "2. Line range in the source file. default: `# nolint start`, `# nolint end`. `# nolint start` accepts linter",
#'   "   lists in the same form as `# nolint`.",
#'   "3. Exclusions parameter, a list with named and/or unnamed entries. ",
#'   "   Outer elements have the following characteristics:",
#'   "   1. Unnamed elements specify filenames or directories.",
#'   "   2. Named elements are a vector or list of line numbers, with `Inf` indicating 'all lines'.",
#'   "      The name gives a path relative to the config.",
#'   "      1. Unnamed elements denote exclusion of all linters in the given path or directory.",
#'   "      2. Named elements, where the name specifies a linter, denote exclusion for that linter.",
#'   "   For convenience, a vector can be used in place of a list whenever it would not introduce ambiguity, e.g.",
#'   "   a character vector of files to exclude or a vector of lines to exclude.",
#'   "",
#'   "   Note also that:",
#'   "   1. Paths support glob patterns: `*` matches within a single path segment, `?` matches a single character",
#'   "      within a path segment, `[...]` matches character classes, and `**` matches zero or more directories",
#'   "      recursively. Patterns are anchored to the config file directory (or the package root / `path` /",
#'   "      working directory when supplied directly).",
#'   "   2. Directory paths (and globs matching directories) apply to all files beneath them, including for",
#'   "      linter-specific or line-specific exclusions. When multiple exclusion rules match the same file,",
#'   "      their exclusions are unioned.",
#'   "   3. For `exclusions` provided _via_ a config file, all paths are taken as",
#'   "      relative _to the config file itself_, not the path where `lint()` is run.",
#'   NULL
#' )
#'
#' @keywords internal
exclude <- function(lints, exclusions = settings$exclusions, linter_names = NULL, logical_filenames = NULL, ...) {
  if (length(lints) <= 0L) {
    return(lints)
  }

  lint_df <- as.data.frame(lints)

  filenames <- unique(lint_df$filename)
  source_exclusions <- lapply(filenames, parse_exclusions, linter_names = linter_names, ...)
  names(source_exclusions) <- filenames

  # Source exclusions use already-normalized paths from source_expression$filename.
  config_exclusions <- normalize_exclusions(exclusions)
  matched_config <- match_exclusions(filenames, config_exclusions, logical_filenames = logical_filenames)
  exclusions <- c(source_exclusions, matched_config) |>
    remove_file_duplicates() |>
    remove_linter_duplicates() |>
    remove_line_duplicates()
  to_exclude <- vapply(
    seq_len(nrow(lint_df)),
    function(i) {
      filename <- lint_df$filename[i]
      filename %in% names(exclusions) &&
        is_excluded(lint_df$line_number[i], lint_df$linter[i], exclusions[[filename]])
    },
    logical(1L)
  )

  if (any(to_exclude)) {
    lints <- lints[!to_exclude]
  }

  lints
}

is_excluded <- function(line_number, linter, file_exclusion) {
  excluded_lines <- unlist(file_exclusion[names2(file_exclusion) %in% c("", linter)])
  Inf %in% excluded_lines || line_number %in% excluded_lines
}

is_excluded_file <- function(file_exclusion) {
  any(vapply(
    file_exclusion[!nzchar(names2(file_exclusion))],
    \(full_exclusion) Inf %in% full_exclusion,
    logical(1L)
  ))
}

line_info <- function(line_numbers, type = c("start", "end")) {
  type <- match.arg(type)
  range_word <- paste0("range ", type, if (length(line_numbers) != 1L) "s")
  n <- length(line_numbers)
  if (n == 0L) {
    paste("0", range_word)
  } else if (n == 1L) {
    paste0("1 ", range_word, " (line ", line_numbers, ")")
  } else {
    paste0(n, " ", range_word, " (lines ", toString(line_numbers), ")")
  }
}

#' read a source file and parse all the excluded lines from it
#'
#' @param file R source file
#' @param exclude Regular expression used to mark lines to exclude.
#' @param exclude_next Regular expression used to mark lines immediately preceding excluded lines.
#' @param exclude_start Regular expression used to mark the start of an excluded range.
#' @param exclude_end Regular expression used to mark the end of an excluded range.
#' @param exclude_linter Regular expression used to capture a list of to-be-excluded linters immediately following a
#' `exclude` or `exclude_start` marker.
#' @param exclude_linter_sep Regular expression used to split a linter list into individual linter names for exclusion.
#' @param lines A character vector of the content lines of `file`.
#' @param linter_names Names of active linters.
#'
#' @return A possibly named list of excluded lines, possibly for specific linters.
#' @keywords internal
parse_exclusions <- function(file,
                             exclude = settings$exclude,
                             exclude_next = settings$exclude_next,
                             exclude_start = settings$exclude_start,
                             exclude_end = settings$exclude_end,
                             exclude_linter = settings$exclude_linter,
                             exclude_linter_sep = settings$exclude_linter_sep,
                             lines = NULL,
                             linter_names = NULL) {
  lines <- lines %||% ensure_utf8(read_lines(file), settings$encoding)

  exclusions <- list()

  if (is_tainted(lines)) {
    # Invalid encoding. Don't parse exclusions.
    return(list())
  }

  start_locations <- re_matches_locations(lines, exclude_start)[, "end"] + 1L
  end_locations <- re_matches_locations(lines, exclude_end)[, "start"]
  starts <- which(!is.na(start_locations))
  ends <- which(!is.na(end_locations))

  if (length(starts) > 0L) {
    if (length(starts) != length(ends)) {
      starts_msg <- line_info(starts, type = "start") # nolint: object_usage_linter. TODO(#2252).
      ends_msg <- line_info(ends, type = "end") # nolint: object_usage_linter. TODO(#2252).
      cli_abort(c(
        i = "Equal number of line starts and ends expected for exclusion from linting.",
        x = "{.file {file}} has {.strong {starts_msg}} and {.strong {ends_msg}}."
      ))
    }

    for (i in seq_along(starts)) {
      excluded_lines <- seq(starts[i], ends[i])
      linters_string <- substring(lines[starts[i]], start_locations[starts[i]])
      linters_string <- re_matches(linters_string, exclude_linter)[, 1L]

      exclusions <- add_exclusions(exclusions, excluded_lines, linters_string, exclude_linter_sep, linter_names)
    }
  }

  next_locations <- re_matches_locations(lines, exclude_next)[, "end"] + 1L
  nexts <- which(!is.na(next_locations))

  nolint_locations <- re_matches_locations(lines, exclude)[, "end"] + 1L
  nolints <- which(!is.na(nolint_locations))

  # Disregard nolint tags if they also match nolint next / start / end
  nolints <- setdiff(nolints, c(nexts, starts, ends))

  for (nolint in nolints) {
    linters_string <- get_linters_string(lines[nolint], nolint_locations[nolint], exclude_linter)
    exclusions <- add_exclusions(exclusions, nolint, linters_string, exclude_linter_sep, linter_names)
  }
  for (nextt in nexts) {
    linters_string <- get_linters_string(lines[nextt], next_locations[nextt], exclude_linter)
    exclusions <- add_exclusions(exclusions, nextt + 1L, linters_string, exclude_linter_sep, linter_names)
  }

  exclusions[] <- lapply(exclusions, \(lines) sort(unique(lines)))

  exclusions
}

get_linters_string <- function(line, loc, exclude_linter) {
  linters_string <- substring(line, loc)
  re_matches(linters_string, exclude_linter)[, 1L]
}

add_excluded_lines <- function(exclusions, excluded_lines, excluded_linters) {
  for (linter in excluded_linters) {
    if (linter %in% names2(exclusions)) {
      i <- which(names2(exclusions) %in% linter)
      exclusions[[i]] <- c(exclusions[[i]], excluded_lines)
    } else {
      exclusions <- c(exclusions, list(excluded_lines))
      if (nzchar(linter)) {
        if (is.null(names(exclusions))) {
          # Repair names if linter == "" is the first exclusion added.
          names(exclusions) <- ""
        }
        names(exclusions)[length(exclusions)] <- linter
      }
    }
  }

  exclusions
}

add_exclusions <- function(exclusions, lines, linters_string, exclude_linter_sep, linter_names) {
  # No match for linter list: Add to global excludes
  if (is.na(linters_string)) {
    exclusions <- add_excluded_lines(exclusions, lines, "")
  } else {
    # Matched a linter list: only add excluded lines for the listed linters.
    excluded_linters <- strsplit(linters_string, exclude_linter_sep)[[1L]]
    if (!is.null(linter_names)) {
      idxs <- pmatch(excluded_linters, linter_names, duplicates.ok = TRUE)
      matched <- !is.na(idxs)
      if (!all(matched)) {
        bad <- excluded_linters[!matched] # nolint: object_usage_linter. TODO(#2252).
        cli_warn(c(
          x = "Could not find linter{?s} named {.field {bad}} in the list of active linters.",
          i = "Make sure the linter is uniquely identified by the given name or prefix."
        ))
      }
      excluded_linters[matched] <- linter_names[idxs[matched]]
    }
    exclusions <- add_excluded_lines(exclusions, lines, excluded_linters)
  }
  exclusions
}

#' Normalize lint exclusions
#'
#' @param x Exclusion specification
#'  - A character vector of filenames, directories, or glob patterns relative to `root`.
#'    Supports `*`, `?`, `[...]`, and recursive `**` globstar anchored to `root`.
#'  - A named list of integers specifying lines to be excluded per file or pattern.
#'  - A named list of named lists specifying linters and lines to be excluded for the linters per file or pattern.
#' @param root Character vector of base directories for relative filename resolution.
#'
#' @return A `lintr_exclusions` list of compiled exclusion rules, each containing a literal canonical `base` path,
#'   an optional relative PCRE `regex` (`NULL` for static paths), a `dir_only` flag, and the per-file exclusion `value`.
#'
#' @keywords internal
normalize_exclusions <- function(x, root = getwd()) {
  if (inherits(x, "lintr_exclusions")) {
    return(x)
  }
  if (is.null(x) || length(x) <= 0L) {
    return(new_exclusions(list()))
  }

  x <- remove_empty(validate_and_coerce_exclusions(as.list(x)))
  if (length(x) == 0L) {
    return(new_exclusions(list()))
  }

  new_exclusions(compile_exclusions_list(x, root))
}

compile_exclusions_list <- function(x, root) {
  raw_paths <- names(x)
  is_abs <- vapply(
    gsub("\\", "/", raw_paths, fixed = TRUE),
    \(p) !is.null(expand_tilde_path(p)) || is_rooted_path(p),
    logical(1L),
    USE.NAMES = FALSE
  )
  norm_roots <- NULL
  if (!all(is_abs)) {
    norm_roots <- unique(vapply(root, normalize_existing_prefix, character(1L), USE.NAMES = FALSE))
  }

  unlist(
    lapply(seq_along(x), function(i) {
      entry_roots <- if (is_abs[i]) list(NULL) else as.list(norm_roots)
      lapply(entry_roots, \(r) compile_exclusion_rule(raw_paths[i], x[[i]], norm_root = r))
    }),
    recursive = FALSE,
    use.names = FALSE
  )
}

new_exclusions <- function(rules) {
  class(rules) <- "lintr_exclusions"
  rules
}

combine_exclusions <- function(exclusions, root, existing = NULL) {
  rules <- normalize_exclusions(exclusions, root = root)
  if (length(existing) == 0L) {
    return(rules)
  }
  existing_rules <- normalize_exclusions(existing, root = root)
  new_exclusions(c(unclass(rules), unclass(existing_rules)))
}

validate_and_coerce_exclusions <- function(x) {
  if (anyNA(names(x))) {
    cli_abort(c(
      i = "Exclusion names must not contain {.code NA}.",
      x = "Items at the following indices have {.code NA} names: {.val {which(is.na(names(x)))}}."
    ))
  }

  unnamed <- !nzchar(names2(x))
  if (any(unnamed)) {
    bad <- vapply(
      seq_along(x),
      function(i) {
        unnamed[i] && (!is.character(x[[i]]) || length(x[[i]]) != 1L || is.na(x[[i]]))
      },
      logical(1L)
    )

    if (any(bad)) {
      cli_abort(c(
        i = "Full file exclusions must be {.cls character} vectors of length 1.",
        x = "Items at the following indices are not: {.val {which(bad)}}."
      ))
    }
    # Normalize unnamed entries to list(<filename> = list(Inf), ...)
    names(x)[unnamed] <- x[unnamed]
    x[unnamed] <- rep_len(list(list(Inf)), sum(unnamed))
  }

  full_line_exclusions <- !vapply(x, is.list, logical(1L))

  if (any(full_line_exclusions)) {
    # must be integer or numeric vectors
    are_numeric <- vapply(x, is.numeric, logical(1L))
    bad <- full_line_exclusions & !are_numeric

    if (any(bad)) {
      cli_abort(c(
        i = "Full line exclusions must be {.cls numeric} or {.cls integer} vectors.",
        x = "Items at the following indices are not: {.val {which(bad)}}."
      ))
    }

    # Normalize list(<filename> = c(<lines>)) to
    # list(<filename> = list(c(<lines>)))
    x[full_line_exclusions] <- lapply(x[full_line_exclusions], list)
  }

  x
}

root_prefix_regex <- "^(?://(?!/)|[A-Za-z]:/|/+)"

has_glob_meta <- function(x) {
  grepl("[*?[]", x, perl = TRUE)
}

is_rooted_path <- function(path) {
  grepl(root_prefix_regex, path, perl = TRUE)
}

join_path <- function(base, tail) {
  sep <- ifelse(endsWith(base, "/"), "", "/")
  paste0(base, sep, tail)
}

is_fs_absolute_path <- function(path) {
  vapply(
    gsub("\\", "/", path, fixed = TRUE),
    \(p) !is.null(expand_tilde_path(p)) || is_rooted_path(p),
    logical(1L),
    USE.NAMES = FALSE
  )
}

# Split an absolute forward-slash path into its root prefix ("/", "//", or "C:/") and remainder.
split_path_root <- function(path) {
  m <- regexpr(root_prefix_regex, path, perl = TRUE)
  prefix_len <- attr(m, "match.length", exact = TRUE)
  prefix <- substr(path, 1L, prefix_len)
  if (startsWith(prefix, "///")) {
    prefix <- "/"
  }
  list(
    prefix = prefix,
    rest = substring(path, prefix_len + 1L)
  )
}

# Expand a leading "~" / "~user" prefix into list(anchor, rel), or NULL if literal/unexpanded.
expand_tilde_path <- function(path) {
  if (!startsWith(path, "~")) {
    return(NULL)
  }
  tilde_head <- sub("/.*$", "", path)
  # On Windows, R_ExpandFileName() expands '~' + any non-alpha char (e.g. '~*.R', '~1.R');
  # only allow exact '~' on Windows, and never expand wildcards in the tilde head.
  if (has_glob_meta(tilde_head) || (.Platform$OS.type == "windows" && tilde_head != "~")) {
    return(NULL)
  }
  expanded_head <- gsub("\\", "/", path.expand(tilde_head), fixed = TRUE)
  if (identical(expanded_head, tilde_head)) {
    return(NULL)
  }
  anchor <- normalize_existing_prefix(expanded_head)
  rel <- sub("^/+", "", substring(path, nchar(tilde_head) + 1L), perl = TRUE)
  list(anchor = anchor, rel = rel)
}

collapse_dot_segments <- function(segs, stop_at_glob = FALSE) {
  segs <- segs[nzchar(segs) & segs != "."]
  out <- character()
  for (seg in segs) {
    if (seg == "..") {
      if (length(out) == 0L) {
        next
      }
      top <- out[[length(out)]]
      if (top != ".." && (!stop_at_glob || !has_glob_meta(top))) {
        out <- out[-length(out)]
      } else {
        out <- c(out, seg)
      }
    } else {
      out <- c(out, seg)
    }
  }
  out
}

norm_existing_path <- function(path) {
  sub("(?<=[^/:])/+$", "", normalize_path(path, mustWork = TRUE), perl = TRUE)
}

root_path <- function(path) {
  path <- gsub("\\", "/", path, fixed = TRUE)
  tilde <- expand_tilde_path(path)
  if (!is.null(tilde)) {
    return(if (nzchar(tilde$rel)) join_path(tilde$anchor, tilde$rel) else tilde$anchor)
  }
  if (!is_rooted_path(path)) {
    return(join_path(norm_existing_path(getwd()), path))
  }
  path
}

# Resolve symlinks and short names on the deepest existing raw ancestor so virtual/non-existent
# paths (including symlink/.. traversals and macOS /var -> /private/var) match normalized patterns,
# while collapsing "." / ".." in non-existent tails and preserving UNC "//" roots.
normalize_existing_prefix <- function(path) {
  path <- root_path(path)
  if (file.exists(path)) {
    return(norm_existing_path(path))
  }
  parts <- split_path_root(path)
  raw_segs <- strsplit(parts$rest, "/", fixed = TRUE)[[1L]]
  raw_segs <- raw_segs[nzchar(raw_segs)]
  k <- length(raw_segs) - 1L
  while (k > 0L) {
    cand <- paste0(parts$prefix, paste(raw_segs[seq_len(k)], collapse = "/"))
    if (file.exists(cand)) {
      norm_cand <- norm_existing_path(cand)
      tail_segs <- raw_segs[(k + 1L):length(raw_segs)]
      joined <- join_path(norm_cand, paste(tail_segs, collapse = "/"))
      if (!any(tail_segs %in% c(".", ".."))) {
        return(joined)
      }
      return(normalize_existing_prefix(canonicalize_logical_path(joined)))
    }
    k <- k - 1L
  }
  segs <- collapse_dot_segments(raw_segs)
  paste0(parts$prefix, paste(segs, collapse = "/"))
}

canonicalize_logical_path <- function(path) {
  parts <- split_path_root(root_path(path))
  segs <- collapse_dot_segments(strsplit(parts$rest, "/", fixed = TRUE)[[1L]])
  paste0(parts$prefix, paste(segs, collapse = "/"))
}

# Collect intermediate ancestor-resolved candidate paths for multi-hop symlink chains
# (e.g., macOS /var -> /private/var combined with a symlinked file under renv/library/).
symlink_path_candidates <- function(logical_path) {
  parts <- split_path_root(logical_path)
  segs <- strsplit(parts$rest, "/", fixed = TRUE)[[1L]]
  segs <- segs[nzchar(segs)]
  cands <- logical_path
  for (k in seq_len(max(length(segs) - 1L, 0L))) {
    anc <- paste0(parts$prefix, paste(segs[seq_len(k)], collapse = "/"))
    if (file.exists(anc)) {
      cands <- c(cands, join_path(norm_existing_path(anc), paste(segs[(k + 1L):length(segs)], collapse = "/")))
    }
  }
  unique(cands)
}

compile_exclusion_rule <- function(raw_pat, value, norm_root = NULL) {
  pat <- gsub("\\", "/", raw_pat, fixed = TRUE)
  dir_only <- endsWith(pat, "/")
  tilde <- expand_tilde_path(pat)
  if (!is.null(tilde)) {
    anchor <- tilde$anchor
    rel <- tilde$rel
  } else if (is_rooted_path(pat)) {
    parts <- split_path_root(pat)
    anchor <- parts$prefix
    rel <- parts$rest
  } else {
    anchor <- norm_root
    rel <- pat
  }

  rel_segs <- strsplit(rel, "/", fixed = TRUE)[[1L]]
  rel_segs <- rel_segs[nzchar(rel_segs)]
  glob_idx <- which(has_glob_meta(rel_segs))
  static_end <- if (length(glob_idx) == 0L) length(rel_segs) else glob_idx[[1L]] - 1L

  if (static_end > 0L) {
    base <- normalize_existing_prefix(join_path(anchor, paste(rel_segs[seq_len(static_end)], collapse = "/")))
  } else {
    base <- anchor
  }

  if (static_end == length(rel_segs)) {
    return(list(base = base, regex = NULL, dir_only = dir_only || endsWith(base, "/"), value = value))
  }

  glob_segs <- collapse_dot_segments(rel_segs[(static_end + 1L):length(rel_segs)], stop_at_glob = TRUE)
  list(base = base, regex = compile_rel_glob(glob_segs, dir_only = dir_only), dir_only = dir_only, value = value)
}

glob_posix_rx <- "\\[(?::[^:]+:|\\.[^.]+\\.|=[^=]+=)\\]"
glob_char_class_rx <- paste0(
  "\\[[!^]?(?:\\](?:", glob_posix_rx, "|[^\\]])*|(?:", glob_posix_rx, "|[^\\]])+)\\]"
)
glob_token_rx <- paste0("\\*{2,}|\\*|\\?|", glob_char_class_rx)

convert_glob_token <- function(tok) {
  if (tok == "*") {
    return("[^/]*")
  }
  if (tok == "?") {
    return("[^/]")
  }
  if (startsWith(tok, "*")) {
    return(".*")
  }
  inner <- substr(tok, 2L, nchar(tok) - 1L)
  negated <- startsWith(inner, "!") || startsWith(inner, "^")
  if (negated) {
    inner <- substring(inner, 2L)
  }
  inner <- gsub("\\", "\\\\", inner, fixed = TRUE)
  if (negated) {
    regex <- paste0("(?!/)[^", inner, "]")
  } else {
    regex <- paste0("(?!/)[", inner, "]")
  }
  if (!is_valid_regex(regex)) {
    return(as.character(rex::escape(tok)))
  }
  regex
}

glob_segment_to_regex <- function(seg) {
  m <- gregexpr(glob_token_rx, seg, perl = TRUE)[[1L]]
  if (length(m) == 1L && m == -1L) {
    return(as.character(rex::escape(seg)))
  }
  tokens <- regmatches(seg, list(m))[[1L]]
  literals <- as.character(rex::escape(regmatches(seg, list(m), invert = TRUE)[[1L]]))
  converted <- vapply(tokens, convert_glob_token, character(1L), USE.NAMES = FALSE)
  paste0(literals, c(converted, ""), collapse = "")
}

compile_rel_glob <- function(glob_segs, dir_only = FALSE) {
  is_gs <- grepl("^\\*{2,}$", glob_segs, perl = TRUE)
  if (any(is_gs)) {
    keep <- !is_gs | c(TRUE, !is_gs[-length(is_gs)])
    glob_segs <- glob_segs[keep]
    is_gs <- is_gs[keep]
  }
  trailing_gs <- is_gs[length(is_gs)]
  if (trailing_gs) {
    glob_segs <- glob_segs[-length(glob_segs)]
    is_gs <- is_gs[-length(is_gs)]
  }
  if (length(glob_segs) == 0L) {
    return("^.*$")
  }
  parts <- vapply(glob_segs, glob_segment_to_regex, character(1L), USE.NAMES = FALSE)
  parts[is_gs] <- "(?:[^/]+/)*"
  seps <- c("", ifelse(is_gs[-length(is_gs)], "", "/"))
  suffix <- if (trailing_gs || dir_only) "/.*$" else "(?:/.*)?$"
  paste0("^", paste0(seps, parts, collapse = ""), suffix)
}

match_rule_paths <- function(rule, candidates, ignore_case = .Platform$OS.type == "windows") {
  base <- rule$base
  prefix <- if (endsWith(base, "/")) base else paste0(base, "/")
  cand_cmp <- candidates
  base_cmp <- base
  prefix_cmp <- prefix
  # nocov start
  if (ignore_case) {
    cand_cmp <- tolower(cand_cmp)
    base_cmp <- tolower(base_cmp)
    prefix_cmp <- tolower(prefix_cmp)
  }
  # nocov end

  under <- startsWith(cand_cmp, prefix_cmp)
  if (is.null(rule$regex)) {
    if (rule$dir_only) {
      return(under)
    }
    return(under | cand_cmp == base_cmp)
  }

  hit <- logical(length(candidates))
  if (any(under)) {
    rel <- substring(candidates[under], nchar(prefix) + 1L)
    hit[under] <- grepl(rule$regex, rel, perl = TRUE, ignore.case = ignore_case)
  }
  hit
}

match_rule <- function(rule, norm_filenames, filenames, logical_filenames, ignore_case) {
  hit_mask <- match_rule_paths(rule, norm_filenames, ignore_case = ignore_case)
  if (!is.null(logical_filenames)) {
    for (idx in which(!hit_mask)) {
      alts <- logical_filenames[[filenames[idx]]]
      if (length(alts) > 0L && any(match_rule_paths(rule, alts, ignore_case = ignore_case))) {
        hit_mask[idx] <- TRUE
      }
    }
  }
  which(hit_mask)
}

match_exclusions <- function(filenames, config_exclusions, logical_filenames = NULL) {
  if (length(config_exclusions) == 0L) {
    return(list())
  }
  norm_filenames <- vapply(filenames, normalize_existing_prefix, character(1L), USE.NAMES = FALSE)
  ignore_case <- .Platform$OS.type == "windows"

  matched_vals <- vector("list", length(config_exclusions))
  matched_names <- vector("list", length(config_exclusions))
  for (j in seq_along(config_exclusions)) {
    rule <- config_exclusions[[j]]
    hits <- match_rule(rule, norm_filenames, filenames, logical_filenames, ignore_case)
    if (length(hits) > 0L) {
      matched_vals[[j]] <- rep_len(list(rule$value), length(hits))
      matched_names[[j]] <- filenames[hits]
    }
  }
  res <- unlist(matched_vals, recursive = FALSE, use.names = FALSE)
  if (length(res) == 0L) {
    return(list())
  }
  names(res) <- unlist(matched_names, use.names = FALSE)
  res
}

# Combines file exclusions for identical files.
remove_file_duplicates <- function(x) {
  unique_names <- unique(names(x))

  ## check for duplicate files
  if (length(unique_names) < length(names(x))) {
    x <- lapply(
      unique_names,
      function(name) {
        vals <- unname(x[names(x) == name])
        do.call(c, vals)
      }
    )

    names(x) <- unique_names
  }

  x
}

# Removes duplicate line information for each linter within each file.
remove_line_duplicates <- function(x) {
  x[] <- lapply(x, function(ex) {
    ex[] <- lapply(ex, unique)
    ex
  })

  x
}

# Combines line exclusions for identical linters within each file.
remove_linter_duplicates <- function(x) {
  x[] <- lapply(x, function(ex) {
    unique_linters <- unique(names2(ex))

    if (length(unique_linters) < length(ex)) {
      ex <- lapply(unique_linters, function(linter) {
        excluded_lines <- unlist(ex[names2(ex) == linter])
        if (Inf %in% excluded_lines) {
          Inf
        } else {
          excluded_lines
        }
      })

      if (!identical(unique_linters, "")) {
        names(ex) <- unique_linters
      }
    }

    ex
  })

  x
}

# Removes linter exclusions without lines and files without any linter exclusions.
remove_empty <- function(x) {
  x[] <- lapply(x, \(ex) ex[lengths(ex) > 0L])
  x[lengths(x) > 0L]
}
