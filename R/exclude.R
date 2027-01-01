#' Exclude lines or files from linting
#'
#' @param lints that need to be filtered.
#' @param exclusions manually specified exclusions
#' @param linter_names character vector of names of the active linters, used for parsing inline exclusions.
#' @param logical_filenames optional named character vector mapping normalized filenames to logical (pre-symlink) paths.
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
#'  - A named list of integers specifying lines to be excluded per file or pattern
#'  - A named list of named lists specifying linters and lines to be excluded for the linters per file or pattern.
#' @param root Character vector of base directories for relative filename resolution.
#'
#' @return A named list of normalized exclusion entries.
#'   The names of the list specify canonicalized absolute file, directory, or glob patterns.
#'
#' Each entry is a possibly named list containing line numbers to exclude, or the sentinel `Inf` for
#'   completely excluded files. If an entry is named, the exclusions only take effect for the linter with
#'   the same name.
#'
#' @keywords internal
normalize_exclusions <- function(x, root = getwd()) {
  if (is.null(x) || length(x) <= 0L) {
    return(list())
  }

  x <- as.list(x)
  already_norm <- vapply(x, \(el) !is.null(attr(el, "pattern_regex", exact = TRUE)), logical(1L))
  if (all(already_norm) && anyDuplicated(names(x)) == 0L) {
    return(x)
  }

  if (!all(already_norm)) {
    unnorm <- validate_and_coerce_exclusions(x[!already_norm])
    compiled_unnorm <- compile_exclusion_entries(unnorm, root = root)
    x <- c(compiled_unnorm, x[already_norm])
  }

  rx_map <- vapply(x, attr, character(1L), "pattern_regex", exact = TRUE)
  names(rx_map) <- names(x)

  x <- x |>
    remove_empty() |>
    remove_file_duplicates() |>
    remove_linter_duplicates() |>
    remove_line_duplicates()

  if (length(x) == 0L) {
    return(list())
  }

  for (nm in names(x)) {
    attr(x[[nm]], "pattern_regex") <- rx_map[[nm]]
  }
  x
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

is_tilde_path <- function(path) {
  if (!startsWith(path, "~")) {
    return(FALSE)
  }
  tilde_head <- sub("/.*$", "", path)
  # On Windows, R_ExpandFileName() expands '~' + any non-alpha char (e.g. '~*.R', '~1.R');
  # only allow exact '~' on Windows, and never treat wildcard tilde heads as absolute.
  if (has_glob_meta(tilde_head) || (.Platform$OS.type == "windows" && tilde_head != "~")) {
    return(FALSE)
  }
  !identical(gsub("\\", "/", path.expand(tilde_head), fixed = TRUE), tilde_head)
}

is_fs_absolute_path <- function(path) {
  vapply(
    gsub("\\", "/", path, fixed = TRUE),
    \(p) is_tilde_path(p) || is_rooted_path(p),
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

expand_tilde_prefix <- function(path) {
  if (!startsWith(path, "~")) {
    return(list(path = path, literal_n = 0L))
  }
  tilde_head <- sub("/.*$", "", path)
  expanded_head <- gsub("\\", "/", path.expand(tilde_head), fixed = TRUE)
  if (identical(expanded_head, tilde_head)) {
    return(list(path = path, literal_n = 0L))
  }
  expanded_head <- sub("(?<=[^/:])/+$", "", expanded_head, perl = TRUE)
  rest_after_tilde <- substring(path, nchar(tilde_head) + 1L)
  lit_segs <- collapse_dot_segments(
    strsplit(split_path_root(expanded_head)$rest, "/", fixed = TRUE)[[1L]],
    literal_n = Inf
  )$segs
  list(path = paste0(expanded_head, rest_after_tilde), literal_n = length(lit_segs))
}

can_collapse_parent <- function(out, literal_n) {
  n <- length(out)
  n > 0L && out[[n]] != ".." && (n <= literal_n || !has_glob_meta(out[[n]]))
}

collapse_dot_segments <- function(segs, literal_n = 0L) {
  segs <- segs[nzchar(segs) & segs != "."]
  out <- character()
  for (seg in segs) {
    if (seg == "..") {
      if (length(out) == 0L) {
        next
      }
      if (can_collapse_parent(out, literal_n)) {
        out <- out[-length(out)]
        if (length(out) < literal_n) {
          literal_n <- length(out)
        }
      } else {
        out <- c(out, seg)
      }
    } else {
      out <- c(out, seg)
    }
  }
  list(segs = out, literal_n = literal_n)
}

join_path <- function(base, tail) {
  sep <- if (endsWith(base, "/")) "" else "/"
  paste0(base, sep, tail)
}

# Resolve symlinks and short names on the deepest existing ancestor so virtual/non-existent
# paths under symlinked directories (e.g. macOS /var -> /private/var) match normalized patterns,
# while collapsing "." / ".." in non-existent tails and preserving UNC "//" roots.
normalize_existing_prefix <- function(path) {
  if (file.exists(path)) {
    return(normalize_path(path, mustWork = TRUE))
  }
  parts <- split_path_root(path)
  prefix <- parts$prefix
  segs <- collapse_dot_segments(strsplit(parts$rest, "/", fixed = TRUE)[[1L]], literal_n = Inf)$segs
  n <- length(segs)
  k <- n
  while (k > 0L) {
    cand <- paste0(prefix, paste(segs[seq_len(k)], collapse = "/"))
    if (file.exists(cand)) {
      norm_cand <- sub("(?<=[^/:])/+$", "", normalize_path(cand, mustWork = TRUE), perl = TRUE)
      if (k == n) {
        return(norm_cand)
      }
      return(join_path(norm_cand, paste(segs[(k + 1L):n], collapse = "/")))
    }
    k <- k - 1L
  }
  paste0(prefix, paste(segs, collapse = "/"))
}

canonicalize_logical_path <- function(path) {
  path <- gsub("\\", "/", path, fixed = TRUE)
  path <- expand_tilde_prefix(path)$path
  if (!is_rooted_path(path)) {
    cwd <- sub("(?<=[^/:])/+$", "", normalize_path(getwd(), mustWork = TRUE), perl = TRUE)
    path <- join_path(cwd, path)
  }
  parts <- split_path_root(path)
  segs <- collapse_dot_segments(strsplit(parts$rest, "/", fixed = TRUE)[[1L]], literal_n = Inf)$segs
  paste0(parts$prefix, paste(segs, collapse = "/"))
}

escape_pcre <- function(x) {
  gsub("([.^$|()*+?{}\\[\\]\\\\])", "\\\\\\1", x, perl = TRUE)
}

build_compiled_pattern <- function(norm_static, glob_segs) {
  if (length(glob_segs) == 0L) {
    if (endsWith(norm_static, "/")) {
      regex <- paste0("^", escape_pcre(norm_static), ".*$")
    } else {
      regex <- paste0("^", escape_pcre(norm_static), "(?:/.*)?$")
    }
    return(list(path = norm_static, regex = regex))
  }

  canonical <- join_path(norm_static, paste(glob_segs, collapse = "/"))
  list(path = canonical, regex = compile_glob_regex(norm_static, glob_segs))
}

compile_single_exclusion_path <- function(pat, norm_root = NULL) {
  pat <- gsub("\\", "/", pat, fixed = TRUE)
  tilde <- expand_tilde_prefix(pat)
  pat <- tilde$path
  literal_n <- tilde$literal_n

  if (!is_rooted_path(pat)) {
    root_segs <- collapse_dot_segments(
      strsplit(split_path_root(norm_root)$rest, "/", fixed = TRUE)[[1L]],
      literal_n = Inf
    )$segs
    literal_n <- length(root_segs)
    pat <- join_path(norm_root, pat)
  }

  parts <- split_path_root(pat)
  prefix <- parts$prefix
  raw_segs <- strsplit(parts$rest, "/", fixed = TRUE)[[1L]]
  raw_segs <- raw_segs[nzchar(raw_segs)]

  # Resolve existing raw static prefixes via the OS first so symlink/.. traversals follow POSIX semantics.
  raw_glob_idx <- which(seq_along(raw_segs) > literal_n & has_glob_meta(raw_segs))
  raw_static_end <- if (length(raw_glob_idx) == 0L) length(raw_segs) else raw_glob_idx[[1L]] - 1L
  if (raw_static_end > 0L) {
    raw_static <- paste0(prefix, paste(raw_segs[seq_len(raw_static_end)], collapse = "/"))
    if (file.exists(raw_static)) {
      norm_static <- sub("(?<=[^/:])/+$", "", normalize_path(raw_static, mustWork = TRUE), perl = TRUE)
      if (raw_static_end < length(raw_segs)) {
        glob_segs <- collapse_dot_segments(raw_segs[(raw_static_end + 1L):length(raw_segs)], literal_n = 0L)$segs
      } else {
        glob_segs <- character()
      }
      return(build_compiled_pattern(norm_static, glob_segs))
    }
  }

  collapsed <- collapse_dot_segments(raw_segs, literal_n = literal_n)
  out <- collapsed$segs
  if (length(out) == 0L) {
    return(build_compiled_pattern(prefix, character()))
  }

  glob_idx <- which(seq_along(out) > collapsed$literal_n & has_glob_meta(out))
  static_end <- if (length(glob_idx) == 0L) length(out) else glob_idx[[1L]] - 1L
  if (static_end > 0L) {
    static_path <- paste0(prefix, paste(out[seq_len(static_end)], collapse = "/"))
    norm_static <- sub("(?<=[^/:])/+$", "", normalize_existing_prefix(static_path), perl = TRUE)
    glob_segs <- if (static_end < length(out)) out[(static_end + 1L):length(out)] else character()
    return(build_compiled_pattern(norm_static, glob_segs))
  }

  build_compiled_pattern(prefix, out)
}

compile_exclusion_entries <- function(x, root) {
  raw_paths <- names(x)
  expanded_paths <- vapply(
    gsub("\\", "/", raw_paths, fixed = TRUE),
    \(p) expand_tilde_prefix(p)$path,
    character(1L),
    USE.NAMES = FALSE
  )
  is_abs <- is_rooted_path(expanded_paths)
  norm_roots <- NULL
  if (!all(is_abs)) {
    norm_roots <- unique(vapply(
      normalize_path(root, mustWork = FALSE),
      \(r) sub("(?<=[^/:])/+$", "", normalize_existing_prefix(r), perl = TRUE),
      character(1L),
      USE.NAMES = FALSE
    ))
  }

  out_vals <- list()
  out_names <- character()
  for (i in seq_along(x)) {
    entry_roots <- if (is_abs[i]) list(NULL) else as.list(norm_roots)
    for (r in entry_roots) {
      compiled <- compile_single_exclusion_path(raw_paths[i], norm_root = r)
      val <- x[[i]]
      attr(val, "pattern_regex") <- compiled$regex
      out_vals[[length(out_vals) + 1L]] <- val
      out_names <- c(out_names, compiled$path)
    }
  }
  names(out_vals) <- out_names
  out_vals
}

skip_posix_bracket <- function(chars, k, n) {
  if (chars[k] != "[" || k + 1L > n || !(chars[k + 1L] %in% c(":", ".", "="))) {
    return(k)
  }
  delim <- chars[k + 1L]
  m <- k + 2L
  while (m + 1L <= n && !(chars[m] == delim && chars[m + 1L] == "]")) {
    m <- m + 1L
  }
  if (m + 1L <= n) m + 2L else k
}

is_valid_pcre <- function(regex) {
  tryCatch(
    {
      suppressWarnings(grepl(regex, "", perl = TRUE))
      TRUE
    },
    error = \(e) FALSE
  )
}

find_glob_char_class_end <- function(chars, k, n) {
  # A ']' immediately after '[' or '[!' / '[^' is a literal member of the class.
  if (k <= n && chars[k] == "]") {
    k <- k + 1L
  }
  while (k <= n && chars[k] != "]") {
    next_k <- skip_posix_bracket(chars, k, n)
    k <- if (next_k > k) next_k else k + 1L
  }
  k
}

parse_glob_char_class <- function(chars, i, n) {
  k <- i + 1L
  negated <- k <= n && chars[k] %in% c("!", "^")
  if (negated) {
    k <- k + 1L
  }
  k <- find_glob_char_class_end(chars, k, n)
  if (k > n) {
    return(list(regex = "\\[", next_i = i + 1L))
  }
  content_start <- i + 1L + as.integer(negated)
  content <- paste(chars[content_start:(k - 1L)], collapse = "")
  content <- gsub("\\", "\\\\", content, fixed = TRUE)
  if (negated) {
    regex <- paste0("(?!/)[^", content, "]")
  } else {
    regex <- paste0("(?!/)[", content, "]")
  }
  if (!is_valid_pcre(regex)) {
    return(list(regex = "\\[", next_i = i + 1L))
  }
  list(regex = regex, next_i = k + 1L)
}

glob_segment_to_regex <- function(seg) {
  chars <- strsplit(seg, "", fixed = TRUE)[[1L]]
  n <- length(chars)
  out <- character(n)
  out_i <- 0L
  i <- 1L
  while (i <= n) {
    ch <- chars[i]
    out_i <- out_i + 1L
    switch(ch,
      "*" = {
        j <- i
        while (j < n && chars[j + 1L] == "*") {
          j <- j + 1L
        }
        if (j > i) {
          out[out_i] <- ".*"
        } else {
          out[out_i] <- "[^/]*"
        }
        i <- j + 1L
      },
      "?" = {
        out[out_i] <- "[^/]"
        i <- i + 1L
      },
      "[" = {
        parsed <- parse_glob_char_class(chars, i, n)
        out[out_i] <- parsed$regex
        i <- parsed$next_i
      },
      {
        if (ch %in% c(".", "+", "(", ")", "{", "}", "^", "$", "|", "\\", "]")) {
          out[out_i] <- paste0("\\", ch)
        } else {
          out[out_i] <- ch
        }
        i <- i + 1L
      }
    )
  }
  paste(out[seq_len(out_i)], collapse = "")
}

collapse_globstar_segments <- function(glob_segs) {
  is_globstar <- grepl("^\\*{2,}$", glob_segs, perl = TRUE)
  if (any(is_globstar)) {
    keep <- !is_globstar | c(TRUE, !is_globstar[-length(is_globstar)])
    glob_segs <- glob_segs[keep]
    is_globstar <- is_globstar[keep]
  }
  list(segs = glob_segs, is_globstar = is_globstar)
}

# Compile a literal normalized static prefix plus remaining glob segments into a PCRE regex.
# Trailing "/**" requires a "/" followed by descendants; other patterns append "(?:/.*)?$" so
# directory entries (and globs matching directories) also match all files beneath them.
compile_glob_regex <- function(norm_static, glob_segs) {
  collapsed <- collapse_globstar_segments(glob_segs)
  glob_segs <- collapsed$segs
  is_globstar <- collapsed$is_globstar

  n <- length(glob_segs)
  has_trailing_globstar <- is_globstar[n]
  rx_parts <- character()
  for (i in seq_len(n)) {
    if (is_globstar[i]) {
      if (i == n) {
        next
      }
      sep <- if (length(rx_parts) > 0L) "/" else ""
      rx_parts <- c(rx_parts, paste0(sep, "(?:[^/]+/)*"))
    } else {
      seg_rx <- glob_segment_to_regex(glob_segs[i])
      sep <- if (length(rx_parts) > 0L && !is_globstar[i - 1L]) "/" else ""
      rx_parts <- c(rx_parts, paste0(sep, seg_rx))
    }
  }

  static_rx <- escape_pcre(norm_static)
  join_sep <- if (endsWith(norm_static, "/")) "" else "/"
  if (length(rx_parts) == 0L) {
    return(paste0("^", static_rx, join_sep, ".*$"))
  }
  suffix <- if (has_trailing_globstar) "/.*$" else "(?:/.*)?$"
  paste0("^", static_rx, join_sep, paste(rx_parts, collapse = ""), suffix)
}

match_exclusions <- function(filenames, config_exclusions, logical_filenames = NULL) {
  if (length(config_exclusions) == 0L) {
    return(list())
  }
  norm_filenames <- vapply(filenames, normalize_existing_prefix, character(1L), USE.NAMES = FALSE)
  logical_for_files <- if (!is.null(logical_filenames)) unname(logical_filenames[filenames])
  ignore_case <- .Platform$OS.type == "windows"

  matched_vals <- vector("list", length(config_exclusions))
  matched_names <- vector("list", length(config_exclusions))
  for (j in seq_along(config_exclusions)) {
    rx <- attr(config_exclusions[[j]], "pattern_regex", exact = TRUE)
    hit_mask <- grepl(rx, norm_filenames, perl = TRUE, ignore.case = ignore_case)
    if (!is.null(logical_for_files)) {
      hit_mask <- hit_mask | grepl(rx, logical_for_files, perl = TRUE, ignore.case = ignore_case)
    }
    hits <- which(hit_mask)
    if (length(hits) > 0L) {
      matched_vals[[j]] <- rep_len(list(config_exclusions[[j]]), length(hits))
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
