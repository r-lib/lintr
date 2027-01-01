#' Exclude lines or files from linting
#'
#' @param lints that need to be filtered.
#' @param exclusions manually specified exclusions
#' @param linter_names character vector of names of the active linters, used for parsing inline exclusions.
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
#'   "   1. Paths support glob patterns: `*` matches within a single path segment, `?` matches a single character,",
#'   "      `[...]` matches character classes, and `**` matches zero or more directories recursively.",
#'   "      Patterns are anchored to the config file directory (or `path` / working directory when supplied directly).",
#'   "   2. Directory paths (and globs matching directories) apply to all files beneath them, including for",
#'   "      linter-specific or line-specific exclusions. When multiple exclusion rules match the same file,",
#'   "      their exclusions are unioned.",
#'   "   3. For `exclusions` provided _via_ a config file, all paths are taken as",
#'   "      relative _to the config file itself_, not the path where `lint()` is run.",
#'   NULL
#' )
#'
#' @keywords internal
exclude <- function(lints, exclusions = settings$exclusions, linter_names = NULL, ...) {
  if (length(lints) <= 0L) {
    return(lints)
  }

  lint_df <- as.data.frame(lints)

  filenames <- unique(lint_df$filename)
  source_exclusions <- lapply(filenames, parse_exclusions, linter_names = linter_names, ...)
  names(source_exclusions) <- filenames

  # Source exclusions use already-normalized paths from source_expression$filename.
  config_exclusions <- normalize_exclusions(exclusions)
  matched_config <- match_exclusions(filenames, config_exclusions)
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

  x <- validate_and_coerce_exclusions(as.list(x))
  names(x) <- normalize_exclusion_paths(names(x), root = root)
  x |>
    remove_empty() |>
    remove_file_duplicates() |>
    remove_linter_duplicates() |>
    remove_line_duplicates()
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
  m <- regexpr("^(?://|[A-Za-z]:/|/)", path, perl = TRUE)
  prefix_len <- attr(m, "match.length", exact = TRUE)
  list(
    prefix = substr(path, 1L, prefix_len),
    rest = substring(path, prefix_len + 1L)
  )
}

# Resolve symlinks and short names on the deepest existing ancestor so virtual/non-existent
# paths under symlinked directories (e.g. macOS /var -> /private/var) match normalized patterns.
normalize_existing_prefix <- function(path) {
  if (file.exists(path)) {
    return(normalize_path(path, mustWork = TRUE))
  }
  cur <- path
  tail_parts <- character()
  while (!file.exists(cur) && !identical(dirname(cur), cur)) {
    tail_parts <- c(basename(cur), tail_parts)
    cur <- dirname(cur)
  }
  norm_cur <- sub("/+$", "", normalize_path(cur, mustWork = FALSE))
  paste(c(norm_cur, tail_parts), collapse = "/")
}

can_collapse_parent <- function(out) {
  n <- length(out)
  n > 0L && out[[n]] != ".." && !has_glob_meta(out[[n]])
}

collapse_dot_segments <- function(segs) {
  segs <- segs[nzchar(segs) & segs != "."]
  out <- character()
  for (seg in segs) {
    if (seg == ".." && can_collapse_parent(out)) {
      out <- out[-length(out)]
    } else {
      out <- c(out, seg)
    }
  }
  out
}

canonicalize_pattern_path <- function(path) {
  parts <- split_path_root(path)
  prefix <- parts$prefix
  out <- collapse_dot_segments(strsplit(parts$rest, "/", fixed = TRUE)[[1L]])
  if (length(out) == 0L) {
    return(prefix)
  }

  glob_idx <- which(has_glob_meta(out))
  if (length(glob_idx) == 0L) {
    static_end <- length(out)
  } else {
    static_end <- glob_idx[[1L]] - 1L
  }
  if (static_end > 0L) {
    static_path <- paste0(prefix, paste(out[seq_len(static_end)], collapse = "/"))
    norm_static <- normalize_existing_prefix(static_path)
    norm_static <- sub("(?<=[^/:])/+$", "", norm_static, perl = TRUE)
    if (static_end == length(out)) {
      return(norm_static)
    }
    return(file.path(norm_static, paste(out[(static_end + 1L):length(out)], collapse = "/")))
  }

  paste0(prefix, paste(out, collapse = "/"))
}

normalize_exclusion_paths <- function(paths, root) {
  paths <- gsub("\\", "/", paths, fixed = TRUE)
  has_tilde <- startsWith(paths, "~")
  if (any(has_tilde)) {
    paths[has_tilde] <- gsub("\\", "/", path.expand(paths[has_tilde]), fixed = TRUE)
  }

  is_abs <- is_absolute_path(paths) | startsWith(paths, "//")
  if (!all(is_abs)) {
    norm_root <- sub("/+$", "", normalize_existing_prefix(normalize_path(root, mustWork = FALSE)))
    paths[!is_abs] <- file.path(norm_root, paths[!is_abs])
  }

  vapply(paths, canonicalize_pattern_path, character(1L), USE.NAMES = FALSE)
}

parse_glob_char_class <- function(chars, i, n) {
  k <- i + 1L
  negated <- k <= n && chars[k] %in% c("!", "^")
  if (negated) {
    k <- k + 1L
  }
  # A ']' immediately after '[' or '[!' / '[^' is a literal member of the class.
  if (k <= n && chars[k] == "]") {
    k <- k + 1L
  }
  while (k <= n && chars[k] != "]") {
    k <- k + 1L
  }
  if (k > n) {
    return(list(regex = "\\[", next_i = i + 1L))
  }
  content_start <- i + 1L + as.integer(negated)
  content <- paste(chars[content_start:(k - 1L)], collapse = "")
  content <- gsub("\\", "\\\\", content, fixed = TRUE)
  if (negated) {
    regex <- paste0("[^", content, "/]")
  } else {
    regex <- paste0("(?!/)[", content, "]")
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

# Convert a canonicalized absolute glob/file/directory pattern into a PCRE regex.
# Trailing "(?:/.*)?$" lets directory patterns (and globs matching directories) match files beneath them.
glob_to_regex <- function(pattern) {
  parts <- split_path_root(pattern)
  prefix <- parts$prefix
  segs <- strsplit(parts$rest, "/", fixed = TRUE)[[1L]]
  # Collapse consecutive "**" segments to prevent catastrophic backtracking.
  is_globstar <- segs == "**"
  if (any(is_globstar)) {
    keep <- !is_globstar | c(TRUE, !is_globstar[-length(is_globstar)])
    segs <- segs[keep]
    is_globstar <- is_globstar[keep]
  }

  n <- length(segs)
  rx_parts <- character()
  for (i in seq_len(n)) {
    if (is_globstar[i]) {
      if (i == n) {
        next
      }
      sep <- if (length(rx_parts) > 0L) "/" else ""
      rx_parts <- c(rx_parts, paste0(sep, "(?:[^/]+/)*"))
    } else {
      seg_rx <- glob_segment_to_regex(segs[i])
      sep <- if (length(rx_parts) > 0L && !is_globstar[i - 1L]) "/" else ""
      rx_parts <- c(rx_parts, paste0(sep, seg_rx))
    }
  }

  if (length(rx_parts) == 0L) {
    return(paste0("^", prefix, ".*$"))
  }
  paste0("^", prefix, paste(rx_parts, collapse = ""), "(?:/.*)?$")
}

match_exclusions <- function(filenames, config_exclusions) {
  if (length(config_exclusions) == 0L) {
    return(list())
  }
  norm_filenames <- vapply(filenames, normalize_existing_prefix, character(1L), USE.NAMES = FALSE)
  patterns <- names(config_exclusions)
  matched_vals <- vector("list", length(patterns))
  matched_names <- vector("list", length(patterns))
  for (j in seq_along(patterns)) {
    hits <- grep(glob_to_regex(patterns[j]), norm_filenames, perl = TRUE)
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
