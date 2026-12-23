#' Lint a file, directory, or package
#'
#' * `lint()` lints a single file.
#' * `lint_dir()` lints all files in one or more directories.
#' * `lint_package()` lints all likely locations for R files in a package, i.e.
#'   `R/`, `tests/`, `inst/`, `vignettes/`, `data-raw/`, `demo/`, and `exec/`.
#'
#' Read `vignette("lintr")` to learn how to configure which linters are run
#' by default.
#' Note that if files contain unparseable encoding problems, only the encoding problem will be linted to avoid
#' unintelligible error messages from other linters.
#'
#' @param filename Either the filename for a file to lint, or a character string of inline R code for linting.
#'   The latter (inline data) applies whenever `filename` has a newline character (\\n).
#'   When combined with `text`, `filename` serves as the file identity for config discovery, exclusions,
#'   knitr detection, and output; the file need not exist on disk.
#' @param linters A named list of linter functions to apply. See [linters] for a full list of default and available
#'   linters.
#' @param ... Provide additional arguments to be passed to:
#'   - [exclude()] (in case of `lint()`; e.g. `lints` or `exclusions`)
#'   - [lint()] (in case of `lint_dir()` and `lint_package()`; e.g. `linters` or `cache`)
#' @param cache When logical, toggle caching of lint results. If passed a character string, store the cache in this
#'   directory.
#' @param parse_settings Logical. Whether to try and parse the [settings][read_settings]. Otherwise, the
#'   [default_settings()] are used. `TRUE` by default when linting files, as opposed to `text=`.
#'   Pass `TRUE` explicitly to discover settings when using `text=` with `filename`.
#' @param text Optional argument for supplying a string or lines directly, e.g. if the file is already in memory or
#'   linting is being done ad hoc. When combined with `filename`, content comes from `text` (with a trailing `"\n"` or
#'   `""` element indicating a terminal newline) while `filename` provides file identity.
#'
#' @return An object of class `c("lints", "list")`, each element of which is a `"list"` object.
#'
#' @examples
#' # linting inline-code
#' lint("a = 123\n")
#' lint(text = "a = 123")
#'
#' # linting a file
#' f <- tempfile()
#' writeLines("a=1", f)
#' lint(f)
#' unlink(f)
#'
#' @export
lint <- function(filename, linters = NULL, ..., cache = FALSE, parse_settings = !inline_data, text = NULL) {
  check_dots(...names(), c("exclude", "parse_exclusions"))

  needs_tempfile <- missing(filename) || !isTRUE(nzchar(filename)) || re_matches(filename, rex(newline))
  inline_data <- !is.null(text) || needs_tempfile

  if (parse_settings) {
    read_settings(filename)
    on.exit(reset_settings(), add = TRUE)
  }

  lines <- get_lines(filename, text, needs_tempfile = needs_tempfile)

  if (needs_tempfile) {
    filename <- tempfile()
    con <- file(filename, open = "w", encoding = settings$encoding)
    on.exit(unlink(filename), add = TRUE)
    writeLines(text = lines, con = con, sep = "\n")
    close(con)
  }

  # manually normalize since normalizePath won't do so for non-existent file
  if (!is.null(text) && !is_absolute_path(filename)) {
    filename <- file.path(getwd(), filename)
  }
  filename <- normalize_path(filename, mustWork = !inline_data) # to ensure a unique file in cache
  source_expressions <- get_source_expressions(filename, lines)

  linters <- define_linters(linters)
  linters <- Map(validate_linter_object, linters, names(linters))

  cache_path <- define_cache_path(cache)

  lint_cache <- load_cache(filename, cache_path)
  lint_obj <- define_cache_key(lines)
  lints <- retrieve_file(lint_cache, lint_obj, linters)
  if (!is.null(lints)) {
    return(exclude(lints, lines = lines, linter_names = names(linters), ...))
  }

  lints <- lint_impl_(linters, lint_cache, filename, source_expressions)

  lints <- lints |>
    maybe_append_condition_lints(source_expressions, lint_cache, filename) |>
    flatten_lints() |>
    restore_column_numbers(lines, source_expressions$lines) |>
    reorder_lints()
  class(lints) <- c("lints", "list")

  cache_file(lint_cache, lint_obj, linters, lints)
  save_cache(lint_cache, filename, cache_path)

  res <- exclude(lints, lines = lines, linter_names = names(linters), ...)

  # simplify filename if inline
  zap_temp_filename(res, needs_tempfile)
}

lint_impl_ <- function(linters, lint_cache, filename, source_expressions) {
  if (is_tainted(source_expressions$lines)) {
    return(list())
  }

  expr_linters <- linters[vapply(linters, is_linter_level, logical(1L), "expression")]
  file_linters <- linters[vapply(linters, is_linter_level, logical(1L), "file")]

  lints <- list()
  for (expr in source_expressions$expressions) {
    curr_linters <- if (is_lint_level(expr, "expression")) expr_linters else file_linters
    curr_names <- names(curr_linters)

    for (j in seq_along(curr_linters)) {
      linter <- curr_names[j]
      # use withCallingHandlers for friendlier failures on unexpected linter errors
      res <- withCallingHandlers(
        get_lints(expr, linter, curr_linters[[j]], lint_cache, source_expressions$lines),
        error = function(cond) {
          cli_abort(
            "Linter {.fn linter} failed in {.file {filename}}:",
            parent = cond
          )
        }
      )
      if (length(res) > 0L) {
        lints[[length(lints) + 1L]] <- res
      }
    }
  }

  lints
}

#' @param path Character vector of directories (for `lint_dir()`) or the single
#'   base directory of the package (for `lint_package()`).
#' @param relative_path if `TRUE`, file paths are printed using their path relative to the base directory.
#'   If `FALSE`, use the full absolute path.
#' @param exclusions exclusions for [exclude()], relative to the package path.
#' @param pattern pattern for files, by default it will take files with any of the extensions
#' .R, .Rmd, .qmd, .Rnw, .Rhtml, .Rrst, .Rtex, .Rtxt allowing for lowercase r (.r, ...).
#' @param show_progress Logical controlling whether to show linting progress with
#'   [cli::cli_progress_along()]. The default behavior is to show progress in [interactive()] sessions
#'   not running a testthat suite.
#'
#' @examples
#' if (FALSE) {
#'   lint_dir()
#'
#'   lint_dir(
#'     linters = list(semicolon_linter()),
#'     exclusions = list(
#'       "inst/doc/creating_linters.R" = 1,
#'       "inst/example/bad.R",
#'       "renv"
#'     )
#'   )
#' }
#' @export
#' @rdname lint
lint_dir <- function(path = ".", ...,
                     relative_path = TRUE,
                     exclusions = list("renv", "packrat"),
                     # TODO(r-lib/rex#85): Re-write in case-sensitive rex()
                     pattern = "(?i)[.](r|rmd|qmd|rnw|rhtml|rrst|rtex|rtxt)$",
                     parse_settings = TRUE,
                     show_progress = NULL) {
  check_dots(...names(), c("lint", "exclude", "parse_exclusions"))

  if (length(path) == 0L) {
    lints <- list()
    class(lints) <- "lints"
    return(lints)
  }

  if (is.null(show_progress)) show_progress <- interactive() && !identical(Sys.getenv("TESTTHAT"), "true")

  if (isTRUE(parse_settings)) {
    on.exit(reset_settings(), add = TRUE)
  }

  plan <- collect_dir_files(
    path = path,
    exclusions = exclusions,
    pattern = pattern,
    parse_settings = isTRUE(parse_settings),
    call = environment()
  )

  if (length(plan$files) == 0L) {
    lints <- list()
    class(lints) <- "lints"
    return(lints)
  }

  lints <- run_dir_lints(plan, show_progress = isTRUE(show_progress), ...)
  lints <- flatten_lints(lints)
  lints <- reorder_lints(lints)

  if (relative_path) {
    lints <- relativize_lint_paths(lints, path)
  }

  class(lints) <- "lints"

  lints
}

collect_dir_files <- function(path, exclusions, pattern, parse_settings, call = parent.frame()) {
  loaded_configs <- list()
  current_cfg_key <- NULL
  batches <- list()
  all_files <- character()
  file_batch_idx <- integer()

  for (p in path) {
    cfg_key <- "cfg:"
    if (parse_settings) {
      cfg_key <- paste0("cfg:", find_config(p) %||% "", "\n", find_default_encoding(p) %||% "")
      if (!cfg_key %in% names(loaded_configs)) {
        read_settings(p, call = call)
        loaded_configs[[cfg_key]] <- as.list(settings, all.names = TRUE)
      } else if (!identical(cfg_key, current_cfg_key)) {
        list2env(loaded_configs[[cfg_key]], envir = settings)
      }
      current_cfg_key <- cfg_key
      dir_exclusions <- c(exclusions, settings$exclusions)
    } else {
      dir_exclusions <- exclusions
    }

    dir_exclusions <- normalize_exclusions(dir_exclusions, root = p, pattern = pattern)
    dir_files <- normalize_path(dir(
      p,
      pattern = pattern,
      recursive = TRUE,
      full.names = TRUE
    ))
    dir_files <- drop_excluded(dir_files, dir_exclusions)
    dir_files <- setdiff(dir_files, all_files)

    if (length(dir_files) > 0L) {
      batch_id <- length(batches) + 1L
      batches[[batch_id]] <- list(exclusions = dir_exclusions, cfg_key = cfg_key)
      all_files <- c(all_files, dir_files)
      file_batch_idx <- c(file_batch_idx, rep(batch_id, length(dir_files)))
    }
  }

  list(
    files = all_files,
    file_batch_idx = file_batch_idx,
    batches = batches,
    loaded_configs = loaded_configs,
    current_cfg_key = current_cfg_key,
    parse_settings = parse_settings
  )
}

run_dir_lints <- function(plan, show_progress, ...) {
  state <- new.env(parent = emptyenv())
  state$cfg_key <- plan$current_cfg_key

  lint_one <- function(idx) {
    batch <- plan$batches[[plan$file_batch_idx[idx]]]
    if (plan$parse_settings && !identical(batch$cfg_key, state$cfg_key)) {
      list2env(plan$loaded_configs[[batch$cfg_key]], envir = settings)
      state$cfg_key <- batch$cfg_key
    }
    lint(plan$files[idx], ..., parse_settings = FALSE, exclusions = batch$exclusions)
  }

  if (show_progress) {
    # nocov start. Only displays after >=2 seconds;
    #   we get ample testing interactively, so don't slow down tests just for coverage.
    lapply(
      # NB: This cli API is experimental (https://github.com/r-lib/cli/issues/709)
      cli::cli_progress_along(plan$files, name = "Running linters"),
      lint_one
    )
    # nocov end
  } else {
    lapply(seq_along(plan$files), lint_one)
  }
}

relativize_lint_paths <- function(lints, path) {
  # Filter to existing directories so normalize_path() resolves symlinks and
  # Windows short paths consistently across all inputs.
  base_path <- common_path(normalize_path(path[dir.exists(path)], mustWork = FALSE))
  if (is.null(base_path)) {
    return(lints)
  }

  prefix_regex <- if (endsWith(base_path, "/")) {
    rex(start, base_path)
  } else {
    rex(start, base_path, one_of("/", "\\"))
  }

  lints[] <- lapply(
    lints,
    function(x) {
      x$filename <- re_substitutes(x$filename, prefix_regex, "")
      x
    }
  )
  attr(lints, "path") <- base_path
  lints
}

common_path <- function(paths) {
  paths <- unique(paths[!is.na(paths) & nzchar(paths)])
  if (length(paths) <= 1L) {
    return(if (length(paths) == 1L) paths)
  }

  common <- common_prefix_parts(strsplit(paths, "/", fixed = TRUE))
  if (length(common) == 0L || !has_valid_unc_prefix(common, paths)) {
    return(NULL)
  }
  if (identical(common, "")) {
    return("/")
  }
  res <- paste(common, collapse = "/")
  if (grepl("^[A-Za-z]:$", res)) paste0(res, "/") else res
}

has_valid_unc_prefix <- function(common, paths) {
  slash_unc <- startsWith(paths, "//")
  backslash_unc <- startsWith(paths, "\\\\")
  if (any(slash_unc) || any(backslash_unc)) {
    return(valid_unc_parts(common, slash_unc, backslash_unc))
  }
  TRUE
}

valid_unc_parts <- function(common, slash_unc, backslash_unc) {
  if (all(slash_unc)) {
    return(length(common) >= 4L && all(nzchar(common[c(3L, 4L)])))
  }
  if (all(backslash_unc)) {
    return(length(common) >= 2L && all(nzchar(common[c(1L, 2L)])))
  }
  FALSE
}

common_prefix_parts <- function(parts) {
  min_len <- min(lengths(parts))
  if (min_len == 0L) {
    return(character())
  }
  ref <- parts[[1L]][seq_len(min_len)]
  same <- vapply(
    seq_len(min_len),
    \(ii) all(vapply(parts, `[[`, character(1L), ii) == ref[ii]),
    logical(1L)
  )
  prefix_len <- match(FALSE, same, nomatch = min_len + 1L) - 1L
  ref[seq_len(prefix_len)]
}

drop_excluded <- function(files, exclusions) {
  to_exclude <- vapply(
    files,
    \(file) file %in% names(exclusions) && is_excluded_file(exclusions[[file]]),
    logical(1L)
  )
  files[!to_exclude]
}

#' @examples
#' if (FALSE) {
#'   lint_package()
#'
#'   lint_package(
#'     linters = linters_with_defaults(semicolon_linter = semicolon_linter()),
#'     exclusions = list("inst/doc/creating_linters.R" = 1, "inst/example/bad.R")
#'   )
#' }
#' @export
#' @rdname lint
lint_package <- function(path = ".", ...,
                         relative_path = TRUE,
                         exclusions = list("R/RcppExports.R"),
                         parse_settings = TRUE,
                         show_progress = NULL) {
  if (length(path) > 1L) {
    cli_abort(c(
      x = "Only linting one package at a time is supported.",
      i = "Instead, {.val {length(path)}} package paths were provided."
    ))
  }
  pkg_path <- find_package(path)

  if (is.null(pkg_path)) {
    cli_warn(c(
      i = "Didn't find any R package searching upwards from {.file {normalize_path(path)}}"
    ))
    return(NULL)
  }

  if (parse_settings) {
    read_settings(pkg_path)
    on.exit(reset_settings(), add = TRUE)
  }

  exclusions <- normalize_exclusions(
    c(exclusions, settings$exclusions),
    root = pkg_path
  )

  r_directories <- file.path(pkg_path, c("R", "tests", "inst", "vignettes", "data-raw", "demo", "exec"))
  lints <- lint_dir(r_directories,
    relative_path = FALSE,
    exclusions = exclusions,
    parse_settings = FALSE,
    show_progress = show_progress,
    ...
  )

  if (isTRUE(relative_path)) {
    path <- normalize_path(pkg_path, mustWork = FALSE)
    lints[] <- lapply(
      lints,
      function(x) {
        x$filename <- re_substitutes(x$filename, rex(path, one_of("/", "\\")), "")
        x
      }
    )
    attr(lints, "path") <- path
  }

  lints
}

#' Run a linter on a source expression, optionally using a cache
#'
#' @param expr A source expression.
#' @param linter Name of the linter.
#' @param linter_fun Closure of the linter.
#' @param lint_cache Cache environment, or `NULL` if caching is disabled.
#'
#' @return A list of lints generated by the linter on `expr`.
#'
#' @noRd
get_lints <- function(expr, linter, linter_fun, lint_cache, lines) {
  expr_lints <- NULL
  if (has_lint(lint_cache, expr, linter)) {
    # retrieve_lint() might return NULL if missing line number is encountered.
    # It could be caused by nolint comments.
    expr_lints <- retrieve_lint(lint_cache, expr, linter, lines)
  }

  if (is.null(expr_lints)) {
    expr_lints <- flatten_lints(linter_fun(expr))

    for (i in seq_along(expr_lints)) {
      expr_lints[[i]]$linter <- linter
    }

    cache_lint(lint_cache, expr, linter, expr_lints)
  }
  expr_lints
}

define_linters <- function(linters = NULL) {
  if (is.null(linters)) {
    linters <- settings$linters
    names(linters) <- auto_names(linters)
  } else if (is_linter(linters)) {
    linters <- list(linters)
    names(linters) <- attr(linters[[1L]], "name", exact = TRUE)
  } else if (is.list(linters)) {
    names(linters) <- auto_names(linters)
  } else {
    name <- deparse(substitute(linters))
    linters <- list(linters)
    names(linters) <- name
  }
  linters
}

validate_linter_object <- function(linter, name) {
  if (is_linter(linter)) {
    return(linter)
  }
  cli_abort(c(
    i = "Expected {.fn {name}} to be a function of class {.cls linter}.",
    x = "Instead, it is {.obj_type_friendly {linter}}."
  ))
}

restore_column_numbers <- function(lints, raw_lines, extracted_lines) {
  if (length(lints) == 0L || !isTRUE(attr(extracted_lines, "has_prefix", exact = TRUE))) {
    return(lints)
  }
  lapply(lints, function(lint) {
    l <- lint$line_number
    extracted_line <- extracted_lines[[l]]
    if (!is.na(extracted_line)) {
      raw_line <- raw_lines[[l]]
      col_offset <- nchar(raw_line) - nchar(extracted_line)
      if (col_offset > 0L) {
        lint$line <- raw_line
        lint$column_number <- lint$column_number + col_offset
        if (!is.null(lint$ranges)) {
          lint$ranges <- lapply(lint$ranges, `+`, col_offset)
        }
      }
    }
    lint
  })
}

reorder_lints <- function(lints) {
  files <- vapply(lints, `[[`, character(1L), "filename")
  lines <- vapply(lints, `[[`, integer(1L), "line_number")
  columns <- vapply(lints, `[[`, integer(1L), "column_number")
  lints[order(
    files,
    lines,
    columns
  )]
}


#' Create a `lint` object
#' @param filename path to the source file that was linted.
#' @param line_number line number where the lint occurred.
#' @param column_number column number where the lint occurred.
#' @param type type of lint.
#' @param message message used to describe the lint error
#' @param line code source where the lint occurred
#' @param ranges a list of ranges on the line that should be emphasized.
#' @return an object of class `c("lint", "list")`.
#' @name lint-s3
#' @export
Lint <- function(filename, line_number = 1L, column_number = 1L, # nolint: object_name.
                 type = c("style", "warning", "error"),
                 message = "", line = "", ranges = NULL) {
  validate_lint_object(message, line, line_number, column_number, ranges)

  type <- match.arg(type)

  obj <- list(
    filename = filename,
    line_number = as.integer(line_number),
    column_number = as.integer(column_number),
    type = type,
    message = message,
    line = line,
    ranges = ranges,
    linter = NA_character_
  )
  class(obj) <- c("lint", "list")
  obj
}

# nolint next: cyclocomp_linter. Sequence of checks + early returns.
validate_lint_object <- function(message, line, line_number, column_number, ranges) {
  if (length(message) != 1L || !is.character(message)) {
    cli_abort("{.arg message} must be a character string")
  }
  if (is.object(message)) {
    cli_warn(c(
      "{.arg message} must be a simple string, but has class {.cls {class(message)}}",
      i = "This will be an error in the next lintr release"
    ))
    message <- unclass(message)
  }
  if (length(line) != 1L || !is.character(line)) {
    cli_abort("{.arg line} must be a character string.")
  }
  max_col <- max(nchar(line) + 1L, 1L, na.rm = TRUE)
  if (!is_number(column_number) || column_number < 0L || column_number > max_col) {
    cli_abort("
      {.arg column_number} must be an integer between {.val {0}} and {.val {max_col}} ({.code nchar(line) + 1}),
      not {.obj_type_friendly {column_number}}.
    ")
  }
  if (!is_number(line_number) || line_number < 1L) {
    cli_abort("{.arg line_number} must be a positive integer, not {.obj_type_friendly {line_number}}.")
  }
  check_ranges(ranges, max_col)
  invisible()
}

is_number <- function(number, n = 1L) {
  length(number) == n && is.numeric(number) && !anyNA(number)
}

is_valid_range <- function(range, max_col) {
  0L <= range[[1L]] &&
    range[[1L]] <= range[[2L]] &&
    range[[2L]] <= max_col
}

check_ranges <- function(ranges, max_col, call = parent.frame()) {
  if (is.null(ranges)) {
    return()
  }
  if (!is.list(ranges)) {
    cli_abort(
      "{.arg ranges} must be {.code NULL} or a list, not {.obj_type_friendly {ranges}}.",
      call = call
    )
  }

  for (range in ranges) {
    if (!is_number(range, 2L)) {
      cli_abort(
        "{.arg ranges} must only contain integer vectors of length 2 without {.code NA}s.",
        call = call
      )
    } else if (!is_valid_range(range, max_col)) {
      cli_abort(
        "{.arg ranges} must satisfy {.val {0}} <= range[1L] <= range[2L] <= {.val {max_col}} (nchar(line) + 1).",
        call = call
      )
    }
  }
}

rstudio_source_markers <- function(lints) {
  if (!requireNamespace("rstudioapi", quietly = TRUE)) {
    cli_abort("{.pkg rstudioapi} is required for {.fn rstudio_source_markers}.") # nocov
  }

  # package path will be NULL unless it is a relative path
  package_path <- attr(lints, "path")

  # generate the markers
  markers <- lapply(lints, function(x) {
    filename <- if (!is.null(package_path)) {
      file.path(package_path, x$filename)
    } else {
      x$filename
    }

    marker <- list()
    marker$type <- x$type
    marker$file <- filename
    marker$line <- x$line_number
    marker$column <- x$column_number
    marker$message <- paste0("[", x$linter, "] ", x$message)
    marker
  })

  # request source markers
  out <- rstudioapi::callFun(
    "sourceMarkers",
    name = "lintr",
    markers = markers,
    basePath = package_path,
    autoSelect = "first"
  )

  # workaround to avoid focusing an empty Markers pane
  # when possible, better solution is to delete the "lintr" source marker list
  # https://github.com/rstudio/rstudioapi/issues/209
  if (length(lints) == 0L) {
    Sys.sleep(0.1)
    rstudioapi::executeCommand("activateConsole")
  }

  out
}

#' Checkstyle Report for lint results
#'
#' Generate a report of the linting results using the [Checkstyle](https://checkstyle.sourceforge.io) XML format.
#'
#' @param lints the linting results.
#' @param filename the name of the output report
#' @export
checkstyle_output <- function(lints, filename = "lintr_results.xml") {
  # package path will be NULL unless it is a relative path
  package_path <- attr(lints, "path")

  # setup file
  d <- xml2::xml_new_document()
  n <- xml2::xml_add_child(d, "checkstyle", version = paste0("lintr-", utils::packageVersion("lintr")))

  # output the style markers to the file
  lapply(split(lints, names(lints)), function(lints_per_file) {
    filename <- if (!is.null(package_path)) {
      file.path(package_path, lints_per_file[[1L]]$filename)
    } else {
      lints_per_file[[1L]]$filename
    }
    f <- xml2::xml_add_child(n, "file", name = filename)

    lapply(lints_per_file, function(x) {
      xml2::xml_add_child(
        f, "error",
        line = as.character(x$line_number),
        column = as.character(x$column_number),
        severity = switch(x$type,
          style = "info",
          x$type
        ),
        message = x$message
      )
    })
  })

  xml2::write_xml(d, filename)
}

#' SARIF Report for lint results
#'
#' Generate a report of the linting results using the [SARIF](https://sarifweb.azurewebsites.net/) format.
#'
#' @param lints the linting results.
#' @param filename the name of the output report
#' @export
sarif_output <- function(lints, filename = "lintr_results.sarif") {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    cli_abort("{.pkg jsonlite} is required to produce SARIF reports. Please install to continue.") # nocov
  }

  # package path will be `NULL` unless it is a relative path
  package_path <- attr(lints, "path")

  if (is.null(package_path)) {
    cli_abort("Package path needs to be a relative path.")
  }

  # setup template
  sarif <- jsonlite::fromJSON(
    system.file("extdata", "sarif-template.json", package = "lintr"),
    simplifyVector = TRUE,
    simplifyDataFrame = FALSE,
    simplifyMatrix = FALSE
  )

  # assign values
  sarif$runs[[1L]]$results <- NULL
  sarif$runs[[1L]]$tool$driver$rules <- NULL
  sarif$runs[[1L]]$tool$driver$version <- as.character(utils::packageVersion("lintr"))
  sarif$runs[[1L]]$originalUriBaseIds$ROOTPATH$uri <- ""
  rule_index_exists <- FALSE
  root_path_uri <- gsub("\\", "/", package_path, fixed = TRUE)

  if (startsWith(root_path_uri, "/")) {
    root_path_uri <- paste0("file://", root_path_uri)
  } else {
    root_path_uri <- paste0("file:///", root_path_uri) # nocov
  }

  if (!endsWith(root_path_uri, "/")) {
    root_path_uri <- paste0(root_path_uri, "/")
  }

  sarif$runs[[1L]]$originalUriBaseIds$ROOTPATH$uri <- root_path_uri

  # loop and assign result values
  for (lint in lints) {
    one_result <- list()

    if (is.null(sarif$runs[[1L]]$tool$driver$rules)) {
      rule_index_exists <- 0L
    } else {
      rule_index_exists <-
        which(vapply(
          sarif$runs[[1L]]$tool$driver$rules,
          \(x) x$id == lint$linter,
          logical(1L)
        ))
      if (length(rule_index_exists) == 0L || is.na(rule_index_exists[1L])) {
        rule_index_exists <- 0L
      }
    }

    if (rule_index_exists == 0L) {
      new_rule <- list(
        id = lint$linter,
        fullDescription = list(text = lint$message),
        defaultConfiguration = list(
          level = switch(lint$type, style = "note", lint$type)
        )
      )
      sarif$runs[[1L]]$tool$driver$rules <- append(sarif$runs[[1L]]$tool$driver$rules, list(new_rule))
      rule_index <- length(sarif$runs[[1L]]$tool$driver$rules) - 1L
    } else {
      rule_index <- rule_index_exists - 1L
    }

    one_result <- append(one_result, c(ruleId = lint$linter))
    one_result <- append(one_result, c(ruleIndex = rule_index))
    one_result <- append(one_result, list(message = list(text = lint$message)))
    one_location <- list(physicalLocation = list(
      artifactLocation = list(
        uri = gsub("\\", "/", lint$filename, fixed = TRUE),
        uriBaseId = "ROOTPATH"
      ),
      region = list(
        startLine = lint$line_number,
        startColumn = lint$column_number,
        snippet = list(text = lint$line)
      )
    ))
    one_result <- append(one_result, c(locations = list(list(one_location))))
    sarif$runs[[1L]]$results <- append(sarif$runs[[1L]]$results, list(one_result))
  }

  # if lints is empty, add empty results list
  if (length(lints) == 0L) {
    sarif$runs[[1L]]$results <- list()
  }

  write(jsonlite::toJSON(sarif, pretty = TRUE, auto_unbox = TRUE), filename)
}

#' GitLab Report for lint results
#'
#' Generate a report of the linting results using the
#' [GitLab](https://docs.gitlab.com/ci/testing/code_quality/#code-quality-report-format) format.
#'
#' @details
#' lintr only supports three severity types ("style", "warning", and "error")
#' while the GitLab format supports five ("info", "minor", "major", "critical",
#' and "blocker"). The types "style", "warning", and "error" are mapped to
#' the GitLab types "info", "major", and "blocker", respectively. The GitLab
#' types "minor" and "critical" are ignored.
#'
#' @param lints The linting results
#' @param filename The file name of the output report
#' @export
gitlab_output <- function(lints, filename = "lintr_results.json") {
  if (!inherits(lints, "lints")) {
    cli_abort("{.arg lints} must be a {.cls lints} object, not {.obj_type_friendly {lints}}.")
  }
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    cli_abort("{.pkg jsonlite} is required to produce Gitlab reports. Please install to continue.") # nocov
  }

  # Format
  # (copied from https://docs.gitlab.com/ci/testing/code_quality/#code-quality-report-format)
  # ==============================
  # description          String   A human-readable description of the code quality violation.
  # check_name           String   A unique name representing the check, or rule, associated with this violation.
  # fingerprint          String   A unique fingerprint to identify this specific code quality violation, such as a hash
  #                               of its contents.
  # location.path        String   The file containing the code quality violation, expressed as a relative path in the
  #                               repository. Do not prefix with ./.
  # location.lines.begin
  # -or-                 Integer  The line on which the code quality violation occurred.
  # location.positions.begin.line
  #
  # severity             String   The severity of the violation, can be one of info, minor, major, critical, or blocker.

  # Gitlab format as R data structure
  res <-
    lapply(
      lints,
      function(lint) {
        with(
          lint,
          list(
            description = message,
            check_name = linter,
            fingerprint =  digest::digest(line, algo = "sha1"),
            location = list(
              path = filename,
              lines = list(
                begin = line_number
              )
            ),
            severity = switch(type,
              error = "blocker",
              warning = "major",
              "info"
            )
          )
        )
      }
    )

  write(jsonlite::toJSON(res, pretty = TRUE, auto_unbox = TRUE), filename)
}

highlight_string <- function(message, column_number = NULL, ranges = NULL) {
  maximum <- max(column_number, unlist(ranges))

  line <- fill_with(" ", maximum)

  for (range in ranges) {
    substr(line, range[1L], range[2L]) <- fill_with("~", range[2L] - range[1L] + 1L)
  }

  substr(line, column_number, column_number + 1L) <- "^"

  line
}

fill_with <- function(character = " ", length = 1L) {
  paste(collapse = "", rep.int(character, length))
}

maybe_append_condition_lints <- function(lints, source_expression, lint_cache, filename) {
  error <- source_expression$error
  if (is_lint(error)) {
    error$linter <- "error"
    lints[[length(lints) + 1L]] <- error

    if (!is.null(lint_cache)) {
      cache_lint(lint_cache, list(filename = filename, content = ""), "error", error)
    }
  }
  for (l in source_expression$warning) {
    l$linter <- "parser_warning_linter"
    lints[[length(lints) + 1L]] <- l

    if (!is.null(lint_cache)) {
      cache_lint(lint_cache, list(filename = filename, content = ""), "parser_warning_linter", l)
    }
  }
  lints
}

get_lines <- function(filename, text, needs_tempfile = FALSE) {
  encoding <- NULL
  if (!is.null(text)) {
    text <- paste(text, collapse = "\n")
    lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
    if (!needs_tempfile && nzchar(text)) {
      attr(lines, "terminal_newline") <- endsWith(text, "\n")
    }
  } else if (re_matches(filename, rex(newline))) {
    lines <- strsplit(gsub("\n$", "", filename), "\n", fixed = TRUE)[[1L]]
  } else {
    lines <- read_lines(filename)
    encoding <- settings$encoding
  }

  ensure_utf8(lines, encoding)
}

zap_temp_filename <- function(res, needs_tempfile) {
  if (needs_tempfile) {
    for (i in seq_along(res)) {
      res[[i]][["filename"]] <- "<text>"
    }
  }
  res
}
