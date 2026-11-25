#' Read lintr settings
#'
#' Lintr searches for settings for a given source file in the following order:
#'  1. options defined as `linter.setting`.
#'  2. `linter_file` in the same directory
#'  3. `linter_file` in the project directory
#'  4. `linter_file` in the user home directory
#'  5. [default_settings()]
#'
#' The default linter_file name is `.lintr` but it can be changed with option `lintr.linter_file`
#'   or the environment variable `R_LINTR_LINTER_FILE`
#' This file is a DCF file, see [base::read.dcf()] for details.
#' Here is an example of a `.lintr` file:
#'
#'  ```
#'  linters: linters_with_defaults(
#'      any_duplicated_linter(),
#'      any_is_na_linter(),
#'      backport_linter("oldrel-4", except = c("R_user_dir", "str2lang")),
#'      line_length_linter(120L),
#'      missing_argument_linter(),
#'      unnecessary_concatenation_linter(allow_single_expression = FALSE),
#'      yoda_test_linter()
#'    )
#'  exclusions: list(
#'      "inst/doc/creating_linters.R" = 1,
#'      "inst/example/bad.R",
#'      "tests/testthat/default_linter_testcode.R",
#'      "tests/testthat/dummy_packages"
#'    )
#'  ```
#'
#' DCF settings are evaluated in a restricted environment: they can only call lintr linters, the
#'   helpers that build them (e.g. [linters_with_defaults()], [modify_defaults()]) and a few
#'   side-effect-free base functions such as `c()`, `list()`, `paste0()` and `file.path()`.
#'
#' Experimentally, we also support keeping the config in a plain R file. `.lintr.R` is never looked
#'   up automatically (sourcing it would run a repository's R code); an R config is only read when
#'   `lintr.linter_file` names a file ending in `.R`.
#' We are still deciding the future of config support in lintr, so user feedback is welcome.
#'   The advantage of R is that it maps more closely to how the configs are actually stored,
#'   whereas the DCF approach requires somewhat awkward formatting of parseable R code within
#'   valid DCF key-value pairs. The main disadvantage of the R file is it might be _too_ flexible,
#'   with users tempted to write configs with side effects causing hard-to-detect bugs or
# "   otherwise "abusing" the ability to evaluate generic R code. Other recursive key-value stores
#'   like YAML could work, but require new dependencies and are harder to parse
#'   both programmatically and visually.
#' Here is an example of an R config file:
#'
#'  ```r
#'  linters <- linters_with_defaults(
#'      any_duplicated_linter(),
#'      any_is_na_linter(),
#'      backport_linter("oldrel-4", except = c("R_user_dir", "str2lang")),
#'      line_length_linter(120L),
#'      missing_argument_linter(),
#'      unnecessary_concatenation_linter(allow_single_expression = FALSE),
#'      yoda_test_linter()
#'    )
#'  exclusions <- list(
#'      "inst/doc/creating_linters.R" = 1,
#'      "inst/example/bad.R",
#'      "tests/testthat/default_linter_testcode.R",
#'      "tests/testthat/dummy_packages"
#'    )
#'  ```
#'
#' @param filename Source file to be linted.
#' @param call Passed to malformed to ensure linear trace.
read_settings <- function(filename, call = parent.frame()) {
  reset_settings()

  # doing lint(text=) should read settings from the current directory, #2847
  location <- if (missing(filename)) "." else filename
  config_file <- find_config(location)
  default_encoding <- find_default_encoding(location)
  if (!is.null(default_encoding)) {
    # Locally override the default for encoding if we found a smart default
    default_settings[["encoding"]] <- default_encoding
  }

  config <- read_config_file(config_file, call = call)
  validate_config_file(config, config_file, default_settings)

  for (setting in names(default_settings)) {
    value <- get_setting(setting, config, default_settings)
    if (setting == "exclusions") {
      if (!is.null(config_file)) {
        root <- dirname(config_file)
      } else {
        root <- getwd()
      }
      value <- normalize_exclusions(value, root = root)
    }

    settings[[setting]] <- value
  }
}

#' @param call Passed to malformed to ensure linear trace.
#' @noRd
read_config_file <- function(config_file, call = parent.frame()) {
  if (is.null(config_file)) {
    return(NULL)
  }

  # clickable link for eventual error messages.
  malformed_file <- link_config_file(config_file) # nolint: object_usage_linter. TODO(#2252).
  config <- new.env()
  if (endsWith(config_file, ".R")) {
    load_config <- function(file) sys.source(file, config, keep.source = FALSE, keep.parse.data = FALSE)
    malformed <- function(e) {
      cli_abort(
        "Malformed config file ({malformed_file}), ensure it is valid R syntax.",
        parent = e,
        call = call
      )
    }
  } else {
    load_config <- function(file) {
      dcf_values <- read.dcf(file, all = TRUE)
      setting_env <- config_setting_env()
      for (setting in names(dcf_values)) {
        parsed_setting <- withCallingHandlers(
          str2lang(dcf_values[[setting]]),
          error = function(e) {
            cli_abort(
              "Malformed config setting {.field {setting}}:",
              parent = e
            )
          }
        )
        # https://adv-r.hadley.nz/conditions.html
        setting_value <- withCallingHandlers(
          tryCatch(
            eval(parsed_setting, setting_env),
            error = function(e) {
              outside_sandbox <- !all(setdiff(all.names(parsed_setting), "lintr") %in% names(setting_env))
              cli_abort(
                c(
                  "Error from config setting {.code {setting}}.",
                  i = if (outside_sandbox) {
                    "DCF config settings can only call lintr linters, their helpers and a few base functions."
                  }
                ),
                parent = e
              )
            }
          ),
          warning = function(w) {
            cli_warn(
              "Warning from config setting {.code {setting}}.",
              parent = w
            )
            invokeRestart("muffleWarning")
          }
        )
        assign(setting, setting_value, envir = config)
      }
    }
    malformed <- function(e) {
      cli_abort(
        "Malformed config file ({malformed_file}):",
        parent = e,
        call = call
      )
    }
  }
  # https://adv-r.hadley.nz/conditions.html
  withCallingHandlers(
    tryCatch(
      load_config(config_file),
      error = malformed
    ),
    warning = function(w) {
      cli_warn(
        "Warning encountered while loading config:",
        parent = w
      )
      invokeRestart("muffleWarning")
    }
  )
  config
}

# CodeFactor: .lintr comes from analysed repositories, so its settings may only call linters
#   and the helpers that build them.
config_setting_env <- function() {
  exports <- getNamespaceExports("lintr")
  # all_linters(), linters_with_tags(), available_linters() and available_tags() are added below as
  #   wrappers that pin `packages =`.
  helpers <- c(
    "default_linters", "linters_with_defaults", "modify_defaults",
    "all_undesirable_functions", "default_undesirable_functions", "all_undesirable_operators",
    "default_undesirable_operators", "make_linter_from_xpath", "make_linter_from_function_xpath"
  )
  lintr_names <- c(exports[endsWith(exports, "_linter")], helpers)
  # Side-effect-free base helpers and constants that real configs use, e.g. T, letters or file.path().
  base_names <- c(
    "c", "list", "(", "{", "[", "[[", "$", "-", "+", "*", "/", "^", "%%", "!", ":", "==", "!=", "<", ">", "<=", ">=",
    "&", "|", "&&", "||", "T", "F", "letters", "LETTERS", "paste0", "paste", "sprintf", "file.path", "setdiff",
    "union", "intersect", "%in%", "names", "as.list", "unlist", "rep", "seq", "seq_len", "seq_along",
    "character", "numeric", "integer", "logical"
  )
  env <- list2env(
    c(mget(lintr_names, envir = asNamespace("lintr")), mget(base_names, envir = baseenv())),
    parent = emptyenv()
  )
  # `packages =` would load (and run linter factories from) any installed package, so pin it.
  env$linters_with_tags <- function(tags, ..., packages = "lintr") {
    check_config_packages(packages, "lintr")
    linters_with_tags(tags, ..., packages = packages)
  }
  env$all_linters <- function(..., packages = "lintr") env$linters_with_tags(NULL, ..., packages = packages)
  # These only read another package's linters.csv, but keep one rule: configs only see lintr's own linters.
  env$available_linters <- function(packages = "lintr", ...) {
    check_config_packages(packages, "lintr")
    available_linters(packages = packages, ...)
  }
  env$available_tags <- function(packages = "lintr") {
    check_config_packages(packages, "lintr")
    available_tags(packages = packages)
  }
  overwrite_packages <- eval(formals(object_overwrite_linter)$packages)
  env$object_overwrite_linter <- function(packages = overwrite_packages, ...) {
    check_config_packages(packages, c(overwrite_packages, "datasets", "lintr"))
    object_overwrite_linter(packages = packages, ...)
  }
  env[["::"]] <- function(pkg, name) {
    pkg <- as.character(substitute(pkg))
    name <- as.character(substitute(name))
    if (identical(pkg, "lintr")) {
      fun <- get0(name, envir = env, inherits = FALSE)
      if (!is.null(fun)) {
        return(fun)
      }
      if (!name %in% exports) {
        cli_abort("`lintr::{name}` is not an exported lintr function", call = NULL)
      }
    }
    cli_abort("`{pkg}::{name}` cannot be used in DCF config settings", call = NULL)
  }
  env
}

check_config_packages <- function(packages, allowed) {
  if (!is.character(packages) || !all(packages %in% allowed)) {
    cli_abort("`packages` in DCF config settings can only name: {toString(allowed)}", call = NULL)
  }
}

validate_config_file <- function(config, config_file, defaults) {
  matched <- names(config) %in% names(defaults)
  if (!all(matched)) {
    unused_settings <- names(config)[!matched] # nolint: object_usage_linter. TODO(#2252).
    config_link <- link_config_file(config_file) # nolint: object_usage_linter. TODO(#2252).
    cli_warn("Found unused settings in config file ({config_link}): {.field unused_settings}")
  }

  validate_regex(config,
    c("exclude", "exclude_next", "exclude_start", "exclude_end", "exclude_linter", "exclude_linter_sep")
  )
  validate_character_string(config, c("encoding", "cache_directory"))
  validate_true_false(config, "error_on_lint")
  validate_linters(config$linters)
  validate_exclusions(config$exclusions)
}

is_character_string <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
# perl=TRUE matches rex::re_matches()
is_valid_regex <- function(str) !inherits(tryCatch(grepl(str, "", perl = TRUE), condition = identity), "condition")
is_single_regex <- function(x) is_character_string(x) && is_valid_regex(x)
is_true_false <- function(x) is.logical(x) && length(x) == 1L && !is.na(x)

validate_keys <- function(config, keys, test, what) {
  for (key in keys) {
    val <- config[[key]]
    if (is.null(val)) {
      next
    }
    if (!test(val)) {
      cli_abort(c(
        i = "Setting {.code {key}} should be {.strong {what}}.",
        x = "Instead, it is {.field {val}}."
      ))
    }
  }
}

validate_regex <- function(config, keys) {
  validate_keys(config, keys, is_single_regex, "a single regular expression")
}

validate_character_string <- function(config, keys) {
  validate_keys(config, keys, is_character_string, "a character string")
}

validate_true_false <- function(config, keys) {
  validate_keys(config, keys, is_true_false, "TRUE or FALSE")
}

validate_linters <- function(linters) {
  if (is.null(linters)) {
    return(invisible())
  }

  is_linters <- vapply(linters, is_linter, logical(1L))
  if (!all(is_linters)) {
    non_linters <- which(!is_linters) # nolint: object_usage_linter. TODO(#2252).
    cli_abort(c(
      i = "Setting {.arg linters} should be a list of linters.",
      x = "Found non-linters at elements: {.str {non_linters}}."
    ))
  }
}

validate_exclusions <- function(exclusions) {
  if (is.null(exclusions)) {
    return(invisible())
  }

  exclusion_names <- names2(exclusions)
  has_names <- nzchar(exclusion_names)
  unnamed_is_string <-
    vapply(exclusions[!has_names], \(x) is.character(x) && length(x) == 1L && !is.na(x), logical(1L))
  if (!all(unnamed_is_string)) {
    problematic_entries <- which(!has_names)[!unnamed_is_string] # nolint: object_usage_linter. TODO(#2252).
    cli_abort(c(
      i = "Unnamed entries of setting {.arg exclusions} should be strings naming files or directories.",
      x = "Check exclusions: {.str {problematic_entries}}."
    ))
  }
  for (ii in which(has_names)) validate_named_exclusion(exclusions, ii)
}

validate_named_exclusion <- function(exclusions, idx) {
  entry <- exclusions[[idx]]
  if (is.list(entry)) {
    valid_entry <- vapply(entry, \(x) is.numeric(x) && !anyNA(x), logical(1L))
  } else {
    valid_entry <- is.numeric(entry) && !anyNA(entry)
  }
  if (!all(valid_entry)) {
    cli_abort(c(
      i = "Named entries of setting {.arg exclusions} should designate line numbers for exclusion.",
      x = "Check exclusions: {idx}."
    ))
  }
}

lintr_option <- function(setting, default = NULL) getOption(paste0("lintr.", setting), default)

get_setting <- function(setting, config, defaults) {
  lintr_option(setting) %||% config[[setting]] %||% defaults[[setting]]
}

reset_settings <- function() list2env(default_settings, envir = settings)

find_default_encoding <- function(filename) {
  filename |>
    find_package(allow_rproj = TRUE) |>
    find_rproj_at() |>
    get_encoding_from_dcf()
}

get_encoding_from_dcf <- function(file) {
  if (length(file) == 0L) {
    return(NULL)
  }

  encodings <- tryCatch(
    unname(drop(read.dcf(file, "Encoding"))),
    error = \(e) NULL,
    warning = \(e) NULL
  )

  encodings <- encodings[!is.na(encodings)]
  if (length(encodings) > 0L) {
    return(encodings[1L])
  }

  NULL
}

link_config_file <- function(path) {
  cli::style_hyperlink(
    cli::col_blue(basename(path)),
    paste0("file://", path)
  )
}
