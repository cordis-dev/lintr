# content is the file content from readLines
extract_r_source <- function(filename, lines, error = identity) {
  pattern <- get_knitr_pattern(filename, lines)
  if (is.null(pattern$chunk.begin) || is.null(pattern$chunk.end)) {
    return(lines)
  }

  # mask non-source lines by NA, but keep total line count identical so the line number for EOF is correct, see #1400
  output_env <- new.env(parent = emptyenv())
  output_env$output <- rep.int(NA_character_, length(lines))

  chunks <- tryCatch(get_chunk_positions(pattern = pattern, lines = lines), error = error)
  if (is_error(chunks) || is_lint(chunks)) {
    assign("e", chunks, envir = parent.frame())
    # error, so return empty code
    return(output_env$output)
  }

  # no chunks found, so just return the lines
  if (length(chunks[["starts"]]) == 0L || length(chunks[["ends"]]) == 0L) {
    return(output_env$output)
  }

  Map(
    function(start, end, indent) {
      line_seq <- seq(start + 1L, end - 1L)
      chunk_code <- lines[line_seq]
      output_env$output[line_seq] <- if (indent > 0L) substr(chunk_code, indent + 1L, nchar(chunk_code)) else chunk_code
    },
    chunks[["starts"]],
    chunks[["ends"]],
    chunks[["indents"]]
  )
  # drop <<chunk>> references, too
  is.na(output_env$output) <- grep(pattern$ref.chunk, output_env$output)
  replace_prefix(output_env$output, pattern$chunk.code)
}

get_knitr_pattern <- function(filename, lines) {
  # Early return if the source code is parseable as plain R code.
  # Otherwise, R code containing a line which matches any knitr pattern will be treated as a knitr file.
  # See #1406 for details.
  if (parsable(lines)) {
    return(NULL)
  }
  # suppressWarnings for #1920. TODO(michaelchirico): this is a bit sloppy -- we ignore
  #   warnings here because encoding issues are caught later and that code path handles them
  #   correctly by converting to a lint. It would require some refactoring to get that
  #   right here as well, but it would avoid the duplication.
  pattern <- withCallingHandlers(
    ("knitr" %:::% "detect_pattern")(lines, tolower(xfun::file_ext(filename))),
    warning = function(cond) {
      if (!grepl("invalid UTF-8", conditionMessage(cond), fixed = TRUE)) {
        cli_warn(cond) # nocov. No known way to reach here.
      }
      invokeRestart("muffleWarning")
    }
  )
  if (!is.null(pattern)) {
    knitr::all_patterns[[pattern]]
  } else {
    NULL
  }
}

get_chunk_positions <- function(pattern, lines) {
  starts <- filter_chunk_start_positions(
    starts = grep(pattern$chunk.begin, lines, perl = TRUE),
    lines = lines,
    pattern = pattern
  )
  ends <- filter_chunk_end_positions(
    starts = starts,
    ends = grep(pattern$chunk.end, lines, perl = TRUE)
  )
  # only keep those blocks that contain at least one line of code
  nonempty_keep <- which(ends - starts > 1L)

  starts <- starts[nonempty_keep]
  ends <- ends[nonempty_keep]

  eval_keep <- vapply(
    seq_along(starts),
    \(ii) is_eval_chunk(starts[ii], ends[ii], lines, pattern),
    logical(1L)
  )
  starts <- starts[eval_keep]
  ends <- ends[eval_keep]

  # Check indent on all lines in the chunk to allow for staggered indentation within a chunk;
  #   set the initial column to the leftmost one within each chunk (including the start+end gates). See tests.
  # use 'ws_re' to make clear that we're matching knitr's definition of initial whitespace.
  ws_re <- sub("```.*", "", pattern$chunk.begin)
  extract_min_chunk_indent <- function(start, end) {
    indents <- attr(regexpr(ws_re, lines[start:end], perl = TRUE), "match.length")
    min(indents)
  }
  # NB: min() guarantees length(indents) == length(starts)
  indents <- unlist(Map(extract_min_chunk_indent, starts, ends))
  list(starts = starts, ends = ends, indents = indents)
}

filter_chunk_start_positions <- function(starts, lines, pattern) {
  # keep blocks that set an R engine (and so contain evaluated R code)
  starts[is_r_chunk_header(lines[starts], pattern = pattern)]
}

filter_chunk_end_positions <- function(starts, ends) {
  # In a valid file, possibly with plain-code-blocks,
  # - there should be at least as many ends as starts
  # In Rmarkdown and Quarto, unevaluated blocks may open & close with the same ``` pattern
  # that defines the end-pattern for an evaluated block

  # This returns the first end-position that succeeds each start-position
  # starts (1, 3, 5, 7,        11)  --> (1, 3, 5, 7, 11)
  # ends   (2, 4, 6, 8, 9, 10, 12)  --> (2, 4, 6, 8, 12) # return this
  length_difference <- length(ends) - length(starts)
  if (length_difference == 0L && all(ends > starts)) {
    return(ends)
  }

  positions <- sort(c(starts = starts, ends = ends))
  code_start_indexes <- grep("starts", names(positions), fixed = TRUE)

  code_ends <- positions[pmin(1L + code_start_indexes, length(positions))]

  bad_end_indexes <- grep("starts", names(code_ends), fixed = TRUE)
  if (length(bad_end_indexes) > 0L) {
    bad_start_positions <- positions[code_start_indexes[bad_end_indexes]]
    # This error message is formatted like a parse error; don't use {cli}
    stop(sprintf( # nolint: undesirable_function_call_linter.
      "<rmd>:%1$d:1: Missing chunk end for chunk (maybe starting at line %1$d).\n",
      bad_start_positions[1L]
    ), call. = FALSE)
  }

  code_ends
}

is_r_chunk_header <- function(start_lines, pattern = knitr::all_patterns$md) {
  if (length(start_lines) == 0L) {
    return(logical())
  }

  params_src <- trimws(gsub(pattern$chunk.begin, "\\1", start_lines))

  if (identical(pattern, knitr::all_patterns$md)) {
    engines <- sub("^([a-zA-Z0-9_]+).*$", "\\1", params_src)
    params_src <- sub("^[a-zA-Z0-9_]+", "", params_src)
    is_r <- tolower(engines) == "r"
  } else {
    is_r <- rep(TRUE, length(start_lines))
  }

  has_explicit_engine <- grepl(rex(boundary, "engine", any_spaces, "="), start_lines)
  if (!any(has_explicit_engine)) {
    return(is_r)
  }

  explicit_engines <- vapply(
    params_src[has_explicit_engine],
    \(p) chunk_engine(chunk_header_options(p)[["engine"]]) %||% "",
    character(1L),
    USE.NAMES = FALSE
  )
  has_valid_engine <- nzchar(explicit_engines)
  explicit_idx <- which(has_explicit_engine)[has_valid_engine]
  is_r[explicit_idx] <- tolower(explicit_engines[has_valid_engine]) == "r"
  is_r
}

# CodeFactor: chunk options come from the linted document, so they are parsed but never evaluated.
#   xfun::csv_options() (also used by xfun::divide_chunk()) eval()s `alist(<options>)`, so a header like
#   `{r, a=1); system("..."); alist(b=2}` would run, and xfun's YAML fallback (without the yaml package)
#   evaluates `!expr` values.
# Options of a chunk header as unevaluated values, like alist(); NULL if they can't be parsed
chunk_header_options <- function(params) {
  expr <- tryCatch(
    str2lang(paste0("alist(", quote_chunk_label(params), ")")),
    error = \(e) NULL
  )
  if (!is.call(expr) || !identical(expr[[1L]], as.name("alist"))) {
    return(NULL)
  }
  # an option without a value (`eval=`) is the empty symbol, which errors once it is used
  Filter(\(arg) !identical(arg, quote(expr = )), as.list(expr)[-1L])
}

# The engine named by an unevaluated `engine` option (a string or symbol); NULL for anything else, e.g. a call
chunk_engine <- function(engine) {
  if (is.name(engine) || is_character_string(engine)) {
    as.character(engine)
  }
}

# as xfun's quote_label(): quote a leading label that has no `=`, e.g. `r my label, eval = FALSE`
quote_chunk_label <- function(x) {
  x <- sub("^[[:space:]]*,?", "", x)
  if (grepl("^[[:space:]]*[^'\"](,|[[:space:]]*$)", x)) {
    sub("^[[:space:]]*([^'\"])(,|[[:space:]]*$)", "'\\1'\\2", x)
  } else if (grepl("^[[:space:]]*[^'\"](,|[^=]*(,|[[:space:]]*$))", x)) {
    sub("^[[:space:]]*([^'\"][^=]*)(,|[[:space:]]*$)", "'\\1'\\2", x)
  } else {
    x
  }
}

# `#| ` options at the start of a chunk body, as xfun::divide_chunk() finds them: YAML (`#| eval: false`) if the
#   first line looks like YAML, else header style (`#| eval = FALSE`). YAML values stay strings except booleans.
chunk_body_options <- function(code) {
  n_options <- match(FALSE, startsWith(code, "#| "), nomatch = length(code) + 1L) - 1L
  if (n_options == 0L) {
    return(NULL)
  }
  option_lines <- substring(code[seq_len(n_options)], 4L)
  yaml_key <- "^([^ :]+):([[:space:]]|$)"
  if (!grepl(yaml_key, option_lines[1L])) {
    return(chunk_header_options(paste(option_lines, collapse = "\n")))
  }

  # drop comment lines (`#| # note`)
  option_lines <- option_lines[!startsWith(trimws(option_lines), "#")]
  is_key <- grepl(yaml_key, option_lines)
  line_values <- trimws(ifelse(is_key, sub("^[^:]*:", "", option_lines), option_lines))
  # a quoted YAML scalar is a string, never a boolean; a `#` inside the quotes is not a comment
  quoted_pattern <- "^([\"'])(.*?)\\1([[:space:]]+#.*)?$"
  # drop a trailing YAML comment (`eval: false # skip`)
  line_unquoted <- !grepl(quoted_pattern, line_values, perl = TRUE)
  line_values[line_unquoted] <- sub("(^|[[:space:]]+)#.*$", "", line_values[line_unquoted])
  # other lines continue the value of the key above (`eval:` then an indented `false`), folded as YAML does
  entry <- cumsum(is_key)
  yaml_values <- vapply(
    split(line_values[entry > 0L], entry[entry > 0L]),
    \(values) paste(values[nzchar(values)], collapse = " "),
    character(1L),
    USE.NAMES = FALSE
  )
  option_lines <- option_lines[is_key]
  is_quoted <- grepl(quoted_pattern, yaml_values, perl = TRUE)
  yaml_values[is_quoted] <- sub(quoted_pattern, "\\2", yaml_values[is_quoted], perl = TRUE)
  # `!expr` values are never evaluated; only a literal FALSE/TRUE is recognized
  yaml_values <- sub("^!expr[[:space:]]+(FALSE|F)$", "false", yaml_values)
  yaml_values <- sub("^!expr[[:space:]]+(TRUE|T)$", "true", yaml_values)
  yaml_values <- Map(yaml_values, is_quoted, f = \(value, quoted) {
    lower_value <- tolower(value)
    if (quoted) {
      value
    } else if (lower_value %in% c("true", "yes", "on")) {
      TRUE
    } else if (lower_value %in% c("false", "no", "off")) {
      FALSE
    } else {
      value
    }
  })
  names(yaml_values) <- sub(paste0(yaml_key, ".*"), "\\1", option_lines)
  yaml_values
}

is_eval_chunk <- function(start, end, lines, pattern) {
  header <- lines[start]
  # essentially knitr:::extract_params_src
  params_src <- trimws(gsub(pattern$chunk.begin, "\\1", header))
  if (identical(pattern, knitr::all_patterns$md)) {
    # as knitr:::parse_block(), drop the leading engine name, e.g. `r` in `{r eval=FALSE}`
    params_src <- sub("^[a-zA-Z0-9_]+", "", params_src)
  }
  header_params <- chunk_header_options(params_src)

  code <- lines[(start + 1L):(end - 1L)]
  body_params <- chunk_body_options(code)

  # [[ ]], not $, which would partially match e.g. `engine.path`
  engine <- chunk_engine(body_params[["engine"]] %||% header_params[["engine"]])
  if (!is.null(engine) && tolower(engine) != "r") {
    return(FALSE)
  }

  eval_value <- body_params[["eval"]] %||% header_params[["eval"]]
  # nolint next: T_and_F_symbol_linter.
  if (identical(eval_value, quote(F))) {
    return(FALSE)
  }
  !isFALSE(eval_value)
}

replace_prefix <- function(lines, prefix_pattern) {
  if (is.null(prefix_pattern)) {
    return(lines)
  }

  m <- gregexpr(prefix_pattern, lines)
  non_na <- !is.na(m)

  prefix_lengths <- lapply(regmatches(lines[non_na], m[non_na]), nchar)
  regmatches(lines[non_na], m[non_na]) <- lapply(prefix_lengths, strrep, x = " ")

  lines
}
