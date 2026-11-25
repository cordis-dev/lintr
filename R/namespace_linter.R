#' Namespace linter
#'
#' Check for missing packages and symbols in namespace calls.
#' Packages used in user code are never loaded: `check_exports=TRUE` and `check_nonexports=TRUE` read the
#' installed package's metadata instead (or use its namespace if it is already loaded). A package that is not
#' installed is reported, and its symbols are not checked. Symbols created only while a package loads
#' (e.g. by `.onLoad()` or `useDynLib(.registration = TRUE)`) can't be seen this way, so for such packages
#' those checks are skipped.
#'
#' @param check_exports Check if `symbol` is exported from `namespace` in `namespace::symbol` calls.
#' @param check_nonexports Check if `symbol` exists in `namespace` in `namespace:::symbol` calls.
#'
#' @examples
#' # will produce lints
#' lint(
#'   text = "xyzxyz::sd(c(1, 2, 3))",
#'   linters = namespace_linter()
#' )
#'
#' lint(
#'   text = "stats::ssd(c(1, 2, 3))",
#'   linters = namespace_linter()
#' )
#'
#' # okay
#' lint(
#'   text = "stats::sd(c(1, 2, 3))",
#'   linters = namespace_linter()
#' )
#'
#' lint(
#'   text = "stats::ssd(c(1, 2, 3))",
#'   linters = namespace_linter(check_exports = FALSE)
#' )
#'
#' lint(
#'   text = "stats:::ssd(c(1, 2, 3))",
#'   linters = namespace_linter(check_nonexports = FALSE)
#' )
#'
#' @evalRd rd_tags("namespace_linter")
#' @seealso [linters] for a complete list of linters available in lintr.
#' @export
namespace_linter <- function(check_exports = TRUE, check_nonexports = TRUE) {
  Linter(linter_level = "file", function(source_expression) {
    xml <- source_expression$full_xml_parsed_content

    ns_nodes <- xml_find_all_(xml, "//NS_GET | //NS_GET_INT")

    if (length(ns_nodes) == 0L) {
      return(list())
    }

    ## Case 1: pkg is uninstalled in pkg::foo

    package_nodes <- xml_find_all_(ns_nodes, "preceding-sibling::*[1]")
    packages <- get_r_string(package_nodes)

    lints <- list()

    # run here, not in the factory, to allow for run- vs. "compile"-time differences in available packages
    installed_packages <- .packages(all.available = TRUE)
    installed <- packages %in% installed_packages

    if (!all(installed)) {
      lints <- c(lints, xml_nodes_to_lints(
        package_nodes[!installed],
        source_expression = source_expression,
        lint_message = sprintf("Package '%s' is not installed.", packages[!installed]),
        type = "warning"
      ))

      ns_nodes <- ns_nodes[installed]
      packages <- packages[installed]
      package_nodes <- package_nodes[installed]
    }

    if (length(packages) == 0L) {
      return(lints)
    }

    ## Case 2/3/4/5: problems with foo in pkg::foo / pkg:::foo

    # run here, not in the factory, to allow for run- vs. "compile"-time differences in package structure
    # CodeFactor: `pkg` comes from the linted code, so its names are read without loading it (see namespace.R);
    #   a package whose metadata can't be read is skipped rather than aborting the lint.
    unique_packages <- unique(packages)
    namespaces <- lapply(unique_packages, installed_namespace_info)[match(packages, unique_packages)]
    readable <- !vapply(namespaces, is.null, logical(1L))
    ns_nodes <- ns_nodes[readable]
    packages <- packages[readable]
    namespaces <- namespaces[readable]
    if (length(packages) == 0L) {
      return(lints)
    }

    ns_get <- xml_text(ns_nodes) == "::"
    symbol_nodes <- xml_find_all_(ns_nodes, "following-sibling::*[1]")
    symbols <- get_r_string(symbol_nodes)
    symbols <- sub("^`(.*)`$", "\\1", symbols)

    if (check_nonexports) {
      lints <- c(lints, build_ns_get_int_lints(
        packages[!ns_get],
        symbols[!ns_get],
        symbol_nodes[!ns_get],
        namespaces[!ns_get],
        source_expression
      ))
    }

    if (check_exports) {
      lints <- c(lints, build_ns_get_lints(
        packages[ns_get],
        symbols[ns_get],
        symbol_nodes[ns_get],
        namespaces[ns_get],
        source_expression
      ))
    }

    pkg_path <- find_package(source_expression$filename)
    # an import inside `if ()` may be inactive, and then dropping `pkg::` would break the call
    ns_imports <- namespace_imports(pkg_path, conditional = FALSE)
    if (nrow(ns_imports) == 0L) {
      return(lints)
    }

    is_imported <- vapply(
      seq_along(symbols),
      \(ii) any(ns_imports$pkg == packages[ii] & ns_imports$fun == symbols[ii]),
      logical(1L)
    )
    if (any(is_imported)) {
      lints <- c(lints, xml_nodes_to_lints(
        symbol_nodes[is_imported],
        source_expression = source_expression,
        lint_message = sprintf(
          "Don't use `%s` to access %s, which is already imported from %s.",
          ifelse(ns_get[is_imported], "::", ":::"), symbols[is_imported], packages[is_imported]
        ),
        type = "warning"
      ))
    }

    lints
  })
}

namespace_symbols <- function(ns, exported = TRUE) {
  if (exported) {
    c(ns$exports, ns$lazydata)
  } else {
    ns$objects %||% ls(ns$env, all.names = TRUE)
  }
}
is_in_pkg <- function(symbols, namespaces, exported = TRUE) {
  vapply(
    seq_along(symbols),
    \(ii) symbols[[ii]] %in% namespace_symbols(namespaces[[ii]], exported = exported),
    logical(1L)
  )
}

build_ns_get_int_lints <- function(packages, symbols, symbol_nodes, namespaces, source_expression) {
  ## Case 2: foo does not exist in pkg:::foo
  # CodeFactor: unless every object of an unloaded package could be read from its metadata (see namespace.R)
  objects_complete <- vapply(namespaces, \(ns) ns$objects_complete, logical(1L))
  non_symbols <- !is_in_pkg(symbols, namespaces, exported = FALSE) & objects_complete
  non_symbols_lints <- xml_nodes_to_lints(
    symbol_nodes[non_symbols],
    source_expression = source_expression,
    lint_message = sprintf("'%s' does not exist in {%s}.", symbols[non_symbols], packages[non_symbols]),
    type = "warning"
  )

  packages <- packages[!non_symbols]
  symbols <- symbols[!non_symbols]
  symbol_nodes <- symbol_nodes[!non_symbols]
  namespaces <- namespaces[!non_symbols]

  ## Case 3: foo is already exported pkg:::foo
  exported <- is_in_pkg(symbols, namespaces)
  exported_lints <- xml_nodes_to_lints(
    symbol_nodes[exported],
    source_expression = source_expression,
    lint_message =
      sprintf("Don't use `:::` to access %s, which is exported from %s.", symbols[exported], packages[exported]),
    type = "warning"
  )

  c(non_symbols_lints, exported_lints)
}

build_ns_get_lints <- function(packages, symbols, symbol_nodes, namespaces, source_expression) {
  ## Case 4: foo is not an export in pkg::foo
  # CodeFactor: unless exportPattern() may match objects that only exist once the package is loaded (see namespace.R)
  exports_complete <- vapply(namespaces, \(ns) ns$exports_complete, logical(1L))
  #   or the generic of an S4 method that may be exported once the package is loaded
  possibly_exported <- vapply(
    seq_along(symbols),
    \(ii) symbols[[ii]] %in% namespaces[[ii]]$possible_exports,
    logical(1L)
  )
  unexported <- !is_in_pkg(symbols, namespaces) & exports_complete & !possibly_exported
  xml_nodes_to_lints(
    symbol_nodes[unexported],
    source_expression = source_expression,
    lint_message = sprintf("'%s' is not exported from {%s}.", symbols[unexported], packages[unexported]),
    type = "warning"
  )
}
