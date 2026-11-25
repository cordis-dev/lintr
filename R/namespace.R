# CodeFactor: the analysed repository chooses the package names seen here (its NAMESPACE, library(pkg), pkg::foo),
#   so this file never evaluates its NAMESPACE and never loads a namespace. parseNamespaceFile() eval()s `if ()`
#   conditions, `except =` and useDynLib() arguments, and loading a namespace runs that package's .onLoad().
#   Installed packages are read from their metadata instead; a namespace that is already loaded is used as is.

# Parse namespace files and return imports exports, methods
# conditional = FALSE leaves out imports inside `if ()`, which may not be active
namespace_imports <- function(path = find_package("."), conditional = TRUE) {
  imports <- lapply(namespace_directives(path, conditional = conditional), \(directive) {
    directive_args <- as.list(directive)[-1L]
    switch(as.character(directive[[1L]]),
      import = {
        is_except <- names2(directive_args) == "except"
        except <- namespace_directive_names(c_args(directive_args[["except"]]))
        do.call(rbind, lapply(namespace_directive_names(directive_args[!is_except]), \(pkg) {
          fun <- setdiff(installed_namespace_info(pkg)$exports, except)
          # relevant only if there are any exported objects
          if (length(fun) > 0L) data.frame(pkg = pkg, fun = fun)
        }))
      },
      importFrom = {
        pkg <- namespace_directive_names(directive_args[1L])
        fun <- namespace_directive_names(directive_args[-1L])
        # test package availability to avoid failing out as in #1360
        if (length(pkg) == 1L && length(fun) > 0L && !is.null(installed_namespace_info(pkg))) {
          data.frame(pkg = pkg, fun = fun)
        }
      },
      NULL
    )
  })

  do.call(rbind, c(list(empty_namespace_data()), imports))
}

# Top-level directives of a NAMESPACE file. An `if ()` condition is never evaluated, so both of its branches are
#   kept, or, with conditional = FALSE, neither.
namespace_directives <- function(path, conditional = TRUE) {
  ns_file <- file.path(path, "NAMESPACE")
  if (length(ns_file) != 1L || !file.exists(ns_file)) {
    return(list())
  }
  exprs <- tryCatch(parse(ns_file, keep.source = FALSE), error = \(e) NULL)
  flatten_namespace_directives(as.list(exprs), conditional = conditional)
}

flatten_namespace_directives <- function(exprs, conditional = TRUE) {
  directives <- lapply(exprs, \(e) {
    if (!is.call(e) || !is.name(e[[1L]])) {
      return(list())
    }
    switch(as.character(e[[1L]]),
      `{` = flatten_namespace_directives(as.list(e)[-1L], conditional = conditional),
      `if` = if (conditional) flatten_namespace_directives(as.list(e)[-(1L:2L)]) else list(),
      list(e)
    )
  })
  unlist(directives, recursive = FALSE)
}

# Names given literally as symbols or strings, e.g. in importFrom(pkg, a, "b"); anything else is skipped
namespace_directive_names <- function(args) {
  as.character(Filter(\(arg) is.name(arg) || is_character_string(arg), args))
}

# the arguments of `c(a, b)`, or the expression itself otherwise
c_args <- function(expr) {
  if (is.call(expr) && identical(expr[[1L]], as.name("c"))) as.list(expr)[-1L] else list(expr)
}

# Exported names, all objects and lazy data of an installed package, or NULL if it is not installed
installed_namespace_info <- function(pkg) {
  if (!is_character_string(pkg) || !grepl("^[[:alpha:]][[:alnum:].]*[[:alnum:]]$", pkg)) {
    return(NULL)
  }
  if (isNamespaceLoaded(pkg)) {
    ns <- asNamespace(pkg)
    # a namespace loaded from a source tree (pkgload::load_all()) has no Meta/nsInfo.rds;
    #   getNamespaceInfo() refuses the base namespace, which exports no S4 methods anyway
    ns_path <- if (identical(pkg, "base")) character() else getNamespaceInfo(ns, "path")
    ns_info_file <- file.path(ns_path, "Meta", "nsInfo.rds")
    return(list(
      exports = getNamespaceExports(ns),
      possible_exports = character(),
      method_generics = installed_method_generics(ns_info_file),
      # NULL: ls() of a large namespace is only needed for pkg:::foo (see namespace_symbols())
      objects = NULL,
      env = ns,
      objects_complete = TRUE,
      exports_complete = TRUE,
      lazydata = names(.getNamespaceInfo(ns, "lazydata"))
    ))
  }
  path <- find.package(pkg, quiet = TRUE)
  if (length(path) == 0L) {
    return(NULL)
  }
  ns_info_file <- file.path(path[[1L]], "Meta", "nsInfo.rds")
  # e.g. R's bundled `translations` directory, which isn't a package; readRDS() would also warn
  if (!file.exists(ns_info_file)) {
    return(NULL)
  }
  # keyed by modification time so a reinstalled package is read again
  cache_key <- paste(ns_info_file, file.mtime(ns_info_file))
  if (!exists(cache_key, envir = installed_namespace_cache, inherits = FALSE)) {
    info <- tryCatch(read_installed_namespace(path[[1L]], pkg, ns_info_file), error = \(e) NULL)
    assign(cache_key, info, envir = installed_namespace_cache)
  }
  installed_namespace_cache[[cache_key]]
}

installed_namespace_cache <- new.env(parent = emptyenv())

# exportMethods of a loaded namespace's installed metadata, cached like installed_namespace_info()
installed_method_generics <- function(ns_info_file) {
  if (length(ns_info_file) != 1L || !file.exists(ns_info_file)) {
    return(character())
  }
  cache_key <- paste("exportMethods", ns_info_file, file.mtime(ns_info_file))
  if (!exists(cache_key, envir = installed_namespace_cache, inherits = FALSE)) {
    generics <- tryCatch(as.character(readRDS(ns_info_file)$exportMethods), error = \(e) character())
    assign(cache_key, generics, envir = installed_namespace_cache)
  }
  installed_namespace_cache[[cache_key]]
}

read_installed_namespace <- function(path, pkg, ns_info_file) {
  ns_info <- readRDS(ns_info_file)
  # sysdata objects live in the namespace too, so they count for pkg:::foo and for exportPattern()
  ns_objects <- c(
    lazy_load_names(path, "R", pkg),
    lazy_load_names(path, "R", "sysdata"),
    # native routines named in useDynLib(pkg, a, b = c)
    unlist(lapply(ns_info$nativeRoutines, \(routines) names(routines$symbolNames)))
  )
  pattern_exports <- unlist(lapply(ns_info$exportPatterns, grep, ns_objects, value = TRUE))
  # exportMethods(foo) also exports foo when, looked up from the namespace, it is an S4 generic (see
  #   loadNamespace()): certainly if the generic is stored in the package or imported by name. Imports of whole
  #   packages and the search path may provide one too; a base function (e.g. Matrix's as.vector) never is one.
  #   Methods for a base primitive (`!`, `%*%`, ...) never export it.
  method_names <- Filter(
    \(name) !is.primitive(get0(name, envir = baseenv(), inherits = FALSE)),
    setdiff(ns_info$exportMethods, ns_info$exports)
  )
  imported_names <- character()
  imports_packages <- FALSE
  for (import in ns_info$imports) {
    # importFrom(pkg, a) is stored as list(pkg, "a"), but import(pkg, except = a) as list(pkg, except = "a")
    what <- if (is.list(import) && length(import) >= 2L && !identical(names(import)[2L], "except")) import[[2L]]
    if (is.character(what)) {
      imported_names <- c(imported_names, names(what), what)
    } else if (!identical(import, "base")) {
      imports_packages <- TRUE
    }
  }
  # importMethodsFrom(pkg, gen) also imports the generic gen itself (see namespaceImportMethods())
  imported_names <- c(
    imported_names,
    unlist(lapply(ns_info$importMethods, \(import) if (length(import) >= 2L) as.character(import[[2L]])))
  )
  method_exports <- intersect(method_names, c(ns_objects, imported_names))
  possible_exports <- setdiff(method_names, method_exports)
  if (!imports_packages) {
    possible_exports <- Filter(\(name) is.null(get0(name, envir = baseenv(), inherits = FALSE)), possible_exports)
  }
  # Objects created only while loading are missing from the metadata: useDynLib(.registration = TRUE) adds
  #   native routines that only the loaded DLL can list, .onLoad() may assign into the namespace and load
  #   actions (stored as `.__A__.<name>`, e.g. Rcpp modules) create objects.
  uses_registration <- vapply(ns_info$nativeRoutines, \(routines) isTRUE(routines$useRegistration), logical(1L))
  objects_complete <- !any(uses_registration) &&
    !".onLoad" %in% ns_objects &&
    !any(startsWith(ns_objects, ".__A__."))
  list(
    exports = unique(c(ns_info$exports, method_exports, pattern_exports)),
    # names that may or may not be exported once the package is loaded
    possible_exports = possible_exports,
    # every generic it has exported S4 methods for (exported or not): calling one uses the package's methods
    method_generics = as.character(ns_info$exportMethods),
    objects = ns_objects,
    objects_complete = objects_complete,
    # exportPattern() may also match those load-time objects
    exports_complete = objects_complete || length(ns_info$exportPatterns) == 0L,
    lazydata = lazy_load_names(path, "data", "Rdata")
  )
}

lazy_load_names <- function(path, dir, name) {
  rdx_file <- file.path(path, dir, paste0(name, ".rdx"))
  if (file.exists(rdx_file)) names(readRDS(rdx_file)$variables) else character()
}

empty_namespace_data <- function() {
  data.frame(pkg = character(), fun = character())
}

# filter namespace_imports() for S3 generics
imported_s3_generics <- function(ns_imports) {
  # `NROW()` for the `NULL` case of 0-export dependencies (cf. #1503)
  is_generic <- vapply(
    seq_len(NROW(ns_imports)),
    function(i) {
      # Only an already loaded namespace is inspected (see the top of this file); the generics a package
      #   registers methods for still come from exported_s3_generics(), i.e. its S3method() directives.
      if (!isNamespaceLoaded(ns_imports$pkg[i])) {
        return(FALSE)
      }
      fun_obj <- get0(ns_imports$fun[i], envir = asNamespace(ns_imports$pkg[i]))
      is.function(fun_obj) && is_s3_generic(fun_obj)
    },
    logical(1L)
  )

  ns_imports[is_generic, ]
}

exported_s3_generics <- function(path = find_package(".")) {
  generics <- unlist(lapply(namespace_directives(path), \(directive) {
    if (identical(directive[[1L]], as.name("S3method")) && length(directive) >= 2L) {
      generic <- directive[[2L]]
      # delayed registration, e.g. S3method(knitr::knit_print, cls) as written by roxygen's @exportS3Method pkg::gen
      if (is.call(generic) && identical(generic[[1L]], as.name("::")) && length(generic) == 3L) {
        generic <- generic[[3L]]
      }
      namespace_directive_names(list(generic))
    }
  }))

  if (length(generics) == 0L) {
    return(empty_namespace_data())
  }

  data.frame(pkg = basename(path), fun = unique(generics))
}

is_s3_generic <- function(fun) {
  # Inspired by `utils::isS3stdGeneric`, though it will detect functions that
  # have `useMethod()` in places other than the first expression.
  bdexpr <- body(fun)
  while (is.call(bdexpr) && bdexpr[[1L]] == "{") bdexpr <- bdexpr[[length(bdexpr)]]
  ret <- is.call(bdexpr) && identical(bdexpr[[1L]], as.name("UseMethod"))
  if (ret) {
    names(ret) <- bdexpr[[2L]]
  }
  ret
}

.base_s3_generics <- unique(c(
  names(.knownS3Generics),
  .S3_methods_table[, 1L],
  # Contains S3 generic groups, see ?base::groupGeneric and src/library/base/R/zzz.R
  ls(.GenericArgsEnv)
))
