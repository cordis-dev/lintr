test_that("reading a package's NAMESPACE never evaluates code from it", {
  withr::local_envvar(LINTR_NS_PWN = NA)
  pkg <- file.path(withr::local_tempdir(), "nspkg")
  dir.create(pkg)
  writeLines(
    c(
      'if (isTRUE(Sys.setenv(LINTR_NS_PWN = "1"))) export(f) else export(g)',
      'import(stats, except = c(median, "sd"))',
      'import(tools, except = Sys.setenv(LINTR_NS_PWN = "2"))',
      'importFrom(utils, head, "tail")',
      'useDynLib(nspkg, Sys.setenv(LINTR_NS_PWN = "3"))',
      "S3method(print, foo)",
      "if (TRUE) { S3method(summary, bar) }",
      "S3method(knitr::knit_print, baz)"
    ),
    file.path(pkg, "NAMESPACE")
  )

  imports <- namespace_imports(pkg)
  generics <- exported_s3_generics(pkg)

  expect_identical(Sys.getenv("LINTR_NS_PWN"), "")
  stats_imports <- imports$fun[imports$pkg == "stats"]
  expect_true("var" %in% stats_imports)
  expect_false(any(c("median", "sd") %in% stats_imports))
  # an `except =` that isn't literal is ignored rather than evaluated
  expect_true("file_ext" %in% imports$fun[imports$pkg == "tools"])
  expect_identical(imports$fun[imports$pkg == "utils"], c("head", "tail"))
  expect_identical(generics$fun, c("print", "summary", "knit_print"))
})

# the index of a lazy-load database (.rdx) listing the given object names
rdx <- function(...) list(variables = sapply(c(...), \(x) 0L, simplify = FALSE))

test_that("an installed package's names are read from its metadata", {
  path <- file.path(withr::local_tempdir(), "fakepkg")
  dir.create(file.path(path, "Meta"), recursive = TRUE)
  dir.create(file.path(path, "R"))
  dir.create(file.path(path, "data"))
  saveRDS(rdx("a", "gen", "hidden", "pat_one"), file.path(path, "R", "fakepkg.rdx"))
  saveRDS(rdx("internal_data"), file.path(path, "R", "sysdata.rdx"))
  saveRDS(rdx("some_data"), file.path(path, "data", "Rdata.rdx"))
  ns_info_file <- file.path(path, "Meta", "nsInfo.rds")
  saveRDS(
    list(
      exports = "a",
      exportPatterns = "^pat_",
      exportMethods = c("gen", "!"),
      nativeRoutines = list(fakepkg = list(useRegistration = FALSE, symbolNames = c(C_x = "x")))
    ),
    ns_info_file
  )

  info <- read_installed_namespace(path, "fakepkg", ns_info_file)
  expect_setequal(info$exports, c("a", "gen", "pat_one"))
  expect_setequal(info$objects, c("a", "gen", "hidden", "pat_one", "internal_data", "C_x"))
  expect_true(info$objects_complete)
  expect_identical(info$lazydata, "some_data")
})

test_that("an S4 generic is only an export of an unloaded package when R would export it", {
  path <- file.path(withr::local_tempdir(), "s4pkg")
  dir.create(file.path(path, "Meta"), recursive = TRUE)
  dir.create(file.path(path, "R"))
  saveRDS(rdx("own_gen"), file.path(path, "R", "s4pkg.rdx"))
  ns_info_file <- file.path(path, "Meta", "nsInfo.rds")
  ns_info <- list(
    exports = character(),
    exportMethods = c("own_gen", "imported_gen", "as.vector", "show", "!"),
    imports = list("base", list("methods", c(imported_gen = "imported_gen")))
  )
  saveRDS(ns_info, ns_info_file)

  info <- read_installed_namespace(path, "s4pkg", ns_info_file)
  expect_setequal(info$exports, c("own_gen", "imported_gen"))
  # show may come from the search path; as.vector is found in base first, so it is never exported (cf. Matrix)
  expect_identical(info$possible_exports, "show")
  expect_setequal(info$method_generics, c("own_gen", "imported_gen", "as.vector", "show", "!"))

  # a whole imported package may provide any generic ahead of base
  ns_info$imports <- c(ns_info$imports, list("stats4"))
  saveRDS(ns_info, ns_info_file)
  info <- read_installed_namespace(path, "s4pkg", ns_info_file)
  expect_setequal(info$possible_exports, c("as.vector", "show"))

  # import(pkg, except = show) imports a whole package, not show
  ns_info$imports <- list("base", list("methods", except = "show"))
  saveRDS(ns_info, ns_info_file)
  info <- read_installed_namespace(path, "s4pkg", ns_info_file)
  expect_setequal(info$exports, "own_gen")
  expect_setequal(info$possible_exports, c("imported_gen", "as.vector", "show"))

  # importMethodsFrom(pkg, gen) imports the generic too
  ns_info$imports <- list("base")
  ns_info$importMethods <- list(list("Matrix", "as.vector"))
  saveRDS(ns_info, ns_info_file)
  info <- read_installed_namespace(path, "s4pkg", ns_info_file)
  expect_setequal(info$exports, c("own_gen", "as.vector"))
})

test_that("an import inside `if ()` never asks to drop `pkg::`", {
  pkg <- file.path(withr::local_tempdir(), "condpkg")
  dir.create(file.path(pkg, "R"), recursive = TRUE)
  writeLines(c("Package: condpkg", "Version: 0.1"), file.path(pkg, "DESCRIPTION"))
  writeLines(
    c('if (getRversion() < "3.0.0") importFrom(stats, median)', "importFrom(stats, sd)"),
    file.path(pkg, "NAMESPACE")
  )
  r_file <- file.path(pkg, "R", "f.R")
  writeLines(c("f <- function(x) stats::median(x)", "g <- function(x) stats::sd(x)"), r_file)

  lints <- lint(r_file, namespace_linter(), parse_settings = FALSE)
  expect_length(lints, 1L)
  expect_identical(lints[[1L]]$line_number, 2L)
  # conditional imports still count as imports elsewhere
  expect_true("median" %in% namespace_imports(pkg)$fun)
})

test_that("package names that can't be a package are never looked up", {
  expect_null(installed_namespace_info("../stats"))
  expect_null(installed_namespace_info("a"))
  expect_null(installed_namespace_info(c("stats", "utils")))
  expect_null(installed_namespace_info("lintrNoSuchPackageXyz"))
})

test_that("linting library(pkg) and pkg::foo never loads pkg", {
  skip_if(isNamespaceLoaded("splines"), "splines is already loaded")

  expect_no_lint("library(splines)\nbs(1:10)", unused_import_linter())
  expect_lint("library(splines)\n1", "attached but never used", unused_import_linter())
  expect_no_lint("splines::bs(1:10)", namespace_linter())
  expect_lint("splines::nope(1)", "'nope' is not exported from {splines}", namespace_linter())
  expect_lint("splines:::bs(1:10)", "Don't use `:::` to access bs", namespace_linter())
  # splines registers its native routines, so a missing object can't be told apart from one
  expect_no_lint("splines:::C_spline_basis", namespace_linter())

  expect_false(isNamespaceLoaded("splines"))
})

test_that("objects created while loading make an unloaded package's names incomplete", {
  path <- file.path(withr::local_tempdir(), "loadpkg")
  dir.create(file.path(path, "Meta"), recursive = TRUE)
  dir.create(file.path(path, "R"))
  ns_info_file <- file.path(path, "Meta", "nsInfo.rds")
  saveRDS(list(exports = "a", exportPatterns = "^[[:alpha:]]"), ns_info_file)

  saveRDS(rdx("a", ".onLoad"), file.path(path, "R", "loadpkg.rdx"))
  info <- read_installed_namespace(path, "loadpkg", ns_info_file)
  expect_false(info$objects_complete)
  expect_false(info$exports_complete)

  saveRDS(rdx("a", ".__A__.1"), file.path(path, "R", "loadpkg.rdx"))
  expect_false(read_installed_namespace(path, "loadpkg", ns_info_file)$objects_complete)

  saveRDS(list(exports = "a"), ns_info_file)
  info <- read_installed_namespace(path, "loadpkg", ns_info_file)
  expect_false(info$objects_complete)
  expect_true(info$exports_complete)
})

test_that("the base namespace and non-package library entries can be looked up", {
  expect_true("paste" %in% installed_namespace_info("base")$exports)
  expect_no_lint("base::paste(1)\n", namespace_linter())
  expect_no_lint("library(base)\npaste(1)\n", unused_import_linter())

  skip_if_not(dir.exists(file.path(R.home("library"), "translations")))
  expect_no_warning(expect_null(installed_namespace_info("translations")))
})
