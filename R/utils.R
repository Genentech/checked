#' @import cli
NULL

as_vertex_name <- function(x, ...) {
  UseMethod("as_vertex_name")
}

#' @export
as_vertex_name.default <- function(x, ...) {
  hash(x, ...)
}

#' @export
as_vertex_name.task <- function(x, ...) {
  paste0(hash(x, ...), vertex_name_suffix(x))
}

#' @export
as_vertex_name.local_check_meta_task <- function(x, ...) {
  paste0(hash(x, ...), "-meta-checks")
}

# Equivalent of formatting `"-{action}-{package}"` with `fmt()`, but without
# going through 'cli', which made naming of a single vertex orders of magnitude
# slower than hashing it and was a dominant cost of building task graphs.
vertex_name_suffix <- function(x) {
  package <- x$origin$package %||% ""
  gsub("\\s+", "-", paste0("-", vertex_task_type(x), "-", package))
}

vertex_task_type <- function(x) {
  UseMethod("vertex_task_type")
}

#' @export
vertex_task_type.default <- function(x) {
  sub("_task$", "", class(x)[[1]])
}

#' @export
vertex_task_type.rev_dep_dep_meta_task <- function(x) {
  "meta revdeps of"
}

#' @export
vertex_task_type.rev_dep_check_meta_task <- function(x) {
  paste("meta revdep", x$revdep, "of")
}

hash <- function(x, n = 12) {
  substring(cli::hash_obj_sha256(x), 1, n)
}

hashes <- function(x, ...) {
  vcapply(x, hash, ...)
}

base_pkgs <- memoise::memoise(function() {
  c("R", utils::installed.packages(priority = "base")[, "Package"])
})

is_package_installed <- function(pkg, lib.loc = .libPaths(), version = NULL) {
  if (is.null(version)) {
    path <- find.package(pkg, lib.loc = lib.loc, quiet = TRUE)
    length(path) > 0
  } else {
    tryCatch(
      utils::packageVersion(pkg, lib.loc) >= version,
      error = function(e) FALSE
    )
  }
}

`%nif%` <- function(lhs, rhs) {
  if (isTRUE(lhs)) {
    rhs
  } else {
    NULL
  }
}

.callr <- as.list(getNamespace("callr"), all.names = TRUE)[c(
  "default_load_hook"
)]

.tools <- as.list(getNamespace("tools"), all.names = TRUE)[c(
  ".split_dependencies"
)]

dir_create <- function(path) {
  if (!dir.exists(path)) {
    dir.create(path, showWarnings = FALSE, recursive = TRUE)
  }
}

`%||%` <- function(lhs, rhs) if (is.null(lhs)) rhs else lhs

vcapply <- function(...) vapply(..., FUN.VALUE = character(1L))
vlapply <- function(...) vapply(..., FUN.VALUE = logical(1L))
viapply <- function(...) vapply(..., FUN.VALUE = integer(1L))
vnapply <- function(...) vapply(..., FUN.VALUE = numeric(1L))

suppressWarningsRegex <- function(expr, regex, ...) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (grepl(pattern = regex, x = conditionMessage(w), ...)) {
        invokeRestart("muffleWarning")
      }
    }
  )
}
