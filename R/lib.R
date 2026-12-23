#' Make a Library Location
#'
#' A description of where packages should be installed. This object provides
#' necessary information to determine where a package should be installed.
#' lib_path method creates default path handlers for given pkg origin while
#' lib_path_x creates an actual object.
#'
#' @param x A [`pkg_origin()`] object used for default dispatch.
#' @param ... Additional values
#' @param .class An optional subclass, used primarily for dispatch.
#'
#' @family specs
lib_path <- function(x, ..., .class = c()) {
  UseMethod("lib_path")
}

#' @export
lib_path.default <- function(x, ..., .class = c()) {
  lib_path_default(.class = .class)
}

#' @export
lib_path.pkg_origin_repo <- function(x, ..., .class = c()) {
  lib_path_default(.class = .class)
}

#' @export
lib_path.pkg_origin_local <- function(x, ..., .class = c()) {
  lib_path_isolated(.class = .class)
}

#' @export
lib_path.pkg_origin_remote <- function(x, ..., .class = c()) {
  x <- sanitize_pkg_origin_remote(x)
  NextMethod()
}

#' @rdname lib_path
lib_path_default <- function(.class = c()) {
  structure(list(), class = c(.class, "lib_path_default"))
}

#' @param name Name of the isolation level. Tasks which are given the same
#'   name share a library (and so can see each other), which is meant for
#'   packages that can only be built against each other, like a package under
#'   development and the packages which depend on it. By default (`NULL`) each
#'   task is a level of its own.
#'
#' @rdname lib_path
lib_path_isolated <- function(.class = c(), name = NULL) {
  if (!is.null(name)) check_lib_name(name)
  structure(list(name = name), class = c(.class, "lib_path_isolated"))
}

# Level names are directory names inside of the libraries root
check_lib_name <- function(name) {
  if (!is.character(name) || length(name) != 1L || is.na(name) ||
        !nzchar(name) || grepl("[/\\\\]", name) ||
        name %in% c(".", "..", "checker_lib")) {
    stop(
      "Name of isolation level has to be a single valid directory name, ",
      "different from `checker_lib`.",
      call. = FALSE
    )
  }
  invisible(name)
}

#' @export
format.lib_path <- function(x, ...) {
  "library"
}

is_lib_path_default <- function(task) {
  inherits(task$lib, "lib_path_default")
}

#' Get Library Location
#'
#' @param x An object describing a library location
#' @param ... additional parameters passed to methods
#' @param lib.loc Library paths, defaulting to [`.libPaths()`].
#' @param lib.root A root directory for the isolated library.
#' @param dir_hash unique identifier of the isolated library
#' @param name human-readable subname of the isolated library. Not used for
#'   isolation levels with a name, as these are fully defined by it.
#'
#' @keywords internal
lib <- function(x, ...) {
  UseMethod("lib")
}

#' @method lib NULL
#' @export
#' @rdname lib
lib.NULL <- function(x, ...) {
  character(0L)
}

#' @export
#' @rdname lib
lib.character <- function(x, ...) {
  x
}

#' @export
#' @rdname lib
lib.lib_path_isolated <- function(
  x,
  ...,
  lib.root = tempdir(),
  dir_hash = hash(Sys.time(), n = 8),
  name = ""
) {
  # Named isolation level is a library shared by all the tasks of the level,
  # whereas without it each task has a library of its own
  if (!is.null(x$name)) {
    return(file.path(lib.root, x$name))
  }

  dirname <- if (nzchar(name)) {
    paste0(name, "-", dir_hash)
  } else {
    dir_hash
  }
  file.path(lib.root, dirname)
}

#' @export
#' @rdname lib
lib.lib_path_default <- function(
  x,
  ...,
  lib.loc = .libPaths()
) {
  # In most cases this assumes checker library was appended to the lib.loc
  lib.loc[[1]]
}
