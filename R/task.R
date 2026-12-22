#' Task specification
#'
#' Create task specification list which consists of all the details required
#' to run specific task.
#'
#' Tasks can be nested, representing either a singular task, or a set of
#' related tasks.
#'
#' @param ... parameters passed to downstream constructors.
#' @param .subclass Additional subclasses.
#'
#' @family tasks
#' @export
task <- function(..., .subclass = NULL) {
  structure(list(...), class = c(sprintf("%s_task", .subclass), "task"))
}

#' Construct a 'Meta' Task
#'
#' Meta tasks are tasks which are not intended to perform computation. They
#' exist simply to provide relationships among computational tasks.
#'
#' @param ... Objects passed to specified class functions
#' @param .subclass character name of the subclass. It will be appended with
#'    "_meta" suffix.
#'
#' @family tasks
#' @export
meta_task <- function(..., .subclass = NULL) {
  task(..., .subclass = c(sprintf("%s_meta", .subclass), "meta"))
}

make_unique_task <- function(task, seed = stats::runif(1)) {
  task$seed <- seed
  task
}

#' @export
#' @rdname lib
lib.task <- function(x, ...) {
  character(0L)
}

#' @family tasks
#' @export
print.task <- function(x, ...) {
  cat(format(x, ...), "\n")
}

#' Create a task to install a package and dependencies
#'
#' @param origin [pkg_origin()] object.
#' @param lib Any object that can be passed to [lib()] to generate a library
#'   path.
#' @inheritParams utils::install.packages
#' @inheritParams callr::r_bg
#'
#' @family tasks
#' @export
install_task <- function(
  origin,
  type = package_install_type(origin),
  INSTALL_opts = NULL,
  lib = lib_path(origin),
  env = options::opt("install_envvars"),
  ...
) {
  task(
    origin = origin,
    type = type,
    INSTALL_opts = INSTALL_opts,
    lib = lib,
    env = env,
    ...,
    .subclass = "install"
  )
}

#' @export
#' @rdname lib
lib.install_task <- function(x, ...) {
  lib(x$lib, dir_hash = hash(x$origin, n = 8), name = package(x), ...)
}

is_type <- function(x, type) {
  UseMethod("is_type")
}

#' @export
is_type.default <- function(x, type) {
  inherits(x, type)
}

#' @export
is_type.list <- function(x, type) {
  vlapply(x, is_type, type = type)
}

#' @export
is_type.task <- function(x, type) {
  inherits(x, paste0(type, "_task"))
}

#' @export
is_type.process <- function(x, type) {
  inherits(x, paste0(type, "_process"))
}

is_install <- function(x) {
  is_type(x, "install")
}

is_check <- function(x) {
  is_type(x, "check")
}

is_actionable_task <- function(x) {
  is_type(x, "check") | is_type(x, "install")
}

is_meta <- function(x) {
  is_type(x, "meta")
}

# Class of the task is checked a lot while orchestrating, and each of these
# checks has to walk through all the tasks of the graph. The result only
# depends on the task type, hence it is computed once and stored in the
# graph ("kind" vertex attribute), with a fallback for graphs without it.
task_kinds <- function(tasks) {
  vcapply(tasks, function(task) {
    if (is_check(task)) {
      "check"
    } else if (is_install(task)) {
      "install"
    } else if (is_meta(task)) {
      "meta"
    } else {
      "other"
    }
  })
}

task_graph_kinds <- function(g) {
  igraph::vertex_attr(g, "kind") %||% task_kinds(igraph::vertex_attr(g, "task"))
}

#' Create a task to run `R CMD check`
#'
#' @inheritParams rcmdcheck::rcmdcheck
#' @inheritDotParams task
#'
#' @family tasks
#' @export
check_task <- function(build_args = NULL, args = NULL, env = NULL, ...) {
  task(
    env = env,
    args = args,
    build_args = build_args,
    ...,
    .subclass = "check"
  )
}

#' @export
#' @rdname lib
lib.check_task <- function(x, ...) {
  character(0L)  # no additional libraries needed for checking
}

package <- function(x) {
  UseMethod("package")
}

#' @export
package.default <- function(x) {
  stop("Unrecognized type")
}

#' @export
package.NULL <- function(x) {
  ""
}

#' @export
package.task <- function(x) {
  package(x$origin)
}

#' @export
package.pkg_origin <- function(x) {
  x$package
}

version <- function(x) {
  UseMethod("version")
}

#' @export
version.default <- function(x) {
  stop("Unrecognized type")
}

#' @export
version.NULL <- function(x) {
  ""
}

#' @export
version.task <- function(x) {
  version(x$origin)
}

#' @export
version.pkg_origin <- function(x) {
  x$version
}
