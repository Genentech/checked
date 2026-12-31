remotes_graph <- function(x, ...) {
  UseMethod("remotes_graph")
}

#' @export
remotes_graph.task_graph <- function(x, ..., dependencies = TRUE) {
  vs <- V(x)
  remotes_subgraphs <- lapply(
    vs,
    remotes_graph,
    vs = vs,
    dependencies = dependencies
  )

  task_graph_class(
    suppressWarningsRegex(
      graph_dedup_attrs(
        igraph::union(
          x,
          do.call(igraph::union, remotes_subgraphs)
        )
      ),
      "Some, but not all graphs are named, not using vertex names",
      fixed = TRUE
    )
  )
}

#' @export
remotes_graph.integer <- function(x, ..., vs) {
  remotes_graph(vs[[x]], ...)
}

#' @export
#' @method remotes_graph igraph.vs
remotes_graph.igraph.vs <- function(x, ...) {
  remotes_graph(x$task, ...)
}

#' @export
remotes_graph.task <- function(x, ...) {
  # By default does not allow remotes for a task unless an explicit method
  # has been defined for that type of task
  igraph::make_empty_graph()
}

#' @export
remotes_graph.install_task <- function(x, ..., dependencies = TRUE) {
  remote_tasks <- get_remote_tasks(x)
  if (length(remote_tasks) == 0) return(igraph::make_empty_graph())
  remote_tasks_names <- vcapply(remote_tasks, package)

  # Dependencies have to be resolved with the same restriction which is later
  # used to filter them. Resolving all of them first and filtering afterwards
  # would not work, as a dependency declared under more than one type is
  # reduced to the strongest declaration, which may be one that is not allowed
  # (e.g. `Imports` when only `Suggests` are requested), and dependency types
  # which are not part of the default set (`Enhances`) would never be found.
  x_deps <- pkg_deps(x$origin, dependencies = dependencies)
  dependencies <- as_pkg_dependencies(dependencies)$direct
  x_remote_deps <- x_deps[x_deps$package == package(x) &
                            x_deps$name %in% remote_tasks_names &
                            x_deps$type %in% dependencies, ]

  if (NROW(x_remote_deps) == 0) return(igraph::make_empty_graph())

  # Filter out deps out of scopr
  remote_tasks <- remote_tasks[remote_tasks_names %in% x_remote_deps$name]
  remote_tasks_names <-
    remote_tasks_names[remote_tasks_names %in% x_remote_deps$name]

  # Sort tasks according to same key
  remote_tasks <- remote_tasks[order(remote_tasks_names)]
  remote_tasks_types <- x_remote_deps[order(x_remote_deps$name), ]$type

  g <- star_graph(
    task = c(
      list(x),
      remote_tasks
    ),
    edge_attrs = list(type = remote_tasks_types)
  )

  # Recursively get remote_tasks of remote_tasks
  remote_subgraphs <- lapply(remote_tasks, remotes_graph)
  suppressWarningsRegex(
    graph_dedup_attrs(
      igraph::union(
        g,
        do.call(igraph::union, remote_subgraphs)
      )
    ),
    "Some, but not all graphs are named, not using vertex names",
    fixed = TRUE
  )
}

#' @export
remotes_graph.check_task <- remotes_graph.install_task

get_remote_tasks <- function(x) {
  UseMethod("get_remote_tasks")
}

#' @export
get_remote_tasks.default <- function(x) {
  NULL
}

#' @export
get_remote_tasks.task <- function(x) {
  get_remote_tasks(x$origin)
}

#' @export
get_remote_tasks.pkg_origin_local <- function(x) {
  remotes <- parse_remotes_field(read_remotes_field(x$source))
  # packages from repositories (`cran::pkg`, bare names) are no remotes
  remotes <- Filter(function(r) !identical(r$type, "cran"), remotes)

  lapply(remotes, function(remote) {
    install_task(pkg_origin_remote(remote = remote$spec))
  })
}

#' @export
get_remote_tasks.pkg_origin_remote <- function(x) {
  x <- sanitize_pkg_origin_remote(x)
  NextMethod()
}

read_remotes_field <- function(path) {
  desc <- file.path(path, "DESCRIPTION")
  if (!file.exists(desc)) {
    return(character(0L))
  }
  fields <- read.dcf(desc, fields = "Remotes")
  fields[!is.na(fields[, "Remotes"]), "Remotes"]
}

# Identity of what is downloaded, so that equivalent specifications share the
# source (and the package name given in front of the entry is irrelevant)
remote_cache_key <- function(remote) {
  if (identical(remote$type, "local")) {
    remote$path <- normalizePath(remote$path, mustWork = FALSE)
  }
  remote$spec <- NULL
  remote$package <- NULL
  remote
}

#' Acquire the source of a remote
#'
#' @param remote remote specification, as written in the `Remotes` field of a
#'   DESCRIPTION file, e.g. `"r-lib/cli@v3.6.0"` or `"gitlab::owner/repo"`.
#' @return path to a directory (unique for the remote and kept for the
#'   duration of the session) with the source of the package.
#' @noRd
get_remote_package_source <- function(remote) {
  parsed <- parse_remote(remote)
  path <- file.path(path_remotes(), hash(remote_cache_key(parsed)))
  if (file.exists(file.path(path, "DESCRIPTION"))) return(path)

  staging <- tempfile("checked-remote-", tmpdir = path_remotes())
  dir_create(staging)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)

  root <- tryCatch(
    remote_fetch(parsed, staging),
    error = function(e) {
      stop(
        "Failed to acquire remote '", parsed$spec, "':\n",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
  if (!file.exists(file.path(root, "DESCRIPTION"))) {
    stop(
      "Remote '", parsed$spec, "' does not appear to be an R package ",
      "(no DESCRIPTION).",
      call. = FALSE
    )
  }

  unlink(path, recursive = TRUE)
  dir_create(path)
  content <- list.files(root, all.files = TRUE, no.. = TRUE, full.names = TRUE)
  content <- content[!basename(content) %in% c(".git", ".svn")]
  copied <- file.copy(content, path, recursive = TRUE)
  if (!all(copied)) {
    unlink(path, recursive = TRUE)
    stop("Could not copy the source of '", parsed$spec, "'.", call. = FALSE)
  }
  path
}

remotes_permitted <- function() {
  isTRUE(options::opt("add_remotes"))
}
