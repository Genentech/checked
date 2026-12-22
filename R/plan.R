#' Plan Reverse Dependency Checks
#'
#' Generates a plan for running reverse dependency check for certain
#' source package. In such case `path` should be proivded with a directory
#' path to the development version of the package and `repos` should be a
#' repository for which reverse dependencies should be identified.
#'
#' @param path path to the package source.
#' @param repos repository used to identify reverse dependencies.
#' @param remotes_dependencies A vector of length one or a named list.
#'  Compatible with [`as_pkg_dependencies`]. Used to filter out remotes
#'  dependencies.
#' @param revdeps `character` vector of names of the reverse dependencies to
#'   check, matched exactly. By default (`NULL`) all the reverse dependencies
#'   found in `repos` are checked. Useful when only a few of them matter, for
#'   instance the ones maintained by the developer of the package. Names which
#'   are not reverse dependencies of the package in `repos` are an error.
#'
#' @family plan
#' @export
plan_rev_dep_checks <- function(
  path,
  repos = getOption("repos"),
  remotes_dependencies = TRUE,
  revdeps = NULL
) {
  path <- check_path_is_pkg_source(path)
  ap <- available_packages(repos = repos)

  package <- get_package_name(path)
  all_revdeps <- tools::package_dependencies(
    package,
    which = "all",
    reverse = TRUE,
    db = ap
  )[[1]]

  revdeps <- select_revdeps(
    requested = revdeps,
    available = all_revdeps,
    package = package
  )

  if (length(revdeps) == 0) {
    return(task_graph_class(igraph::make_empty_graph()))
  }

  # root meta task, indicating a reverse-dependency check plan
  task <- sequence_graph(task = list(meta_task(
    origin = pkg_origin_local(path),
    .subclass = "rev_dep_dep"
  )))

  # The package under test, and everything which has to be built against it,
  # live in a library of their own (isolation level), separate for the
  # development and the release version. That is what makes sure that the
  # checks of one version never see the other.
  origin <- pkg_origin_local(path)
  repo_root_origin <- try_pkg_origin_repo(package = package, repos = repos)
  dev_lib <- lib_path_isolated(name = paste0("dev-", hash(origin, n = 8)))
  release_lib <- lib_path_isolated(
    name = paste0("release-", hash(repo_root_origin, n = 8))
  )

  # build individual plans for development version reverse-dependency checks
  rev_dep_dev_check_tasks <- lapply(
    revdeps,
    plan_rev_dep_dev_check,
    origin = origin,
    repos = repos,
    lib = dev_lib
  )

  # build individual plans for release version reverse-dependency checks
  rev_dep_release_check_tasks <- lapply(
    revdeps[revdeps %in% ap[, "Package"]],
    plan_rev_dep_release_check,
    origin = origin,
    repos = repos,
    repo_root_origin = repo_root_origin,
    lib = release_lib
  )

  # store vertex names so that we can build edges after merging
  task_id <- V(task)[[1]]$name
  rev_dep_meta_task_ids <- unique(c(
    vcapply(rev_dep_dev_check_tasks, function(g) V(g)[[1]]$name),
    vcapply(rev_dep_release_check_tasks, function(g) V(g)[[1]]$name)
  ))

  # combine component plans into an overall plan
  g <- graph_dedup_attrs(igraph::union(
    task,
    rev_dep_dev_check_tasks,
    rev_dep_release_check_tasks
  ))

  # reconstruct edges from planned root node to individual checks
  edges <- as.vector(rbind(task_id, rev_dep_meta_task_ids))

  # meta tasks take dependency relationship with subtasks
  g <- igraph::add_edges(g, edges = edges, attr = list(type = DEP$Depends))
  E(g)$type <- DEP[E(g)$type]

  g <- task_graph_class(g)

  if (remotes_permitted()) {
    remotes_graph(g, dependencies = remotes_dependencies)
  } else {
    g
  }
}

# Restricts reverse dependencies to the requested ones. Names are matched
# exactly and the order found in the repository is preserved, so that plan of
# a subset is built exactly as a part of the plan of all reverse dependencies
# (which, among others, makes it possible to restore results between them).
select_revdeps <- function(requested, available, package) {
  if (is.null(requested)) {
    return(available)
  }

  if (!is.character(requested) || length(requested) == 0L ||
        anyNA(requested) || !all(nzchar(requested))) {
    stop(
      "`revdeps` has to be NULL or a non-empty character vector of package ",
      "names.",
      call. = FALSE
    )
  }

  unknown <- setdiff(requested, available)
  if (length(unknown) > 0L) {
    stop(
      sprintf(
        paste0(
          "Not reverse dependencies of '%s' in the given repositories: %s.\n",
          "Reverse dependencies found: %s."
        ),
        package,
        paste(sprintf("'%s'", unknown), collapse = ", "),
        if (length(available) > 0L) {
          paste(sprintf("'%s'", available), collapse = ", ")
        } else {
          "none"
        }
      ),
      call. = FALSE
    )
  }

  available[available %in% requested]
}

plan_rev_dep_dev_check <- function(
  origin,
  revdep,
  repos,
  lib = lib_path_isolated()
) {
  rev_dep_origin <- pkg_origin_repo(package = revdep, repos = repos)
  sequence_graph(task = list(
    meta_task(
      origin = origin,
      revdep = revdep,
      .subclass = "rev_dep_check"
    ),
    make_unique_task(seed = "dev", check_task(
      origin = rev_dep_origin,
      env = options::opt("check_envvars"),
      args = options::opt("check_args"),
      build_args = options::opt("check_build_args")
    )),
    install_task(origin = origin, lib = lib)
  ))
}

plan_rev_dep_release_check <- function(
  origin,
  revdep,
  repos,
  repo_root_origin = try_pkg_origin_repo(
    package = package(origin),
    repos = repos
  ),
  lib = lib_path_isolated()
) {
  rev_dep_origin <- pkg_origin_repo(package = revdep, repos = repos)
  sequence_graph(task = list(
    meta_task(
      origin = origin,
      revdep = revdep,
      .subclass = "rev_dep_check"
    ),
    make_unique_task(seed = "release", check_task(
      origin = rev_dep_origin,
      env = options::opt("check_envvars"),
      args = options::opt("check_args"),
      build_args = options::opt("check_build_args")
    )),
    install_task(
      origin = repo_root_origin,
      lib = lib
    )
  ))
}

#' Plan R CMD Checks
#'
#' Generates a plan for running R CMD check for a specified set of packages.
#'
#' @param package A path to either package, directory with packages or name
#'  of the package (details)
#' @param repos repository used to identify packages when name is provided.
#' @param remotes_dependencies A vector of length one or a named list.
#'  Compatible with [`as_pkg_dependencies`]. Used to filter out remotes
#'  dependencies.
#'
#' @details
#' `package` parameter has two different allowed values:
#'  * Package - checked looks for a DESCRIPTION file in the provided path, if
#'    found treats it like a source package.
#'  * If the specified value does not correspond to a source package, the
#'    parameter is treated as the name and `repos` parameter is used to identify
#'    the source.
#'
#'
#' @family plan
#' @export
plan_local_checks <- function(
  package,
  repos = getOption("repos"),
  remotes_dependencies = TRUE
) {

  task <- meta_task(
    origin = NULL,
    .subclass = "local_check"
  )

  # build individual plans for each package value
  local_checks_tasks <- lapply(
    package,
    function(x, repos) {
      if (path_is_pkg(x)) {
        check_task(
          origin = pkg_origin_local(x),
          env = options::opt("check_envvars"),
          args = options::opt("check_args"),
          build_args = options::opt("check_build_args")
        )
      } else {
        check_task(
          origin = pkg_origin_repo(package = x, repos = repos),
          env = options::opt("check_envvars"),
          args = options::opt("check_args"),
          build_args = options::opt("check_build_args")
        )
      }
    },
    repos = repos
  )

  star_plan_template(c(
    list(task),
    local_checks_tasks
  ), remotes_dependencies)
}


#' Plan source package installation
#'
#' Generates a plan for running installing a package from source.
#'
#' @param package A path to package source.
#' @param repos repository used to identify packages when name is provided.
#' @param remotes_dependencies A vector of length one or a named list.
#'  Compatible with [`as_pkg_dependencies`]. Used to filter out remotes
#'  dependencies.
#' @param INSTALL_opts Options to set while the root package is being installed.
#'  Check [`utils::install.packages`] for details.
#'
#' @family plan
plan_local_install <- function(
  package,
  repos = getOption("repos"),
  remotes_dependencies = TRUE,
  INSTALL_opts = c()
) {

  m_task <- meta_task(
    origin = NULL,
    .subclass = "local_install"
  )

  i_task <- install_task(
    origin = pkg_origin_local(package),
    INSTALL_opts = INSTALL_opts
  )

  star_plan_template(list(
    m_task,
    i_task
  ), remotes_dependencies)
}

star_plan_template <- function(tasks, remotes_dependencies) {
  g <- star_graph(
    task = tasks
  )

  E(g)$type <- rep(DEP$Depends, times = length(E(g)))

  g <- task_graph_class(g)

  if (remotes_permitted() && !isFALSE(remotes_dependencies)) {
    remotes_graph(g, dependencies = remotes_dependencies)
  } else {
    g
  }
}
