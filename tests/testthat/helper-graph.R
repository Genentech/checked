# Helpers for testing task graphs without network or compilation.
#
# Planning only needs the index of a repository, hence `local_repo()` writes
# just a `PACKAGES` file (no tarballs), which `available.packages()` reads like
# for any other repository. Tests which really install packages build the
# tarballs themselves.

#' URL of a local directory, which works on Windows too
#'
#' `file://` has to be followed by an absolute path starting with a slash, which
#' a Windows path (`C:\\dir`) does not, so a third slash is needed there.
#' @noRd
file_url <- function(path) {
  path <- gsub("\\\\", "/", normalizePath(path, mustWork = FALSE))
  paste0("file://", if (startsWith(path, "/")) "" else "/", path)
}

description_fields <- function(
  package,
  version = "1.0.0",
  depends = NULL,
  imports = NULL,
  linkingto = NULL,
  suggests = NULL,
  enhances = NULL
) {
  fields <- list(
    Package = package,
    Version = version,
    Depends = depends,
    Imports = imports,
    LinkingTo = linkingto,
    Suggests = suggests,
    Enhances = enhances
  )
  fields <- Filter(length, fields)
  vapply(fields, paste, collapse = ", ", FUN.VALUE = character(1L))
}

#' Create a repository index
#'
#' @param pkgs named `list`, names are packages and values are lists of
#'   arguments to `description_fields()` (all but `package`).
#' @return repository url. The repository is removed with the calling frame.
#' @noRd
local_repo <- function(pkgs, .local_envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = .local_envir)
  contrib <- utils::contrib.url(root, type = "source")
  dir.create(contrib, recursive = TRUE)

  records <- Map(
    function(package, args) {
      fields <- do.call(description_fields, c(list(package = package), args))
      paste0(names(fields), ": ", fields, collapse = "\n")
    },
    names(pkgs),
    pkgs
  )
  writeLines(
    paste(unlist(records), collapse = "\n\n"),
    file.path(contrib, "PACKAGES")
  )

  withr::local_options(list(pkgType = "source"), .local_envir = .local_envir)
  file_url(root)
}

#' Create a source package (DESCRIPTION only, or fully installable)
#' @noRd
local_source_pkg <- function(
  package,
  ...,
  installable = FALSE,
  .local_envir = parent.frame()
) {
  root <- withr::local_tempdir(.local_envir = .local_envir)
  path <- file.path(root, package)
  dir.create(file.path(path, "R"), recursive = TRUE)
  fields <- description_fields(package, ...)
  writeLines(
    c(
      paste0(names(fields), ": ", fields),
      "Title: Test package", "Description: Test package.", "License: GPL-3",
      "Authors@R: person('A', 'B', email = 'a@b.c', role = c('aut', 'cre'))"
    ),
    file.path(path, "DESCRIPTION")
  )
  if (installable) {
    writeLines("", file.path(path, "NAMESPACE"))
    writeLines(sprintf("%s_fun <- function() 1", package), file.path(path, "R", "fun.R")) # nolint
  }
  path
}

# --- universe used by many tests --------------------------------------------
#
#   depC
#   depB -> depC
#   depA -> depB, LinkingTo depC
#   tgt (release 1.0.0) -> depA
#
#   rv_one      Imports tgt, depA
#   rv_double   Imports tgt, LinkingTo tgt, Suggests depC   (declared twice)
#   rv_mid      Imports tgt
#   rv_indirect Imports rv_mid                              (tgt only indirectly)
#   rv_soft     Suggests tgt
#   rv_enh      Enhances tgt
#   rv_other    Imports depB                                (unrelated)
graph_universe <- function() {
  list(
    depC = list(),
    depB = list(imports = "depC"),
    depA = list(imports = "depB", linkingto = "depC"),
    tgt = list(imports = "depA"),
    rv_one = list(imports = c("tgt", "depA")),
    rv_double = list(
      imports = "tgt", linkingto = "tgt", suggests = "depC"
    ),
    rv_mid = list(imports = "tgt"),
    rv_indirect = list(imports = "rv_mid"),
    rv_soft = list(suggests = "tgt"),
    rv_enh = list(enhances = "tgt"),
    rv_other = list(imports = "depB")
  )
}

# --- inspecting graphs ------------------------------------------------------

graph_tasks <- function(g) igraph::vertex_attr(g, "task")

graph_packages <- function(g) vcapply(graph_tasks(g), package)

graph_kinds <- function(g) task_kinds(graph_tasks(g))

graph_edges <- function(g) {
  el <- igraph::as_data_frame(g, "edges")
  el$type <- if ("type" %in% names(el)) as.character(el$type) else NA_character_
  el
}

#' Vertices (by name) of a given kind, optionally for one package
#' @noRd
graph_nodes <- function(g, kind, package = NULL) {
  keep <- graph_kinds(g) == kind
  if (!is.null(package)) keep <- keep & graph_packages(g) == package
  igraph::V(g)$name[keep]
}

#' Names of all the vertices reachable from `node` (excluding itself)
#' @noRd
graph_reachable <- function(g, node) {
  nh <- igraph::neighborhood(g, order = length(g), nodes = node, mode = "out")
  setdiff(names(nh[[1]]), node)
}

#' Classify an install node: where would it go
#' @return "isolated", "default" or NA for checks and meta tasks
#' @noRd
install_lib_kind <- function(g, node) {
  task <- graph_tasks(g)[[match(node, igraph::V(g)$name)]]
  if (!inherits(task, "install_task")) return(NA_character_)
  if (inherits(task$lib, "lib_path_isolated")) "isolated" else "default"
}

#' Is this node installing the package from a local (development) source
#' @noRd
is_local_install <- function(g, node) {
  task <- graph_tasks(g)[[match(node, igraph::V(g)$name)]]
  inherits(task, "install_task") && inherits(task$origin, "pkg_origin_local")
}

#' Structural invariants every task graph has to satisfy
#'
#' Correctness is checked through properties, not through snapshots of graphs,
#' as these have to hold for any plan, whatever the dependencies are.
#'
#' @param g task graph
#' @param label used in failure messages
#' @noRd
expect_valid_task_graph <- function(g, label = "graph") {
  testthat::expect_s3_class(g, "task_graph")
  n <- length(igraph::V(g))
  if (n == 0L) return(invisible(g))

  tasks <- graph_tasks(g)
  names <- igraph::V(g)$name
  edges <- graph_edges(g)

  # every vertex is identified by the task it holds
  testthat::expect_false(anyDuplicated(names) > 0, label = paste(label, ": unique names")) # nolint
  testthat::expect_identical(
    names, vcapply(tasks, as_vertex_name),
    label = paste(label, ": names match tasks")
  )
  testthat::expect_identical(
    igraph::vertex_attr(g, "kind"), task_kinds(tasks),
    label = paste(label, ": kinds match tasks")
  )

  # statuses are initialised, edges are typed (edges leaving meta tasks only
  # describe the structure of a plan and are not typed), no loops or parallel
  # edges
  testthat::expect_false(anyNA(igraph::V(g)$status), label = paste(label, ": status")) # nolint
  if (nrow(edges) > 0L) {
    from_meta <- graph_kinds(g)[match(edges$from, names)] == "meta"
    testthat::expect_true(
      all(edges$type[!is.na(edges$type)] %in% names(DEP)),
      label = paste(label, ": edge types")
    )
    testthat::expect_true(
      all(!is.na(edges$type[!from_meta])),
      label = paste(label, ": only edges of meta tasks are untyped")
    )
    testthat::expect_false(
      any(igraph::which_loop(g)), label = paste(label, ": loops")
    )
    testthat::expect_false(
      any(igraph::which_multiple(g)), label = paste(label, ": parallel edges")
    )
  }

  # a task depends on a single task of a given package
  kinds <- graph_kinds(g)
  packages <- vcapply(tasks, package)
  for (v in names[kinds != "meta"]) {
    children <- igraph::neighbors(g, v, mode = "out")$name
    child_packages <- packages[match(children, names)]
    child_packages <- child_packages[kinds[match(children, names)] == "install"]
    testthat::expect_false(
      anyDuplicated(child_packages) > 0,
      label = sprintf("%s: %s depends on single task per package", label, v)
    )
  }

  # nothing is orphaned: only meta tasks are allowed to have no parents
  indegree <- igraph::degree(g, mode = "in")
  testthat::expect_true(
    all(kinds[indegree == 0] == "meta"),
    label = paste(label, ": orphaned tasks")
  )

  # strong dependencies are acyclic, so that there is an order of installation
  strong <- edges$type %in% names(DEP_STRONG)  # NA (meta) is not strong
  g_strong <- igraph::subgraph_from_edges(g, which(strong), delete.vertices = FALSE) # nolint
  testthat::expect_true(
    igraph::is_dag(g_strong), label = paste(label, ": strong dependencies DAG")
  )

  invisible(g)
}

#' Intercept the processes `start_task()` would spawn
#'
#' Replaces process classes, so that arguments the subprocesses would be
#' started with are recorded instead, which is what decides what a subprocess
#' can see.
#'
#' @return environment with `install` and `check` lists of recorded arguments.
#' @noRd
local_recorded_processes <- function(.local_envir = parent.frame()) {
  rec <- new.env()
  rec$install <- list()
  rec$check <- list()
  testthat::local_mocked_bindings(
    install_process = list(new = function(...) {
      rec$install[[length(rec$install) + 1L]] <- list(...)
      NULL
    }),
    check_process = list(new = function(...) {
      rec$check[[length(rec$check) + 1L]] <- list(...)
      NULL
    }),
    .package = "checked",
    .env = .local_envir
  )
  rec
}

# Names of vertices are hashes of the tasks, which include the repository and
# the path of the source package, so plans which are to be compared have to
# share them.
universe_setup <- function(
  extra = list(),
  tgt = list(imports = "depA"),
  env = parent.frame()
) {
  pkgs <- c(graph_universe(), extra)
  # the package under test is defined once, whatever the universe has
  pkgs[["tgt"]] <- tgt
  list(
    repo = local_repo(pkgs, .local_envir = env),
    tgt = do.call(
      local_source_pkg,
      c(list("tgt", version = "2.0.0", .local_envir = env), tgt)
    )
  )
}

universe_checker <- function(
  extra = list(),
  dependencies = TRUE,
  revdeps = NULL,
  setup = universe_setup(extra, env = env),
  env = parent.frame()
) {
  plan <- plan_rev_dep_checks(setup$tgt, repos = setup$repo, revdeps = revdeps)
  checker$new(
    plan,
    n = 2L,
    output = withr::local_tempdir(.local_envir = env),
    repos = setup$repo,
    restore = FALSE,
    dependencies = dependencies
  )
}


# First (unnamed) argument of the recorded installation is a package name or
# a path to the source, the latter marked with a class.
installed_what <- function(call) as.character(call[[1]])

# Name of the package, whether it is installed by name or from the sources
installed_package <- function(call) basename(installed_what(call))

installed_from <- function(call, path) {
  identical(
    normalizePath(installed_what(call), mustWork = FALSE),
    normalizePath(path)
  )
}

# --- processes which finish when the test says so ---------------------------

#' Process stand-in with the interface used by the checker
#' @noRd
fake_process <- R6::R6Class(
  "fake_process",
  public = list(
    node = NULL,
    alive = TRUE,
    exit_status = 0L,
    killed = FALSE,
    finisher = NULL,
    initialize = function(node, exit_status = 0L) {
      self$node <- node
      self$exit_status <- exit_status
    },
    set_finisher = function(callback) {
      self$finisher <- callback
      if (!self$alive) callback(self)
    },
    is_alive = function() self$alive,
    finish = function() self$finisher(self),
    kill = function() {
      self$killed <- TRUE
      self$alive <- FALSE
      invisible(self)
    },
    get_r_exit_status = function() self$exit_status,
    complete = function() {
      self$alive <- FALSE
      invisible(self)
    }
  )
)

#' Replace spawning of tasks with `fake_process`
#'
#' @param instant `logical` if tasks finish at once (without a process)
#' @param exit_status named `integer` of exit statuses by package (default 0)
#' @return environment with `started` (names of vertices in the order they
#'   started) and `processes` (list of `fake_process` by vertex name).
#' @noRd
local_fake_tasks <- function(
  instant = FALSE,
  exit_status = integer(),
  .local_envir = parent.frame()
) {
  rec <- new.env()
  rec$started <- character()
  rec$processes <- list()
  testthat::local_mocked_bindings(
    start_task = function(node, g, ...) {
      name <- node$name[[1]]
      rec$started <- c(rec$started, name)
      if (instant) return(NULL)
      pkg <- package(node$task[[1]])
      status <- if (pkg %in% names(exit_status)) exit_status[[pkg]] else 0L
      rec$processes[[name]] <- fake_process$new(name, status)
      rec$processes[[name]]
    },
    .package = "checked",
    .env = .local_envir
  )
  rec
}

#' Finish all the running processes and let the checker notice
#' @noRd
complete_running <- function(ck, rec) {
  running <- Filter(function(p) p$is_alive(), rec$processes)
  for (p in running) p$complete()
  ck$step()
  length(running)
}

scheduling_checker <- function(
  setup = universe_setup(env = env),
  n = 2L,
  dependencies = TRUE,
  restore = FALSE,
  output = withr::local_tempdir(.local_envir = env),
  revdeps = NULL,
  env = parent.frame()
) {
  plan <- plan_rev_dep_checks(setup$tgt, repos = setup$repo, revdeps = revdeps)
  checker$new(
    plan,
    n = n,
    output = output,
    repos = setup$repo,
    restore = restore,
    dependencies = dependencies
  )
}

status_of <- function(ck, nodes) {
  stats::setNames(
    as.character(igraph::vertex_attr(ck$graph, "status", nodes)),
    nodes
  )
}


#' Text of all the files in `dir` (e.g. installation logs), to explain failures
#'
#' Installations run in subprocesses, so when one fails the only trace of why
#' is its log, which is not shown by the test report unless it is asked for.
#' @noRd
logs_text <- function(dir) {
  files <- list.files(dir, recursive = TRUE, full.names = TRUE)
  paste(
    vapply(files, function(f) {
      paste0("--- ", basename(f), "\n", paste(readLines(f, warn = FALSE), collapse = "\n"))
    }, character(1L)),
    collapse = "\n"
  )
}

#' What an installation subprocess, and a process it starts, can see
#'
#' Runs the subprocess set up as `install_process` does it and reports library
#' paths and the variables which decide them, as seen by the subprocess itself
#' and by an R process started from it (like `R CMD INSTALL` is). To be added to
#' failure messages, as this is what is needed to understand why a dependency
#' was (not) found.
#' @noRd
explain_install_env <- function(libpaths) {
  opt <- function(x) options::opt(x, env = "checked")
  res <- tryCatch(
    callr::r(
      function() {
        rscript <- file.path(R.home("bin"), "Rscript")
        started <- function(args) {
          tryCatch(
            system2(rscript, args, stdout = TRUE, stderr = TRUE),
            error = conditionMessage
          )
        }
        vars <- c("R_LIBS", "R_LIBS_USER", "R_LIBS_SITE", "R_ENVIRON", "R_PROFILE")
        list(
          libPaths = .libPaths(),
          vars = Sys.getenv(vars),
          install_packages_R_LIBS = utils:::.R_LIBS(),
          started_libPaths = started(c("-e", shQuote("cat(.libPaths(), sep = '|')"))),
          started_vars = started(c(
            "-e", shQuote("cat(Sys.getenv(c('R_LIBS', 'R_LIBS_USER', 'R_LIBS_SITE')), sep = '|')")
          ))
        )
      },
      libpath = libpaths,
      env = isolate_libs_env(opt("install_envvars")),
      system_profile = opt("install_system_profile"),
      user_profile = opt("install_user_profile"),
      cmdargs = opt("install_cmdargs")
    ),
    error = conditionMessage
  )
  paste(utils::capture.output(utils::str(res)), collapse = "\n")
}
