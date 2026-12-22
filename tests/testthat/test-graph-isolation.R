# Isolation of tasks.
#
# What a task can see is decided by the arguments the subprocess is started
# with: the libraries it may load packages from and the library it installs
# into. These tests run complete plans through the scheduler with processes
# replaced by recorders, and verify those arguments for *every* task, so that
# the guarantees are checked on the whole plan and not on a hand-picked task.
#
# Rules which have to hold:
#   * a subprocess sees only libraries given to the checker plus libraries
#     created by the checker, never the libraries of the calling session,
#   * packages are installed only to libraries created by the checker, never
#     to the given ones,
#   * dependencies are never resolved by the subprocess, only the graph
#     decides what is installed,
#   * development and release versions of a package never share a library and
#     a check never sees the version it is not supposed to check against.

# Plans a reverse dependency check, runs it through the scheduler and returns
# everything that would have been started.
run_recorded_plan <- function(
  setup,
  lib.loc,
  dependencies = TRUE,
  upgrade = FALSE,
  revdeps = NULL,
  env = parent.frame()
) {
  output <- withr::local_tempdir(.local_envir = env)
  rec <- local_recorded_processes(.local_envir = env)
  testthat::local_mocked_bindings(
    # sources of reverse dependencies are not available in test repository
    check_path = function(x, ...) file.path("/sources", package(x)),
    .package = "checked",
    .env = env
  )

  plan <- plan_rev_dep_checks(setup$tgt, repos = setup$repo, revdeps = revdeps)
  ck <- checker$new(
    plan,
    n = 3L,
    output = output,
    lib.loc = lib.loc,
    repos = setup$repo,
    restore = FALSE,
    dependencies = dependencies,
    upgrade = upgrade
  )
  while (!ck$is_done()) ck$step()

  list(checker = ck, graph = ck$graph, output = output, rec = rec)
}

# Libraries which exist, to be given to the checker.
local_libs <- function(n = 2L, env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  libs <- file.path(root, paste0("site", seq_len(n)))
  vapply(libs, dir.create, logical(1L))
  normalizePath(libs)
}

# A library in the calling session which has to be never used
local_session_lib <- function(env = parent.frame()) {
  lib <- local_libs(1L, env)
  withr::local_libpaths(lib, action = "prefix", .local_envir = env)
  normalizePath(lib)
}

# Paths which do not exist (yet) cannot be normalised, so the closest ancestor
# which exists is (symlinks, like /var -> /private/var on macOS, matter).
resolve_path <- function(path) {
  vapply(path, function(p) {
    rest <- character(0)
    while (!file.exists(p) && dirname(p) != p) {
      rest <- c(basename(p), rest)
      p <- dirname(p)
    }
    do.call(file.path, as.list(c(normalizePath(p, winslash = "/"), rest)))
  }, character(1L), USE.NAMES = FALSE)
}

in_dir <- function(paths, dir) {
  startsWith(resolve_path(paths), paste0(resolve_path(dir), "/"))
}

test_that("subprocesses see only libraries given to them or created by checker", { # nolint
  session <- local_session_lib()
  site <- local_libs(2L)
  setup <- universe_setup()
  run <- run_recorded_plan(setup, lib.loc = site)
  libs_root <- file.path(run$output, "libs")
  checker_lib <- file.path(libs_root, "checker_lib")

  expect_gt(length(run$rec$install), 0L)
  expect_gt(length(run$rec$check), 0L)

  allowed <- function(paths) {
    all(paths %in% site | in_dir(paths, libs_root))
  }

  for (call in run$rec$install) {
    expect_true(allowed(call$libpaths), label = "install libpaths")
    expect_false(session %in% call$libpaths)
    # the libraries the user gave are the very last ones, in the given order
    n <- length(call$libpaths)
    expect_identical(
      call$libpaths[(n - 2):n],
      c(normalizePath(checker_lib), site)
    )
  }

  for (call in run$rec$check) {
    expect_true(allowed(call$libpath), label = "check libpath")
    expect_false(session %in% call$libpath)
    n <- length(call$libpath)
    expect_identical(
      call$libpath[(n - 2):n],
      c(normalizePath(checker_lib), site)
    )
  }
})

test_that("packages are installed only to libraries created by checker", {
  session <- local_session_lib()
  site <- local_libs(2L)
  run <- run_recorded_plan(universe_setup(), lib.loc = site)
  libs_root <- file.path(run$output, "libs")

  for (call in run$rec$install) {
    expect_true(in_dir(call$lib, libs_root))
    expect_false(call$lib %in% c(site, session, .Library))
  }

  # dependencies are default packages, so they share a single library
  # whereas packages under development live in a library of their own
  default <- file.path(libs_root, "checker_lib")
  installs <- run$rec$install
  by_lib <- split(
    vapply(installs, installed_package, character(1L)),
    vapply(installs, function(x) basename(x$lib), character(1L))
  )
  expect_setequal(by_lib[["checker_lib"]], c("depA", "depB", "depC"))
  # a library of a version holds nothing but the package under test, as there
  # is nothing in this universe which has to be built against it
  isolated <- by_lib[names(by_lib) != "checker_lib"]
  expect_length(isolated, 2L)
  expect_true(any(startsWith(names(isolated), "dev-")))
  expect_true(any(startsWith(names(isolated), "release-")))
  expect_true(all(vapply(isolated, identical, logical(1L), "tgt")))
})

test_that("subprocesses never resolve dependencies themselves", {
  run <- run_recorded_plan(universe_setup(), lib.loc = local_libs(1L))
  expect_true(length(run$rec$install) > 0)
  for (call in run$rec$install) {
    expect_false(call$dependencies)
  }
})

test_that("development and release versions are installed from different sources into different libraries", { # nolint
  setup <- universe_setup()
  run <- run_recorded_plan(setup, lib.loc = local_libs(1L))
  tgt <- Filter(function(x) basename(x$lib) != "checker_lib", run$rec$install)
  expect_length(tgt, 2L)

  is_dev <- vapply(tgt, installed_from, logical(1L), path = setup$tgt)
  expect_identical(sum(is_dev), 1L)
  dev <- tgt[[which(is_dev)]]
  release <- tgt[[which(!is_dev)]]

  expect_identical(dev$type, "source")
  expect_null(dev$repos)
  expect_identical(installed_what(release), "tgt")
  expect_identical(unname(release$repos), setup$repo)
  expect_false(dev$lib == release$lib)
  # an installation log is never shared, as they would overwrite each other
  expect_false(dev$log == release$log)
})

test_that("each check sees only the version of the package it is checked against", { # nolint
  setup <- universe_setup()
  run <- run_recorded_plan(setup, lib.loc = local_libs(1L))
  g <- run$graph
  tgt <- Filter(function(x) basename(x$lib) != "checker_lib", run$rec$install)
  is_dev <- vapply(tgt, installed_from, logical(1L), path = setup$tgt)
  dev_lib <- resolve_path(tgt[[which(is_dev)]]$lib)
  release_lib <- resolve_path(tgt[[which(!is_dev)]]$lib)
  expect_length(run$rec$check, 10L)

  seeds <- stats::setNames(
    vcapply(graph_tasks(g)[graph_kinds(g) == "check"], function(t) t$seed),
    igraph::V(g)$name[graph_kinds(g) == "check"]
  )

  for (call in run$rec$check) {
    seed <- seeds[[basename(call$check_dir)]]
    libpath <- resolve_path(call$libpath)
    own <- if (seed == "dev") dev_lib else release_lib
    other <- if (seed == "dev") release_lib else dev_lib

    expect_true(own %in% libpath)
    expect_false(other %in% libpath)
    # and the version under test takes precedence over anything shared
    expect_lt(match(own, libpath), match("checker_lib", basename(libpath)))
  }
  expect_setequal(unname(seeds), c("dev", "release"))
})

test_that("checks do not share output and run isolated from the session", {
  session <- local_session_lib()
  run <- run_recorded_plan(universe_setup(), lib.loc = local_libs(1L))

  dirs <- vapply(run$rec$check, function(x) x$check_dir, character(1L))
  expect_false(anyDuplicated(dirs) > 0)
  expect_true(all(in_dir(dirs, file.path(run$output, "checks"))))

  for (call in run$rec$check) {
    # R would use these to add libraries of the calling session
    expect_true(all(c("R_LIBS_USER", "R_LIBS_SITE") %in% names(call$env)))
    expect_false(any(dir.exists(call$env[c("R_LIBS_USER", "R_LIBS_SITE")])))
    # while options of the check are not lost
    expect_true("_R_CHECK_FORCE_SUGGESTS_" %in% names(call$env))
  }
})

test_that("a dependency sees only libraries of what it depends on", {
  site <- local_libs(1L)
  run <- run_recorded_plan(universe_setup(), lib.loc = site)
  libs_root <- file.path(run$output, "libs")
  checker_lib <- normalizePath(file.path(libs_root, "checker_lib"))
  tgt_libs <- unique(vapply(
    Filter(function(x) basename(x$lib) != "checker_lib", run$rec$install),
    function(x) resolve_path(x$lib),
    character(1L)
  ))

  # none of depA, depB, depC depends on the package under test and all of them
  # are installed to the shared library, hence they see the shared library
  # and the allowed ones, but neither dev nor release version of the package
  deps <- Filter(function(x) basename(x$lib) == "checker_lib", run$rec$install)
  expect_length(deps, 3L)
  for (call in deps) {
    expect_identical(call$libpaths, c(checker_lib, site))
    expect_false(any(tgt_libs %in% resolve_path(call$libpaths)))
  }

  # whereas what depends on the package under test sees its own version only
  checks <- run$rec$check
  expect_true(all(vapply(checks, function(call) {
    sum(resolve_path(call$libpath) %in% tgt_libs) == 1L
  }, logical(1L))))
})

test_that("isolation holds for any of the allowed dependency types", {
  site <- local_libs(1L)
  session <- local_session_lib()
  setup <- universe_setup()
  for (spec in list("hard", "soft", "Imports", "Suggests", "LinkingTo", FALSE)) {
    run <- run_recorded_plan(setup, lib.loc = site, dependencies = spec)
    libs_root <- file.path(run$output, "libs")
    label <- paste(format(spec), collapse = "+")

    for (call in run$rec$install) {
      expect_true(in_dir(call$lib, libs_root), label = label)
      expect_false(call$dependencies, label = label)
      expect_false(session %in% call$libpaths, label = label)
    }
    for (call in run$rec$check) {
      expect_false(session %in% call$libpath, label = label)
    }
    # nothing which was not allowed gets installed, e.g. with only soft
    # dependencies allowed no hard dependency is installed (except of what
    # the package under test itself needs, which is none of the three)
    installed <- vapply(run$rec$install, function(x) as.character(x[[1]]), "")
    if (identical(spec, FALSE)) {
      expect_setequal(basename(installed), c("tgt", basename(setup$tgt)))
    }
  }
})

test_that("installed copy in allowed libraries never replaces isolated install", { # nolint
  # R6 is installed in the session, so it is available in the allowed library
  skip_if_not_installed("R6")
  lib <- dirname(find.package("R6"))
  repo <- local_repo(list(
    R6 = list(version = "99.0.0"),
    uses_r6 = list(imports = "R6")
  ))
  pkg <- local_source_pkg("R6", version = "100.0.0")
  setup <- list(repo = repo, tgt = pkg)

  rec <- local_recorded_processes()
  plan <- plan_rev_dep_checks(pkg, repos = repo)
  testthat::local_mocked_bindings(
    check_path = function(x, ...) file.path("/sources", package(x)),
    .package = "checked"
  )
  ck <- checker$new(
    plan, n = 1L, output = withr::local_tempdir(), lib.loc = lib,
    repos = repo, restore = FALSE
  )
  while (!ck$is_done()) ck$step()

  # both the development and release version were installed, to isolated
  # libraries, although there is a (different) version in the allowed library
  r6 <- Filter(function(x) installed_what(x) == "R6" || installed_from(x, pkg), rec$install)
  expect_length(r6, 2L)
  expect_setequal(
    sub("-[0-9a-f]{8}$", "", basename(vapply(r6, `[[`, "", "lib"))),
    c("dev", "release")
  )
})

test_that("default dependencies already available are not installed again", {
  skip_if_not_installed("R6")
  lib <- dirname(find.package("R6"))
  repo <- local_repo(list(
    R6 = list(version = "0.0.1"),
    depZ = list(imports = "R6")
  ))
  pkg <- local_source_pkg("pkg", imports = "depZ")
  run_install <- function(upgrade) {
    rec <- local_recorded_processes()
    ck <- checker$new(
      plan_local_install(pkg, repos = repo),
      n = 1L, output = withr::local_tempdir(), lib.loc = lib, repos = repo,
      restore = FALSE, upgrade = upgrade
    )
    while (!ck$is_done()) ck$step()
    vapply(rec$install, function(x) basename(as.character(x[[1]])), "")
  }

  # R6 is satisfied by the allowed library, depZ and the package are not
  expect_setequal(run_install(upgrade = FALSE), c("depZ", "pkg"))

  # it is a different story if newer version was requested and is available
  repo_new <- local_repo(list(
    R6 = list(version = "999.0.0"),
    depZ = list(imports = "R6")
  ))
  rec <- local_recorded_processes()
  ck <- checker$new(
    plan_local_install(pkg, repos = repo_new),
    n = 1L, output = withr::local_tempdir(), lib.loc = lib, repos = repo_new,
    restore = FALSE, upgrade = TRUE
  )
  while (!ck$is_done()) ck$step()
  names <- vapply(rec$install, function(x) basename(as.character(x[[1]])), "")
  expect_true("R6" %in% names)
  # newer version goes to a library of checker, not to the one it was found in
  r6 <- rec$install[[which(names == "R6")]]
  expect_false(r6$lib == lib)
})

test_that("base packages are not installed", {
  repo <- local_repo(list(depC = list()))
  pkg <- local_source_pkg(
    "pkg", imports = c("utils", "tools", "stats", "depC")
  )
  rec <- local_recorded_processes()
  ck <- checker$new(
    plan_local_install(pkg, repos = repo),
    n = 1L, output = withr::local_tempdir(), lib.loc = local_libs(1L),
    repos = repo, restore = FALSE
  )
  while (!ck$is_done()) ck$step()
  installed <- vapply(rec$install, function(x) basename(as.character(x[[1]])), "")
  expect_setequal(installed, c("depC", "pkg"))
})

test_that("tasks of an isolation level with a name share its library", {
  origin <- function(pkg, version = "1.0") {
    pkg_origin(
      package = pkg, version = package_version(version), source = "repo",
      .class = "pkg_origin_repo"
    )
  }
  level <- lib_path_isolated(name = "dev-12345678")
  a <- install_task(origin = origin("a"), lib = level)
  b <- install_task(origin = origin("b", "2.0"), lib = level)
  c <- install_task(origin = origin("c"), lib = lib_path_isolated())
  lib_of <- function(t) lib(t, lib.loc = "/s/checker_lib", lib.root = "/root")

  expect_identical(lib_of(a), "/root/dev-12345678")
  expect_identical(lib_of(b), lib_of(a))
  # without a name, a task is a level of its own
  expect_match(lib_of(c), "^/root/c-[0-9a-f]{8}$")
  # level is a part of what makes the task, so another level is another task
  other <- install_task(origin = origin("a"), lib = lib_path_isolated(name = "release-12345678")) # nolint
  expect_false(as_vertex_name(a) == as_vertex_name(other))
  expect_false(lib_of(a) == lib_of(other))
  expect_identical(
    as_vertex_name(a),
    as_vertex_name(install_task(origin = origin("a"), lib = lib_path_isolated(name = "dev-12345678"))) # nolint
  )

  # it has to be a name of a directory in the root, which is not taken
  for (bad in list("", NA_character_, "a/b", "a\\b", "..", ".", "checker_lib", 1, c("a", "b"))) { # nolint
    expect_error(lib_path_isolated(name = bad), "valid directory name")
  }
})

test_that("library of a task is determined by origin of the package", {
  lib_for <- function(task, ...) {
    lib(task, lib.loc = c("/site/checker_lib", "/site/other"), lib.root = "/root", ...) # nolint
  }

  repo_origin <- pkg_origin(
    package = "p", version = package_version("1.0"), source = "repo",
    .class = "pkg_origin_repo"
  )
  local_origin <- pkg_origin(
    package = "p", version = package_version("1.0"), source = "/src/p",
    .class = "pkg_origin_local"
  )
  local_origin2 <- pkg_origin(
    package = "p", version = package_version("2.0"), source = "/src/p",
    .class = "pkg_origin_local"
  )

  # repository packages share the first allowed library
  expect_identical(lib_for(install_task(origin = repo_origin)), "/site/checker_lib") # nolint
  # but anything local is isolated, deterministically, under the given root
  l1 <- lib_for(install_task(origin = local_origin))
  expect_match(l1, "^/root/p-[0-9a-f]{8}$")
  expect_identical(l1, lib_for(install_task(origin = local_origin)))
  # while another version of it does not reuse the library
  expect_false(l1 == lib_for(install_task(origin = local_origin2)))
  # and the same package with isolated library requested explicitly
  l3 <- lib_for(install_task(origin = repo_origin, lib = lib_path_isolated()))
  expect_match(l3, "^/root/p-[0-9a-f]{8}$")
  expect_false(l3 == l1)
  # checks never need a library
  expect_identical(
    lib(check_task(origin = repo_origin), lib.loc = "/x", lib.root = "/r"),
    character(0)
  )
})

# What is installed where, by name of the library
packages_by_lib <- function(installs) {
  lapply(
    split(
      vapply(installs, installed_package, character(1L)),
      vapply(installs, function(x) basename(x$lib), character(1L))
    ),
    sort
  )
}

test_that("what is built against the package under test shares its library", {
  # `depX` depends on the package under test, and so does `rv_via`, which also
  # depends on depX. depX has to be installed against some version of it, and
  # has to be the one it is going to be used with.
  setup <- universe_setup(extra = list(
    depX = list(imports = "tgt"),
    rv_via = list(imports = c("tgt", "depX"))
  ))
  run <- run_recorded_plan(setup, lib.loc = local_libs(1L), revdeps = "rv_via")
  g <- run$graph
  expect_valid_task_graph(g)

  by_lib <- packages_by_lib(run$rec$install)
  dev <- by_lib[startsWith(names(by_lib), "dev-")]
  release <- by_lib[startsWith(names(by_lib), "release-")]
  expect_identical(unname(dev), list(c("depX", "tgt")))
  expect_identical(unname(release), list(c("depX", "tgt")))

  # nothing which does not depend on it is there, and the package under test
  # is not in the shared library, where it could take part in checks which
  # it should not
  expect_identical(by_lib[["checker_lib"]], c("depA", "depB", "depC"))

  seeds <- stats::setNames(
    vcapply(graph_tasks(g)[graph_kinds(g) == "check"], function(t) t$seed),
    igraph::V(g)$name[graph_kinds(g) == "check"]
  )
  for (call in run$rec$check) {
    seed <- seeds[[basename(call$check_dir)]]
    libpath <- basename(resolve_path(call$libpath))
    # own version first, and no other one anywhere on the path
    expect_match(libpath[[1]], paste0("^", seed, "-[0-9a-f]{8}$"))
    other <- setdiff(c("dev", "release"), seed)
    expect_false(any(startsWith(libpath, other)))
  }

  # installed against what it is used with
  for (call in run$rec$install) {
    if (installed_package(call) != "depX") next
    level <- sub("-[0-9a-f]{8}$", "", basename(call$lib))
    paths <- basename(resolve_path(call$libpaths))
    expect_true(any(startsWith(paths, level)))
    expect_false(any(startsWith(paths, setdiff(c("dev", "release"), level))))
  }
})

test_that("what the package under test is installed against is the same task for all checks", { # nolint
  setup <- universe_setup(extra = list(
    depX = list(imports = "tgt"),
    rv_via = list(imports = c("tgt", "depX")),
    rv_via2 = list(imports = c("tgt", "depX"))
  ))
  g <- universe_checker(
    setup = setup, revdeps = c("rv_via", "rv_via2")
  )$graph
  expect_valid_task_graph(g)

  # one installation for each of the versions, shared by both reverse
  # dependencies, and none of the shared one
  depX <- graph_nodes(g, "install", "depX")
  expect_length(depX, 2L)
  expect_true(all(vcapply(depX, install_lib_kind, g = g) == "isolated"))
  for (node in depX) {
    parents <- igraph::neighbors(g, node, mode = "in")$name
    expect_length(parents[parents %in% graph_nodes(g, "check")], 2L)
  }
  expect_length(graph_nodes(g, "install", "tgt"), 2L)
})

test_that("only what depends on the package under test is in its library", {
  # depY depends on depX, which depends on tgt, depZ on neither
  setup <- universe_setup(extra = list(
    depX = list(imports = "tgt"),
    depY = list(imports = "depX"),
    depZ = list(imports = "depC"),
    rv_chain = list(imports = c("tgt", "depY", "depZ"))
  ))
  run <- run_recorded_plan(setup, lib.loc = local_libs(1L), revdeps = "rv_chain")
  by_lib <- packages_by_lib(run$rec$install)

  expect_identical(
    unname(by_lib[startsWith(names(by_lib), "dev-")]),
    list(c("depX", "depY", "tgt"))
  )
  expect_identical(
    unname(by_lib[startsWith(names(by_lib), "release-")]),
    list(c("depX", "depY", "tgt"))
  )
  expect_identical(by_lib[["checker_lib"]], c("depA", "depB", "depC", "depZ"))
})

test_that("package which suggests its reverse dependency does not mix versions", { # nolint
  # tgt suggests rv_one, which imports tgt: a cycle, which is possible as
  # soft dependencies are not needed for installation
  setup <- universe_setup(tgt = list(imports = "depA", suggests = "rv_one"))
  run <- run_recorded_plan(setup, lib.loc = local_libs(1L), revdeps = "rv_one")
  g <- run$graph

  expect_false(igraph::is_dag(g))
  expect_valid_task_graph(g)

  by_lib <- packages_by_lib(run$rec$install)
  expect_identical(
    unname(by_lib[startsWith(names(by_lib), "dev-")]),
    list(c("rv_one", "tgt"))
  )
  expect_identical(
    unname(by_lib[startsWith(names(by_lib), "release-")]),
    list(c("rv_one", "tgt"))
  )
  # neither of them ended up built against the other version, in the shared
  # library
  expect_identical(by_lib[["checker_lib"]], c("depA", "depB", "depC"))
  expect_true(run$checker$is_done())
})

test_that("failed installation of the package under test has no fallback", {
  setup <- universe_setup(extra = list(
    depX = list(imports = "tgt"),
    rv_via = list(imports = c("tgt", "depX"))
  ))
  run <- run_recorded_plan(setup, lib.loc = local_libs(1L), revdeps = "rv_via")

  # the only places where the package under test could be found by a check
  # are libraries of its versions. If installation of one of them fails
  # there is nothing to fall back to, and the check fails, instead of passing
  # with the other version.
  tgt_libs <- vapply(
    Filter(function(x) installed_package(x) == "tgt", run$rec$install),
    function(x) basename(x$lib),
    character(1L)
  )
  expect_false("checker_lib" %in% tgt_libs)
  expect_length(tgt_libs, 2L)
})
