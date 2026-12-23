test_that("isolate_libs_env points user and site libraries to a void directory", {
  env <- isolate_libs_env(c("FOO" = "bar", "R_LIBS_SITE" = "/some/site-lib"))

  expect_identical(env[["FOO"]], "bar")
  expect_identical(env[["R_LIBS_USER"]], env[["R_LIBS_SITE"]])
  expect_false(dir.exists(env[["R_LIBS_SITE"]]))
  expect_identical(sum(names(env) == "R_LIBS_SITE"), 1L)
  expect_identical(
    names(isolate_libs_env(NULL)),
    c("R_LIBS_USER", "R_LIBS_SITE")
  )
})

# Library paths (names of directories) which each R process, which
# `R CMD INSTALL` started, had at its start, as recorded in the install log
recorded_libs <- function(log) {
  lines <- readLines(log, warn = FALSE)
  header <- grep("^\\[checked\\] R processes started by R CMD INSTALL", lines)
  if (length(header) != 1L) return(list())
  rows <- lines[(header + 1L):length(lines)]
  rows <- sub("^\\[checked\\]   ", "", rows[startsWith(rows, "[checked]   ")])
  lapply(strsplit(sub("^.* [|] ", "", rows), "|", fixed = TRUE), basename)
}

# Builds a package which imports `leaked`, a package which exists only in a
# library which is NOT passed to the install process.
make_pkg_importing <- function(dir, name, imports) {
  path <- file.path(dir, name)
  dir.create(file.path(path, "R"), recursive = TRUE)
  writeLines(
    c(
      paste("Package:", name), "Version: 1.0.0", "Title: T", "Description: D.",
      "License: GPL-3", "Authors@R: person('A', 'B', email = 'a@b.c', role = c('aut', 'cre'))", # nolint
      if (length(imports)) paste("Imports:", imports)
    ),
    file.path(path, "DESCRIPTION")
  )
  writeLines("", file.path(path, "NAMESPACE"))
  writeLines("x <- 1", file.path(path, "R", "x.R"))
  path
}

test_that("install_process does not see libraries it was not given", {
  skip_on_cran()
  tmp <- withr::local_tempdir()
  leaked_lib <- file.path(tmp, "leaked_lib")
  dir.create(leaked_lib)
  leaked <- make_pkg_importing(tmp, "leakedpkg", NULL)
  callr::rcmd_safe("INSTALL", c("-l", leaked_lib, leaked))
  target <- make_pkg_importing(tmp, "targetpkg", "leakedpkg")

  install <- function(lib) {
    p <- install_process$new(
      target,
      lib = lib,
      libpaths = c(lib, .Library),
      repos = NULL,
      type = "source",
      dependencies = FALSE,
      log = file.path(tmp, "install.log")
    )
    p$wait()
    dir.exists(file.path(lib, "targetpkg"))
  }

  # Leak the library through every channel R uses for library paths.
  withr::local_envvar(c(
    R_LIBS = leaked_lib,
    R_LIBS_USER = leaked_lib,
    R_LIBS_SITE = leaked_lib
  ))
  expect_false(install(file.path(tmp, "lib1")))

  # Control: once the library is explicitly given the package installs.
  p <- install_process$new(
    target,
    lib = file.path(tmp, "lib2"),
    libpaths = c(file.path(tmp, "lib2"), leaked_lib, .Library),
    repos = NULL,
    type = "source",
    dependencies = FALSE,
    log = file.path(tmp, "install2.log")
  )
  p$wait()
  expect_true(
    dir.exists(file.path(tmp, "lib2", "targetpkg")),
    info = paste(
      paste(readLines(file.path(tmp, "install2.log")), collapse = "\n"),
      "--- what the subprocess sees:",
      explain_install_env(c(file.path(tmp, "lib2"), leaked_lib, .Library)),
      sep = "\n"
    )
  )
})

test_that("install_process ignores libraries named in the user Renviron", {
  skip_on_cran()
  # `R CMD INSTALL`, which installation is run with, is a new R process which
  # reads the user level Renviron file. It must not be able to add a library
  # which the task was not given (nor to replace the ones it was).
  tmp <- withr::local_tempdir()
  leaked_lib <- file.path(tmp, "leaked_lib")
  dir.create(leaked_lib)
  leaked <- make_pkg_importing(tmp, "leakedpkg", NULL)
  callr::rcmd_safe("INSTALL", c("-l", leaked_lib, leaked))
  target <- make_pkg_importing(tmp, "targetpkg", "leakedpkg")

  installed_with <- function(renviron_line, name) {
    renviron <- file.path(tmp, paste0(name, ".Renviron"))
    writeLines(renviron_line, renviron)
    lib <- file.path(tmp, paste0("lib-", name))
    withr::with_envvar(c(R_ENVIRON_USER = renviron), {
      p <- install_process$new(
        target,
        lib = lib,
        libpaths = c(lib, .Library),
        repos = NULL,
        type = "source",
        dependencies = FALSE,
        log = file.path(tmp, paste0(name, ".log"))
      )
      p$wait()
    })
    dir.exists(file.path(lib, "targetpkg"))
  }

  path <- gsub("\\\\", "/", leaked_lib)
  expect_false(installed_with(paste0("R_LIBS_USER=", path), "user"))
  expect_false(installed_with(paste0("R_LIBS=", path), "libs"))
})

test_that("install_process is not affected by startup files it inherited", {
  skip_on_cran()
  # Processes which start this one (e.g. `callr`, which `rcmdcheck` runs
  # `R CMD check` with) leave site level startup files in the environment, and
  # R which `R CMD INSTALL` starts reads them. They must neither remove the
  # libraries the task was given, nor add the ones it was not.
  tmp <- withr::local_tempdir()
  dep_lib <- file.path(tmp, "dep_lib")
  other_lib <- file.path(tmp, "other_lib")
  hidden_lib <- file.path(tmp, "hidden_lib")
  vapply(c(dep_lib, other_lib, hidden_lib), dir.create, logical(1L))
  callr::rcmd_safe("INSTALL", c("-l", dep_lib, make_pkg_importing(tmp, "deppkg", NULL)))
  callr::rcmd_safe("INSTALL", c("-l", hidden_lib, make_pkg_importing(tmp, "hiddenpkg", NULL)))
  needs_dep <- make_pkg_importing(tmp, "needsdep", "deppkg")
  needs_hidden <- make_pkg_importing(tmp, "needshidden", "hiddenpkg")

  slash <- function(x) gsub("\\\\", "/", x)
  write_startup <- function(name, lines) {
    path <- file.path(tmp, name)
    writeLines(lines, path)
    path
  }
  # replaces the libraries, as the files of an outer callr process do
  site_profile <- write_startup(
    "site-profile.R", sprintf('.libPaths(c("%s"))', slash(other_lib))
  )
  site_renviron <- write_startup(
    "site.Renviron", sprintf('R_LIBS="%s"', slash(other_lib))
  )
  # adds a library, as the profile of a user can
  user_profile <- write_startup(
    "user-profile.R", sprintf('.libPaths(c("%s", .libPaths()))', slash(hidden_lib))
  )

  installs <- function(pkg, name, vars, libs) {
    lib <- file.path(tmp, paste0("lib-", name))
    withr::with_envvar(vars, {
      p <- install_process$new(
        pkg,
        lib = lib,
        libpaths = c(lib, libs, .Library),
        repos = NULL,
        type = "source",
        dependencies = FALSE,
        log = file.path(tmp, paste0(name, ".log"))
      )
      p$wait()
    })
    dir.exists(file.path(lib, basename(pkg)))
  }

  expect_true(installs(needs_dep, "clean", c(), dep_lib))
  expect_true(installs(needs_dep, "siteprofile", c(R_PROFILE = site_profile), dep_lib)) # nolint
  expect_true(installs(needs_dep, "siterenviron", c(R_ENVIRON = site_renviron), dep_lib)) # nolint
  expect_false(installs(needs_hidden, "userprofile", c(R_PROFILE_USER = user_profile), dep_lib)) # nolint

  # what the R processes of the installation had is in the log, and it is the
  # truth: the libraries given, with nothing replaced by the inherited files and
  # nothing added
  seen <- function(name) {
    processes <- recorded_libs(file.path(tmp, paste0(name, ".log")))
    expect_gt(length(processes), 0L)
    processes
  }
  for (name in c("clean", "siteprofile", "siterenviron")) {
    for (libs in seen(name)) {
      expect_true("dep_lib" %in% libs, info = name)
      expect_false(any(c("other_lib", "hidden_lib") %in% libs), info = name)
    }
  }
  for (libs in seen("userprofile")) {
    expect_false("hidden_lib" %in% libs)
  }
})

test_that("install_process logs which libraries the installation can see", {
  skip_on_cran()
  tmp <- withr::local_tempdir()
  dep_lib <- file.path(tmp, "dep_lib")
  lib <- file.path(tmp, "lib")
  dir.create(dep_lib)
  callr::rcmd_safe("INSTALL", c("-l", dep_lib, make_pkg_importing(tmp, "deppkg", NULL)))
  target <- make_pkg_importing(tmp, "needsdep", "deppkg")
  log <- file.path(tmp, "install.log")
  p <- install_process$new(
    target, lib = lib, libpaths = c(lib, dep_lib, .Library),
    repos = NULL, type = "source", dependencies = FALSE, log = log
  )
  p$wait()

  lines <- readLines(log, warn = FALSE)
  record <- function(what) {
    line <- grep(paste0("^\\[checked\\] ", what, ": "), lines, value = TRUE)
    expect_length(line, 1L)
    sub("^[^:]*: ", "", line)
  }

  expect_match(record("installing"), "needsdep$")
  expect_identical(basename(record("install library")), "lib")
  for (what in c(
    "library paths of the install process",
    "R_LIBS of R CMD INSTALL"
  )) {
    paths <- basename(strsplit(record(what), "|", fixed = TRUE)[[1]])
    expect_identical(paths[1:2], c("lib", "dep_lib"), info = what)
  }

  # R processes which R CMD INSTALL started, all of which can load the
  # dependency from where it is, and have the library of the installation. How
  # many there are depends on the platform (R CMD INSTALL runs a few steps in
  # separate processes on Unix, and on Windows it seems to do them in its own),
  # but there is always the one which is R CMD INSTALL itself.
  processes <- recorded_libs(log)
  expect_gte(length(processes), 1L)
  expect_true(all(vapply(processes, function(p) "dep_lib" %in% p, logical(1L))))
  expect_true(all(vapply(processes, function(p) "lib" %in% p, logical(1L))))
  # the log is written before the installation, so it is there when it fails
  expect_true(which(startsWith(lines, "[checked] installing")) < which(grepl("installing \\*source\\*", lines))) # nolint
})

test_that("check_dependencies and as_pkg_dependencies accept all documented input", { # nolint
  expect_identical(check_dependencies("all"), as.character(unlist(DEP)))
  expect_identical(check_dependencies(TRUE), as.character(unlist(DEP)))
  expect_identical(check_dependencies("strong"), as.character(unlist(DEP_STRONG)))
  expect_identical(check_dependencies(NA), as.character(unlist(DEP_STRONG)))
  expect_identical(
    check_dependencies(c("Depends", "Imports")),
    c("Depends", "Imports")
  )
  expect_warning(
    expect_identical(check_dependencies(c("Imports", "bogus")), "Imports")
  )

  expect_identical(
    as_pkg_dependencies(c("Depends", "Imports"))$direct,
    DEP[c("Depends", "Imports")]
  )
  expect_identical(as_pkg_dependencies(NA)$direct, DEP[c("Depends", "Imports", "LinkingTo")]) # nolint
})

test_that("fetch_package_source never leaves partial downloads behind", {
  dest <- withr::local_tempdir()
  expect_error(
    suppressWarnings(fetch_package_source(
      file_url(file.path(dest, "does-not-exist_1.0.0.tar.gz")),
      dest
    )),
    "Failed to download"
  )
  expect_length(list.files(dest, all.files = TRUE, no.. = TRUE), 0L)

  src <- file.path(dest, "src")
  dir.create(src)
  writeLines("content", file.path(src, "pkg_1.0.0.tar.gz"))
  out <- file.path(dest, "out")
  dir.create(out)
  res <- fetch_package_source(
    file_url(file.path(src, "pkg_1.0.0.tar.gz")),
    out
  )
  expect_true(file.exists(res))
  expect_identical(list.files(out), "pkg_1.0.0.tar.gz")
})

test_that("rcmdcheck_from_json reports missing results descriptively", {
  expect_error(
    rcmdcheck_from_json(file.path(tempdir(), "missing", "result.json")),
    "R CMD check results not found"
  )
})
