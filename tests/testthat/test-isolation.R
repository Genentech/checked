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
