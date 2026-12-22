# Isolation with real installations: no mocks, real subprocesses. A stale copy
# of a package in an allowed library, a library which is not allowed but is
# reachable through the environment variables R uses, and a package which needs
# something only that library has.

build_repo <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  contrib <- utils::contrib.url(root, type = "source")
  dir.create(contrib, recursive = TRUE)

  pkgs <- list(
    depC = list(),
    depB = list(imports = "depC"),
    depA = list(imports = "depB")
  )
  for (pkg in names(pkgs)) {
    path <- do.call(
      local_source_pkg,
      c(list(pkg, installable = TRUE, .local_envir = env), pkgs[[pkg]])
    )
    callr::rcmd_safe("build", c("--no-build-vignettes", path), wd = contrib)
  }
  tools::write_PACKAGES(contrib, type = "source")
  file_url(root)
}

install_into <- function(path, lib) {
  dir.create(lib, showWarnings = FALSE, recursive = TRUE)
  callr::rcmd_safe("INSTALL", c("-l", lib, path))
}

lib_state <- function(lib) {
  pkgs <- list.files(lib)
  stats::setNames(
    vapply(pkgs, function(p) {
      as.character(utils::packageVersion(p, lib.loc = lib))
    }, character(1L)),
    pkgs
  )
}

lib_fingerprint <- function(lib) {
  files <- list.files(lib, recursive = TRUE, full.names = TRUE)
  rlang::hash(list(files, unname(tools::md5sum(files))))
}

test_that("real installs stay in checker libraries and use only allowed ones", {
  skip_on_cran()
  repo <- build_repo()
  withr::local_options(list(pkgType = "source"))
  root <- withr::local_tempdir()

  # allowed library with a stale depA, which has to be upgraded and not used
  site <- file.path(root, "site")
  install_into(
    local_source_pkg("depA", version = "0.5.0", installable = TRUE), site
  )
  # not allowed library, reachable only through the environment
  hidden <- file.path(root, "hidden")
  install_into(local_source_pkg("canary", installable = TRUE), hidden)
  withr::local_envvar(c(
    R_LIBS = hidden, R_LIBS_USER = hidden, R_LIBS_SITE = hidden
  ))

  site_before <- lib_fingerprint(site)
  hidden_before <- lib_fingerprint(hidden)

  # package under development, which needs depA, installed from its sources
  tgt <- local_source_pkg(
    "tgt", version = "2.0.0", imports = "depA", installable = TRUE
  )
  output <- file.path(root, "out")
  ck <- checker$new(
    plan_local_install(tgt, repos = repo),
    n = 2L, output = output, lib.loc = c(site, .Library), repos = repo,
    restore = FALSE, upgrade = TRUE
  )
  run(ck, reporter = NULL)

  logs <- logs_text(file.path(output, "logs"))
  expect_true(ck$is_done(), info = logs)
  expect_true(length(ck$failed_tasks()) == 0L, info = logs)

  # everything which was installed went to libraries of the checker...
  libs <- list.dirs(file.path(output, "libs"), recursive = FALSE)
  expect_setequal(basename(libs)[basename(libs) != "checker_lib"], basename(libs[startsWith(basename(libs), "tgt-")])) # nolint
  expect_identical(
    lib_state(file.path(output, "libs", "checker_lib")),
    c(depA = "1.0.0", depB = "1.0.0", depC = "1.0.0")
  )
  isolated <- libs[startsWith(basename(libs), "tgt-")]
  expect_length(isolated, 1L)
  expect_identical(lib_state(isolated), c(tgt = "2.0.0"), info = logs)

  # ...and nothing else was touched: stale depA is still where it was
  expect_identical(lib_fingerprint(site), site_before)
  expect_identical(lib_state(site), c(depA = "0.5.0"))
  expect_identical(lib_fingerprint(hidden), hidden_before)
})

test_that("a package needing a library which is not allowed fails to install", {
  skip_on_cran()
  repo <- build_repo()
  withr::local_options(list(pkgType = "source"))
  root <- withr::local_tempdir()

  hidden <- file.path(root, "hidden")
  install_into(local_source_pkg("canary", installable = TRUE), hidden)
  withr::local_envvar(c(
    R_LIBS = hidden, R_LIBS_USER = hidden, R_LIBS_SITE = hidden
  ))
  expect_true(requireNamespace("canary", lib.loc = hidden, quietly = TRUE))

  leaky <- local_source_pkg(
    "leaky", imports = "canary", installable = TRUE
  )
  output <- file.path(root, "out")
  ck <- checker$new(
    plan_local_install(leaky, repos = repo),
    n = 1L, output = output, lib.loc = .Library, repos = repo,
    restore = FALSE
  )
  run(ck, reporter = NULL)

  # what it needs is reachable only through variables of the session, so the
  # installation must fail instead of quietly using it
  expect_true(
    length(ck$failed_tasks()) == 1L,
    info = logs_text(file.path(output, "logs"))
  )
  libs <- list.dirs(file.path(output, "libs"), recursive = FALSE)
  expect_false(any(file.exists(file.path(libs, "leaky"))))
  log <- list.files(
    file.path(output, "logs", "leaky"), full.names = TRUE
  )
  expect_match(paste(readLines(log), collapse = "\n"), "canary")
})
