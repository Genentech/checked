# Behaviour beyond the reference (remotes) implementation. Not required of the
# baseline, but wanted from the replacement. Engine agnostic, offline.

test_that("zip archives are unpacked", {
  skip_if_remotes_engine("zip archives")
  fx <- local_remote_fixtures()
  skip_if_not(file.exists(fx$zip), "zip is not available")

  src <- get_remote_package_source(remote_spec(paste0("url::", fx$url("depA.zip"))))

  expect_package_source(src, "depA", "0.1.0")
})

test_that("git repositories can be given as a plain path", {
  skip_if_remotes_engine("git remotes with a path rather than a url")
  skip_if_no_git()
  fx <- local_remote_fixtures()

  src <- get_remote_package_source(remote_spec(paste0("git::", fx$git)))

  expect_package_source(src, "depG", "0.2.0")
})

test_that("remotes pointing at CRAN style packages are left to repositories", {
  skip_if_remotes_engine("cran:: and bare package names")
  fx <- local_remote_fixtures()
  path <- local_consumer(
    c("cran::somepkg", "otherpkg", paste0("local::", fx$dir)),
    imports = c("somepkg", "otherpkg", "depA")
  )

  tasks <- get_remote_tasks(pkg_origin_local(path))

  expect_identical(remote_task_packages(tasks), "depA")
})

test_that("an unreachable remote error tells which remote failed", {
  skip_if_remotes_engine("error message")
  fx <- local_remote_fixtures()
  spec <- paste0("url::", fx$url("does-not-exist.tar.gz"))

  expect_error(
    get_remote_package_source(remote_spec(spec)),
    "does-not-exist",
    fixed = TRUE
  )
})

test_that("an entry of an unsupported type names the type in the error", {
  skip_if_remotes_engine("error message")
  path <- local_consumer("nosuchtype::owner/repo", imports = "depA")

  expect_error(get_remote_tasks(pkg_origin_local(path)), "nosuchtype")
})

test_that("adding remotes does not require the remotes package", {
  skip_if_remotes_engine("independence from the remotes package")
  r_dir <- testthat::test_path("..", "..", "R")
  skip_if_not(dir.exists(r_dir), "package sources are not available")

  code <- unlist(lapply(
    list.files(r_dir, pattern = "[.][Rr]$", full.names = TRUE),
    readLines
  ))
  code <- code[!grepl("^\\s*#", code)]

  expect_false(any(grepl("remotes::|\"remotes\"|getNamespace\\(\"remotes\"", code)))
})

test_that("remotes are permitted regardless of the remotes package", {
  skip_if_remotes_engine("independence from the remotes package")
  withr::local_options(list(checked.add_remotes = TRUE))
  # Pretend the reference package is not installed
  testthat::local_mocked_bindings(
    requireNamespace = function(package, ...) !identical(package, "remotes"),
    .package = "base"
  )

  expect_true(remotes_permitted())
})
