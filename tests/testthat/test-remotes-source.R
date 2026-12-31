# Acquiring the source of a single remote. Engine agnostic, offline.

test_that("a local directory is resolved to a source copy", {
  fx <- local_remote_fixtures()

  src <- get_remote_package_source(remote_spec(paste0("local::", fx$dir)))

  expect_package_source(src, "depA", "0.1.0")
  # works on a copy, so that the original can't be modified by the checks
  expect_false(identical(normalizePath(src), normalizePath(fx$dir)))
})

test_that("a local archive is unpacked into a package source", {
  fx <- local_remote_fixtures()

  src <- get_remote_package_source(remote_spec(paste0("local::", fx$tarball)))

  expect_package_source(src, "depA", "0.1.0")
})

test_that("a url archive is downloaded and unpacked", {
  fx <- local_remote_fixtures()

  src <- get_remote_package_source(
    remote_spec(paste0("url::", fx$url("depA_0.1.0.tar.gz")))
  )

  expect_package_source(src, "depA", "0.1.0")
})

test_that("archive top level directory does not have to match the package", {
  fx <- local_remote_fixtures()

  src <- get_remote_package_source(
    remote_spec(paste0("url::", fx$url("depA-weird-root.tar.gz")))
  )

  expect_package_source(src, "depA", "0.1.0")
})

test_that("directory name does not have to match the package", {
  fx <- local_remote_fixtures()

  src <- get_remote_package_source(remote_spec(paste0("local::", fx$mismatched)))

  expect_package_source(src, "depN", "2.0.0")
})

test_that("git repository is cloned at its default branch", {
  skip_if_no_git()
  fx <- local_remote_fixtures()

  src <- get_remote_package_source(remote_spec(paste0("git::", fx$git_url)))

  expect_package_source(src, "depG", "0.2.0")
})

test_that("git repository can be pinned to a tag and to a branch", {
  skip_if_no_git()
  fx <- local_remote_fixtures()

  tag <- get_remote_package_source(remote_spec(paste0("git::", fx$git_url, "@v1")))
  branch <- get_remote_package_source(
    remote_spec(paste0("git::", fx$git_url, "@feature"))
  )

  expect_package_source(tag, "depG", "0.1.0")
  expect_package_source(branch, "depG", "0.3.0")
  expect_false(identical(tag, branch))
})

test_that("the same remote is acquired once and cached", {
  fx <- local_remote_fixtures()
  spec <- paste0("local::", fx$dir)

  first <- get_remote_package_source(remote_spec(spec))
  # a file which is not part of the package shows that nothing is re-created
  writeLines("marker", file.path(first, "marker"))
  second <- get_remote_package_source(remote_spec(spec))

  expect_identical(first, second)
  expect_true(file.exists(file.path(second, "marker")))
})

test_that("different remotes do not share a source", {
  fx <- local_remote_fixtures()

  a <- get_remote_package_source(remote_spec(paste0("local::", fx$dir)))
  n <- get_remote_package_source(remote_spec(paste0("local::", fx$mismatched)))

  expect_false(identical(a, n))
})

test_that("a remote which can not be acquired is an error", {
  fx <- local_remote_fixtures()

  expect_error(
    get_remote_package_source(
      remote_spec(paste0("url::", fx$url("does-not-exist.tar.gz")))
    )
  )
})

test_that("pkg_origin_remote describes the acquired package", {
  fx <- local_remote_fixtures()

  origin <- pkg_origin_remote(remote = remote_spec(paste0("local::", fx$dir)))

  expect_s3_class(origin, "pkg_origin_remote")
  # remote origins are local origins, so that they are installed and checked
  # from the acquired source
  expect_s3_class(origin, "pkg_origin_local")
  expect_identical(unname(origin$package), "depA")
  expect_identical(unname(origin$version), package_version("0.1.0"))
  expect_package_source(origin$source, "depA", "0.1.0")
  expect_identical(unname(package(origin)), "depA")
})

test_that("remote origin re-acquires its source when it disappears", {
  fx <- local_remote_fixtures()
  origin <- pkg_origin_remote(remote = remote_spec(paste0("local::", fx$dir)))

  unlink(origin$source, recursive = TRUE)
  expect_false(dir.exists(origin$source))

  restored <- sanitize_pkg_origin_remote(origin)
  expect_package_source(restored$source, "depA", "0.1.0")
})

test_that("remote origin behaves as a local origin for installation", {
  fx <- local_remote_fixtures()
  origin <- pkg_origin_remote(remote = remote_spec(paste0("local::", fx$dir)))

  params <- install_params(origin)
  expect_identical(params$package, origin$source)
  expect_null(params$repos)
  expect_identical(package_install_type(origin), "source")
  expect_identical(check_path(origin), origin$source)

  # also when it was cleaned up in the meantime
  unlink(origin$source, recursive = TRUE)
  expect_package_source(check_path(origin), "depA", "0.1.0")
})
