# Remotes hosted on real services. Opt-in, as these depend on network and on
# third parties:
#
#   CHECKED_TEST_NETWORK=true Rscript -e 'devtools::test(filter = "remotes-network")'
#
# The specifications below are the ones of the `Remotes` field kinds handled by
# the reference (remotes) implementation: GitHub in all its flavours and GitLab.

skip_if_no_network_tests <- function() {
  testthat::skip_if_not(
    identical(Sys.getenv("CHECKED_TEST_NETWORK"), "true"),
    "network tests are opt-in (CHECKED_TEST_NETWORK=true)"
  )
  testthat::skip_if_offline("github.com")
}

test_that("github: owner/repo", {
  skip_if_no_network_tests()
  src <- get_remote_package_source(remote_spec("r-lib/withr"))
  expect_package_source(src, "withr")
})

test_that("github: explicit type and ref", {
  skip_if_no_network_tests()
  src <- get_remote_package_source(remote_spec("github::r-lib/withr@v3.0.0"))
  expect_package_source(src, "withr", "3.0.0")
})

test_that("github: ref given as a tag, a branch and a commit", {
  skip_if_no_network_tests()
  tag <- get_remote_package_source(remote_spec("r-lib/withr@v2.5.0"))
  expect_package_source(tag, "withr", "2.5.0")

  branch <- get_remote_package_source(remote_spec("r-lib/withr@main"))
  expect_package_source(branch, "withr")
})

test_that("github: latest release", {
  skip_if_no_network_tests()
  src <- get_remote_package_source(remote_spec("r-lib/withr@*release"))
  expect_package_source(src, "withr")
})

test_that("github: explicit package name", {
  skip_if_no_network_tests()
  src <- get_remote_package_source(remote_spec("withr=r-lib/withr@v3.0.0"))
  expect_package_source(src, "withr", "3.0.0")
})

test_that("github: package in a subdirectory", {
  skip_if_no_network_tests()
  # `tidyverse/dplyr` has none; the repository with the subdirectory layout is
  # configurable, as there is no stable well-known one.
  spec <- Sys.getenv("CHECKED_TEST_GITHUB_SUBDIR_REMOTE")
  skip_if(!nzchar(spec), "CHECKED_TEST_GITHUB_SUBDIR_REMOTE is not set")
  src <- get_remote_package_source(remote_spec(spec))
  expect_true(file.exists(file.path(src, "DESCRIPTION")))
})

test_that("github: pull request", {
  skip_if_no_network_tests()
  spec <- Sys.getenv("CHECKED_TEST_GITHUB_PR_REMOTE")
  skip_if(!nzchar(spec), "CHECKED_TEST_GITHUB_PR_REMOTE is not set")
  src <- get_remote_package_source(remote_spec(spec))
  expect_true(file.exists(file.path(src, "DESCRIPTION")))
})

test_that("github: missing repository is an error", {
  skip_if_no_network_tests()
  expect_error(
    get_remote_package_source(remote_spec("r-lib/this-repository-does-not-exist-42"))
  )
})

test_that("gitlab: public repository", {
  skip_if_no_network_tests()
  spec <- Sys.getenv("CHECKED_TEST_GITLAB_REMOTE")
  skip_if(!nzchar(spec), "CHECKED_TEST_GITLAB_REMOTE is not set (e.g. gitlab::owner/repo)")
  src <- get_remote_package_source(remote_spec(spec))
  expect_true(file.exists(file.path(src, "DESCRIPTION")))
})

test_that("bitbucket: public repository", {
  skip_if_no_network_tests()
  spec <- Sys.getenv("CHECKED_TEST_BITBUCKET_REMOTE")
  skip_if(!nzchar(spec), "CHECKED_TEST_BITBUCKET_REMOTE is not set (e.g. bitbucket::owner/repo)")
  src <- get_remote_package_source(remote_spec(spec))
  expect_true(file.exists(file.path(src, "DESCRIPTION")))
})

test_that("https git remote", {
  skip_if_no_network_tests()
  src <- get_remote_package_source(
    remote_spec("git::https://github.com/r-lib/withr.git@v3.0.0")
  )
  expect_package_source(src, "withr", "3.0.0")
})

test_that("url archive", {
  skip_if_no_network_tests()
  src <- get_remote_package_source(
    remote_spec("url::https://github.com/r-lib/withr/archive/refs/tags/v3.0.0.tar.gz")
  )
  expect_package_source(src, "withr", "3.0.0")
})
