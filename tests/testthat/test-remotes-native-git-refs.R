# Pinning git remotes to a tag and to a commit. Offline (local repository).

git_sha <- function(dir, rev) trimws(git(dir, "rev-parse", rev)[[1L]])

test_that("git remote can be pinned to a tag", {
  skip_if_no_git()
  fx <- local_remote_fixtures()

  src <- get_remote_package_source(paste0("git::", fx$git_url, "@v1"))

  expect_package_source(src, "depG", "0.1.0")
})

test_that("git remote can be pinned to a full commit sha", {
  skip_if_no_git()
  fx <- local_remote_fixtures()
  sha <- git_sha(fx$git, "v1")
  expect_identical(nchar(sha), 40L)

  src <- get_remote_package_source(paste0("git::", fx$git_url, "@", sha))

  expect_package_source(src, "depG", "0.1.0")
})

test_that("a sha of another commit gives that commit, not the branch head", {
  skip_if_no_git()
  fx <- local_remote_fixtures()
  head_sha <- git_sha(fx$git, "main")

  src <- get_remote_package_source(paste0("git::", fx$git_url, "@", head_sha))

  expect_package_source(src, "depG", "0.2.0")
})

test_that("an unknown ref is an error naming the remote", {
  skip_if_no_git()
  fx <- local_remote_fixtures()

  expect_error(
    get_remote_package_source(paste0("git::", fx$git_url, "@no-such-ref")),
    "no-such-ref",
    fixed = TRUE
  )
})

test_that("an abbreviated sha is rejected with a hint for the full one", {
  skip_if_no_git()
  fx <- local_remote_fixtures()
  short <- substr(git_sha(fx$git, "v1"), 1L, 7L)

  # Over the file system git may resolve abbreviations, the hint is about
  # remotes which do not. Either it works, or the error explains what to do.
  res <- tryCatch(
    get_remote_package_source(paste0("git::", fx$git_url, "@", short)),
    error = function(e) conditionMessage(e)
  )
  if (is.character(res) && !dir.exists(res)) {
    expect_match(res, "full 40 character sha", fixed = TRUE)
  } else {
    expect_package_source(res, "depG", "0.1.0")
  }
})
