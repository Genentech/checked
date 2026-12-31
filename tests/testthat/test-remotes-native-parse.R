# Parsing of remote specifications (offline, no files involved)

test_that("owner/repo is a github remote", {
  x <- parse_remote("r-lib/cli")
  expect_identical(x$type, "github")
  expect_identical(x$username, "r-lib")
  expect_identical(x$repo, "cli")
  expect_null(x$ref)
  expect_null(x$subdir)
  expect_identical(x$host, "api.github.com")
})

test_that("github refs, pull requests, releases, subdirs and names", {
  expect_identical(parse_remote("r-lib/cli@v3.6.0")$ref, "v3.6.0")
  expect_identical(parse_remote("r-lib/cli@feature/x")$ref, "feature/x")
  expect_identical(parse_remote("r-lib/cli#123")$pull, "123")
  expect_true(parse_remote("r-lib/cli@*release")$release)
  expect_false(parse_remote("r-lib/cli")$release)

  x <- parse_remote("cli=r-lib/cli/sub/dir@main")
  expect_identical(x$package, "cli")
  expect_identical(x$subdir, "sub/dir")
  expect_identical(x$ref, "main")

  x <- parse_remote("github::r-lib/cli@abc123")
  expect_identical(c(x$type, x$ref), c("github", "abc123"))

  x <- parse_remote("pkg=github::r-lib/cli")
  expect_identical(c(x$package, x$type, x$repo), c("pkg", "github", "cli"))
})

test_that("github urls are understood", {
  x <- parse_remote("https://github.com/r-lib/cli")
  expect_identical(c(x$username, x$repo), c("r-lib", "cli"))
  x <- parse_remote("https://github.com/r-lib/cli.git")
  expect_identical(x$repo, "cli")
  x <- parse_remote("https://github.com/r-lib/cli/tree/v3")
  expect_identical(x$ref, "v3")
  x <- parse_remote("https://github.com/r-lib/cli/pull/12")
  expect_identical(x$pull, "12")
  x <- parse_remote("https://github.com/r-lib/cli/releases/latest")
  expect_true(x$release)
  x <- parse_remote("git@github.com:r-lib/cli.git")
  expect_identical(c(x$username, x$repo), c("r-lib", "cli"))
})

test_that("custom hosts", {
  x <- parse_remote("github@github.acme.com/api/v3::org/repo@dev")
  expect_identical(x$host, "github.acme.com/api/v3")
  expect_identical(c(x$username, x$repo, x$ref), c("org", "repo", "dev"))

  x <- parse_remote("gitlab@git.acme.com::grp/sub/repo")
  expect_identical(x$host, "git.acme.com")
  expect_identical(x$path, "grp/sub/repo")

  x <- parse_remote("bitbucket@bb.acme.com/api::team/repo")
  expect_identical(x$host, "bb.acme.com/api")
})

test_that("gitlab nested groups and refs", {
  x <- parse_remote("gitlab::a/b/c/d@v1")
  expect_identical(x$path, "a/b/c/d")
  expect_identical(x$ref, "v1")
  expect_identical(parse_remote("gitlab::a/b")$ref, "HEAD")
  expect_identical(parse_remote("gitlab::a/b")$host, "gitlab.com")
})

test_that("bitbucket", {
  x <- parse_remote("bitbucket::team/repo@dev")
  expect_identical(c(x$username, x$repo, x$ref), c("team", "repo", "dev"))
  expect_identical(parse_remote("bitbucket::team/repo")$host, "api.bitbucket.org/2.0")
})

test_that("git urls with and without refs", {
  x <- parse_remote("git::https://host.org/a/b.git@v1")
  expect_identical(c(x$url, x$ref), c("https://host.org/a/b.git", "v1"))
  x <- parse_remote("git::https://host.org/a/b.git")
  expect_null(x$ref)
  x <- parse_remote("git::git@host.org:a/b.git")
  expect_identical(x$url, "git@host.org:a/b.git")
  expect_null(x$ref)
  x <- parse_remote("git::git@host.org:a/b.git@feature/x")
  expect_identical(c(x$url, x$ref), c("git@host.org:a/b.git", "feature/x"))
  x <- parse_remote("git::ssh://git@host.org/a/b.git@v1")
  expect_identical(c(x$url, x$ref), c("ssh://git@host.org/a/b.git", "v1"))
  x <- parse_remote("git::file:///tmp/repo@v1")
  expect_identical(c(x$url, x$ref), c("file:///tmp/repo", "v1"))
  expect_identical(parse_remote("git2r::https://h.org/a.git")$type, "git")
})

test_that("svn, url, local, bioc, cran", {
  expect_identical(parse_remote("svn::https://h.org/svn/pkg")$url, "https://h.org/svn/pkg")
  expect_identical(parse_remote("url::https://h.org/p.tar.gz")$url, "https://h.org/p.tar.gz")
  expect_identical(parse_remote("local::/a/b")$path, "/a/b")
  x <- parse_remote("bioc::3.18/S4Vectors")
  expect_identical(c(x$release, x$repo), c("3.18", "S4Vectors"))
  expect_identical(parse_remote("bioc::S4Vectors#abc")$commit, "abc")
  expect_error(parse_remote("bioc::release/S4Vectors#abc"), "both")
  expect_identical(parse_remote("somepkg")$type, "cran")
  expect_identical(parse_remote("cran::somepkg")$type, "cran")
})

test_that("invalid specifications are errors", {
  expect_error(parse_remote("a::b::c"), "Malformed")
  expect_error(parse_remote("nosuch::a/b"), "nosuch")
  expect_error(parse_remote(""), "Empty")
  expect_error(parse_remote(NA_character_))
  expect_error(parse_remote(c("a/b", "c/d")))
  expect_error(parse_remote("github::justname"), "Invalid")
  expect_error(parse_remote(structure(list(), class = "remote")))
})

test_that("Remotes field is split on commas only", {
  expect_identical(split_remotes_field(character(0)), character(0))
  expect_identical(
    split_remotes_field("a/b,\n  c/d ,\n"),
    c("a/b", "c/d")
  )
  expect_error(split_remotes_field("a/b c/d"), "Missing commas")
  expect_error(split_remotes_field("a/b\nc/d"), "Missing commas")
  expect_length(parse_remotes_field(c("a/b", "gitlab::c/d")), 2L)
})
