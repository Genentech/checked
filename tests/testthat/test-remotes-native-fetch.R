# Hosting services: the requests are verified with a mocked transport, and the
# unpacking of what comes back with local archives. Offline.

mock_transport <- function(fx, env = parent.frame()) {
  calls <- new.env()
  calls$downloads <- list()
  calls$json <- list()
  testthat::local_mocked_bindings(
    http_download = function(url, dest, headers = NULL) {
      calls$downloads[[length(calls$downloads) + 1L]] <- list(url = url, headers = headers)
      file.copy(fx$weird_tarball, dest)
      invisible(dest)
    },
    http_json = function(url, headers = NULL) {
      calls$json[[length(calls$json) + 1L]] <- list(url = url, headers = headers)
      if (grepl("/pulls/", url)) {
        list(head = list(ref = "fix", repo = list(full_name = "fork/depA"),
                         user = list(login = "fork")))
      } else if (grepl("/releases$", url)) {
        list(list(tag_name = "v9"), list(tag_name = "v8"))
      } else {
        list(links = list(html = list(href = "https://bitbucket.org/team/depA")))
      }
    },
    .env = env
  )
  calls
}

test_that("github tarball url, ref and authorization", {
  withr::local_envvar(GITHUB_PAT = "secret", GITHUB_TOKEN = NA)
  fx <- local_remote_fixtures()
  calls <- mock_transport(fx)

  src <- get_remote_package_source("r-lib/depA@feature/x")

  expect_package_source(src, "depA", "0.1.0")
  expect_identical(
    calls$downloads[[1]]$url,
    "https://api.github.com/repos/r-lib/depA/tarball/feature%2Fx"
  )
  expect_identical(calls$downloads[[1]]$headers[["Authorization"]], "token secret")
})

test_that("github without a ref uses HEAD and custom hosts are honoured", {
  withr::local_envvar(GITHUB_PAT = NA, GITHUB_TOKEN = NA)
  fx <- local_remote_fixtures()
  calls <- mock_transport(fx)

  get_remote_package_source("r-lib/depA")
  get_remote_package_source("github@ghe.acme.com/api/v3::org/depA")

  expect_identical(
    calls$downloads[[1]]$url,
    "https://api.github.com/repos/r-lib/depA/tarball/HEAD"
  )
  expect_false("Authorization" %in% names(calls$downloads[[1]]$headers))
  expect_identical(
    calls$downloads[[2]]$url,
    "https://ghe.acme.com/api/v3/repos/org/depA/tarball/HEAD"
  )
})

test_that("github pull requests are resolved to the head of the pull", {
  fx <- local_remote_fixtures()
  calls <- mock_transport(fx)

  get_remote_package_source("r-lib/depA#12")

  expect_match(calls$json[[1]]$url, "repos/r-lib/depA/pulls/12$")
  expect_identical(
    calls$downloads[[1]]$url,
    "https://api.github.com/repos/fork/depA/tarball/fix"
  )
})

test_that("github latest release is the newest tag", {
  fx <- local_remote_fixtures()
  calls <- mock_transport(fx)

  get_remote_package_source("r-lib/depA@*release")

  expect_match(calls$downloads[[1]]$url, "tarball/v9$")
})

test_that("github subdirectory is the package", {
  fx <- local_remote_fixtures()
  mono <- file.path(fx$root, "mono")
  dir.create(file.path(mono, "pkgs"), recursive = TRUE)
  file.copy(fx$dir, file.path(mono, "pkgs"), recursive = TRUE)
  make_tarball(mono, file.path(fx$root, "mono.tar.gz"), "mono-main")
  fx$weird_tarball <- file.path(fx$root, "mono.tar.gz")
  mock_transport(fx)

  src <- get_remote_package_source("r-lib/mono/pkgs/depA")
  expect_package_source(src, "depA", "0.1.0")
  expect_error(get_remote_package_source("r-lib/mono/missing"), "missing")
})

test_that("gitlab archive endpoint with nested groups and token", {
  withr::local_envvar(GITLAB_PAT = "glpat")
  fx <- local_remote_fixtures()
  calls <- mock_transport(fx)

  get_remote_package_source("gitlab::grp/sub/depA@v1")
  get_remote_package_source("gitlab@git.acme.com::grp/depA")

  expect_identical(
    calls$downloads[[1]]$url,
    "https://gitlab.com/api/v4/projects/grp%2Fsub%2FdepA/repository/archive.tar.gz?sha=v1"
  )
  expect_identical(calls$downloads[[1]]$headers[["Private-Token"]], "glpat")
  expect_identical(
    calls$downloads[[2]]$url,
    "https://git.acme.com/api/v4/projects/grp%2FdepA/repository/archive.tar.gz"
  )
})

test_that("bitbucket resolves the html url and uses basic authorization", {
  withr::local_envvar(BITBUCKET_USER = "u", BITBUCKET_PASSWORD = "p")
  fx <- local_remote_fixtures()
  calls <- mock_transport(fx)

  get_remote_package_source("bitbucket::team/depA@dev")

  expect_identical(calls$json[[1]]$url, "https://api.bitbucket.org/2.0/repositories/team/depA")
  expect_identical(calls$downloads[[1]]$url, "https://bitbucket.org/team/depA/get/dev.tar.gz")
  expect_identical(
    calls$downloads[[1]]$headers[["Authorization"]],
    paste("Basic", jsonlite::base64_enc("u:p"))
  )
})

test_that("failure messages do not leak credentials", {
  withr::local_envvar(GITHUB_PAT = "supersecret")
  testthat::local_mocked_bindings(
    http_download = function(url, dest, headers = NULL) stop("HTTP status was '404 Not Found'")
  )
  err <- tryCatch(get_remote_package_source("r-lib/nothing"), error = conditionMessage)
  expect_match(err, "r-lib/nothing", fixed = TRUE)
  expect_no_match(err, "supersecret")
})

test_that("http download failure explains what to check", {
  msg <- http_error_message("https://x/y", "cannot open URL: HTTP status was '404 Not Found'")
  expect_match(msg, "https://x/y", fixed = TRUE)
  expect_match(msg, "token")
})

test_that("archives with entries leaving their directory are rejected", {
  skip_if_not(nzchar(Sys.which("tar")))
  dir <- withr::local_tempdir()
  withr::with_dir(dir, {
    dir.create("inner")
    writeLines("x", "evil.txt")
    system2("tar", c("-czf", "../evil.tgz", "-C", "inner", "../evil.txt"),
            stderr = FALSE) |> suppressWarnings()
  })
  skip_if_not(file.exists(file.path(dirname(dir), "evil.tgz")))
  on.exit(unlink(file.path(dirname(dir), "evil.tgz")))
  expect_error(
    get_remote_package_source(paste0("local::", file.path(dirname(dir), "evil.tgz"))),
    "outside"
  )
})

test_that("a directory which is not a package is an error", {
  dir <- withr::local_tempdir()
  expect_error(get_remote_package_source(paste0("local::", dir)), "DESCRIPTION")
})

test_that("git refs which look like options are refused", {
  skip_if_no_git()
  fx <- local_remote_fixtures()
  expect_error(get_remote_package_source(paste0("git::", fx$git_url, "@--upload-pack=x")))
})

test_that("svn repositories are checked out", {
  skip_if_not(nzchar(Sys.which("svn")) && nzchar(Sys.which("svnadmin")))
  fx <- local_remote_fixtures()
  repo <- file.path(fx$root, "svnrepo")
  system2("svnadmin", c("create", shQuote(repo)))
  system2(
    "svn",
    c("import", "-q", "-m", "x", shQuote(fx$dir), shQuote(paste0(fx$url("svnrepo"), "/depA"))),
    stdout = FALSE
  )

  src <- get_remote_package_source(paste0("svn::", fx$url("svnrepo"), "/depA"))

  expect_package_source(src, "depA", "0.1.0")
  expect_false(dir.exists(file.path(src, ".svn")))
})

test_that("git remote's .git directory is not part of the source", {
  skip_if_no_git()
  fx <- local_remote_fixtures()
  src <- get_remote_package_source(paste0("git::", fx$git_url))
  expect_false(dir.exists(file.path(src, ".git")))
})

test_that("remote origin is formatted as its specification", {
  fx <- local_remote_fixtures()
  origin <- pkg_origin_remote(remote = paste0("local::", fx$dir))
  expect_identical(format(origin), paste0("local::", fx$dir))
})

test_that("remote specification with a package name shares the source", {
  fx <- local_remote_fixtures()
  a <- get_remote_package_source(paste0("local::", fx$dir))
  b <- get_remote_package_source(paste0("depA=local::", fx$dir))
  expect_identical(a, b)
})
