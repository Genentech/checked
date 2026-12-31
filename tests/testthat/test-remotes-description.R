# Reading the `Remotes` field of a package. Engine agnostic, offline.

remote_tasks <- function(path) get_remote_tasks(pkg_origin_local(path))

test_that("package without Remotes has no remote tasks", {
  path <- local_source_pkg("plain", imports = "depA")

  expect_length(remote_tasks(path), 0L)
})

test_that("each entry of Remotes becomes an install task of that package", {
  fx <- local_remote_fixtures()
  path <- local_consumer(
    c(paste0("local::", fx$dir), paste0("url::", fx$url("depA_0.1.0.tar.gz")))[1],
    imports = "depA"
  )

  tasks <- remote_tasks(path)

  expect_length(tasks, 1L)
  expect_s3_class(tasks[[1]], "install_task")
  expect_s3_class(tasks[[1]]$origin, "pkg_origin_remote")
  expect_identical(unname(package(tasks[[1]])), "depA")
  expect_package_source(remote_task_sources(tasks), "depA", "0.1.0")
})

test_that("entries of different types are all resolved, in declared order", {
  skip_if_no_git()
  fx <- local_remote_fixtures()
  path <- local_consumer(
    c(
      paste0("local::", fx$mismatched),
      paste0("git::", fx$git_url, "@v1"),
      paste0("url::", fx$url("depA_0.1.0.tar.gz"))
    ),
    imports = c("depN", "depG", "depA")
  )

  tasks <- remote_tasks(path)

  expect_identical(remote_task_packages(tasks), c("depN", "depG", "depA"))
  expect_identical(
    unname(vcapply(tasks, function(t) as.character(t$origin$version))),
    c("2.0.0", "0.1.0", "0.1.0")
  )
})

test_that("entries can be separated by newlines, spaces and trailing commas", {
  fx <- local_remote_fixtures()
  path <- local_consumer(
    paste0(
      "\n  local::", fx$dir, ",\n  local::", fx$mismatched, "  ,\n"
    ),
    imports = c("depA", "depN")
  )

  tasks <- remote_tasks(path)

  expect_setequal(remote_task_packages(tasks), c("depA", "depN"))
})

test_that("a package name can be given explicitly in front of the entry", {
  fx <- local_remote_fixtures()
  path <- local_consumer(paste0("depA=local::", fx$dir), imports = "depA")

  tasks <- remote_tasks(path)

  expect_identical(remote_task_packages(tasks), "depA")
})

test_that("tasks of remotes are install tasks with a library of their own", {
  fx <- local_remote_fixtures()
  path <- local_consumer(paste0("local::", fx$dir), imports = "depA")

  task <- remote_tasks(path)[[1]]

  expect_s3_class(task, "install_task")
  expect_identical(task$type, "source")
  expect_true(nzchar(task$lib))
})

test_that("a malformed Remotes field is an error", {
  fx <- local_remote_fixtures()
  # missing comma between entries
  path <- local_consumer(
    paste0("local::", fx$dir, " local::", fx$mismatched),
    imports = c("depA", "depN")
  )

  expect_error(remote_tasks(path))
})

test_that("an unknown type of remote is an error", {
  path <- local_consumer("nosuchtype::owner/repo", imports = "depA")

  expect_error(remote_tasks(path))
})

test_that("remote origin of a remote origin resolves its own Remotes", {
  fx <- local_remote_fixtures()
  # consumer's remote (itself a package) declares a remote of its own
  middle <- local_consumer(
    paste0("local::", fx$dir),
    package = "middle",
    imports = "depA"
  )
  top <- local_consumer(paste0("local::", middle), imports = "middle")

  tasks <- remote_tasks(top)
  expect_identical(remote_task_packages(tasks), "middle")

  nested <- get_remote_tasks(tasks[[1]])
  expect_identical(remote_task_packages(nested), "depA")
})

test_that("dependencies of a remote origin are read from the acquired source", {
  fx <- local_remote_fixtures()
  middle <- local_consumer(
    paste0("local::", fx$dir),
    package = "middle",
    imports = "depA"
  )
  origin <- pkg_origin_remote(remote = remote_spec(paste0("local::", middle)))
  repo <- local_repo(list(depA = list()))

  deps <- pkg_deps(origin, repos = repo, dependencies = TRUE)

  expect_true("depA" %in% deps$name)
  expect_identical(deps$depth[deps$name == "depA"], "direct")
})

test_that("remotes are not resolved lazily for local origin without them", {
  # the check must not trigger any acquisition (and hence network) when a
  # package does not declare Remotes
  path <- local_source_pkg("plain", imports = "depA")
  expect_silent(remote_tasks(path))
})
