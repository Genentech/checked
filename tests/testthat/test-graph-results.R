# Results are read from the graph: which result belongs to which check. The
# development and the release check of the same reverse dependency have to be
# paired correctly, otherwise problems would be reported the other way round.

write_check_result <- function(
  output,
  node,
  warnings = character(),
  errors = character(),
  status = 0L
) {
  dir <- path_check_output(output, node)
  dir.create(dir, recursive = TRUE)
  rcmdcheck_to_json(
    structure(
      list(
        package = "pkg", version = "1.0.0", status = status,
        errors = errors, notes = character(), warnings = warnings
      ),
      class = "rcmdcheck"
    ),
    file.path(dir, "result.json")
  )
}

warning_text <- function(what) {
  sprintf("checking %s ... WARNING\nSomething is wrong with %s.", what, what)
}

test_that("results of checks are paired by their development and release role", {
  rec <- local_fake_tasks(instant = TRUE)
  output <- withr::local_tempdir()
  setup <- universe_setup()
  ck <- scheduling_checker(setup = setup, output = output, n = 3L)
  g <- ck$graph
  seed <- function(node) {
    graph_tasks(g)[[match(node, igraph::V(g)$name)]]$seed
  }
  node_of <- function(revdep, which) {
    nodes <- graph_nodes(g, "check", revdep)
    nodes[vapply(nodes, seed, character(1L)) == which]
  }

  # rv_one broke in development version only, rv_mid was broken in release
  # and was fixed, the rest does not change
  write_check_result(output, node_of("rv_one", "dev"), warning_text("new"))
  write_check_result(output, node_of("rv_one", "release"))
  write_check_result(output, node_of("rv_mid", "dev"))
  write_check_result(output, node_of("rv_mid", "release"), warning_text("old"))
  for (revdep in c("rv_double", "rv_soft", "rv_enh")) {
    for (which in c("dev", "release")) {
      write_check_result(output, node_of(revdep, which), warning_text("same"))
    }
  }
  ck <- scheduling_checker(setup = setup, output = output, restore = TRUE, n = 3L)
  expect_true(ck$is_done())

  res <- results(ck)
  expect_s3_class(res, "checked_results")
  expect_length(res, 1L)
  by_revdep <- res[[1]]
  expect_length(by_revdep, 5L)
  get <- function(revdep) by_revdep[[grep(paste0("-", revdep, "-of-"), names(by_revdep))]]

  expect_length(get("rv_one")$warnings$issues, 1L)
  expect_match(get("rv_one")$warnings$issues[[1]], "Something is wrong with new")
  expect_length(get("rv_mid")$warnings$issues, 0L)
  for (revdep in c("rv_double", "rv_soft", "rv_enh")) {
    expect_length(get(revdep)$warnings$issues, 0L)
  }
})

test_that("results are limited to reverse dependencies which were checked", {
  rec <- local_fake_tasks(instant = TRUE)
  output <- withr::local_tempdir()
  setup <- universe_setup()
  ck <- scheduling_checker(
    setup = setup, output = output, n = 3L, revdeps = "rv_soft"
  )
  g <- ck$graph
  for (node in graph_nodes(g, "check")) write_check_result(output, node)
  ck <- scheduling_checker(
    setup = setup, output = output, restore = TRUE, n = 3L,
    revdeps = "rv_soft"
  )

  res <- results(ck)
  expect_length(res[[1]], 1L)
  expect_match(names(res[[1]]), "-rv_soft-of-")
})

test_that("results of an unfinished run are partial and say so", {
  rec <- local_fake_tasks()
  ck <- scheduling_checker(n = 2L)
  expect_warning(results(ck), "does not represnet a completed run")
})

test_that("check which could not be carried out is an issue, not a clean check", {
  rec <- local_fake_tasks(instant = TRUE)
  output <- withr::local_tempdir()
  setup <- universe_setup()
  g <- scheduling_checker(
    setup = setup, output = output, revdeps = c("rv_one", "rv_mid", "rv_soft")
  )$graph
  seed <- function(node) graph_tasks(g)[[match(node, igraph::V(g)$name)]]$seed
  node_of <- function(revdep, which) {
    nodes <- graph_nodes(g, "check", revdep)
    nodes[vapply(nodes, seed, character(1L)) == which]
  }

  # rv_one could not be checked against the development version, rv_mid
  # against none of the versions, rv_soft is fine
  write_check_result(output, node_of("rv_one", "dev"), status = 1L)
  write_check_result(output, node_of("rv_one", "release"))
  write_check_result(output, node_of("rv_mid", "dev"), status = 1L)
  write_check_result(output, node_of("rv_mid", "release"), status = 1L)
  write_check_result(output, node_of("rv_soft", "dev"))
  write_check_result(output, node_of("rv_soft", "release"))
  ck <- scheduling_checker(
    setup = setup, output = output, restore = TRUE,
    revdeps = c("rv_one", "rv_mid", "rv_soft")
  )

  by_revdep <- results(ck)[[1]]
  get <- function(revdep) by_revdep[[grep(paste0("-", revdep, "-of-"), names(by_revdep))]]

  expect_length(get("rv_one")$errors$issues, 1L)
  expect_match(get("rv_one")$errors$issues[[1]], "could not be carried out")
  # it is not a new problem when it was the same for the release version
  expect_length(get("rv_mid")$errors$issues, 0L)
  expect_length(get("rv_soft")$errors$issues, 0L)
})

test_that("check which reports issues is not changed", {
  base <- list(
    package = "p", version = "1", status = 1L,
    errors = "checking tests ... ERROR\nfailed", warnings = character(),
    notes = character()
  )
  expect_identical(incomplete_check_as_error(base), base)

  ok <- modifyList(base, list(status = 0L, errors = character()))
  expect_identical(incomplete_check_as_error(ok), ok)

  # without a status (older results) there is nothing to say
  no_status <- ok
  no_status$status <- NULL
  expect_identical(incomplete_check_as_error(no_status), no_status)

  broken <- modifyList(ok, list(status = 1L, errors = list()))
  expect_match(incomplete_check_as_error(broken)$errors, "exit status 1")
})
