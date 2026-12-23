create_temp_repo <- function(dir, repo_path) {
  contrib_url <- utils::contrib.url(repo_path, type = "source")
  dir.create(contrib_url, recursive = TRUE)
  sources <- list.files(dir, pattern = "^.*\\.tar\\.gz$", full.names = TRUE)
  vapply(sources, file.copy, FUN.VALUE = logical(1), to = contrib_url)
  tools::write_PACKAGES(contrib_url, type = "source")
}

sources_old <- test_path("fixtures", "revdeps", "v1")
sources_new <- test_path("fixtures", "revdeps", "v2")

dir.create(repo_dir <- tempfile("repo"))
repo <- paste0("file:///", repo_dir)
create_temp_repo(sources_old, repo_dir)

test_that("check_rev_deps works for package with no revdeps", {
  # Ensure source installation to make sure test works also on mac and windows
  withr::with_options(list(pkgType = "source"), {
    expect_no_error(
      checks <- check_rev_deps(
        file.path(sources_new, "pkg.none"),
        n = 1L,
        repos = repo,
        reporter = NULL
      )
    )
  })

  r <- results(checks)
  expect_s3_class(r, "checked_results")
  expect_true(is.list(r))
  expect_length(r, 0L)
})


test_that("check_rev_deps works for package with one breaking change", {
  withr::with_options(list(pkgType = "source"), {
    design <- check_rev_deps(
      file.path(sources_new, "pkg.ok.error"),
      n = 1L,
      repos = repo,
      reporter = NULL
    )
  })

  r <- results(design)
  expect_s3_class(r, "checked_results")
  expect_true(is.list(r))
  expect_named(r)
  expect_length(r, 1L)
  expect_length(r[[1]], 2L)
  expect_s3_class(r[[1]], "rev_dep_dep_results")

  # rev.both.error
  both_error_i <- which(grepl("rev.both.error", names(r[[1]]), fixed = TRUE))
  expect_true(length(both_error_i) == 1)
  r_both_error <- r[[1]][[both_error_i]]
  expect_s3_class(r_both_error, "rcmdcheck_rev_dep_results")

  expect_length(r_both_error$notes$issues, 0L)
  expect_length(r_both_error$notes$potential_issues$new, 0L)
  expect_length(r_both_error$notes$potential_issues$old, 0L)

  expect_length(r_both_error$warnings$issues, 1L)
  expect_true(
    grepl("Missing or unexported object", r_both_error$warnings$issues)
  )
  expect_length(r_both_error$warnings$potential_issues$new, 0L)
  expect_length(r_both_error$warnings$potential_issues$old, 0L)

  expect_length(r_both_error$errors$issues, 1L)
  expect_true(
    grepl("Running the tests in", r_both_error$errors$issues)
  )
  expect_true(
    grepl("is not an exported object from", r_both_error$errors$issues)
  )
  expect_length(r_both_error$errors$potential_issues$new, 0L)
  expect_length(r_both_error$errors$potential_issues$old, 0L)

  # rev.both.ok
  both_ok_i <- which(grepl("rev.both.ok", names(r[[1]]), fixed = TRUE))
  expect_true(length(both_ok_i) == 1)
  r_both_ok <- r[[1]][[both_ok_i]]
  expect_s3_class(r_both_ok, "rcmdcheck_rev_dep_results")

  expect_length(r_both_ok$notes$issues, 0L)
  expect_length(r_both_ok$notes$potential_issues$new, 0L)
  expect_length(r_both_ok$notes$potential_issues$old, 0L)

  expect_length(r_both_ok$warnings$issues, 0L)
  expect_length(r_both_ok$warnings$potential_issues$new, 0L)
  expect_length(r_both_ok$warnings$potential_issues$old, 0L)

  expect_length(r_both_ok$errors$issues, 0L)
  expect_length(r_both_ok$errors$potential_issues$new, 0L)
  expect_length(r_both_ok$errors$potential_issues$old, 0L)
})

test_that("check_rev_deps works for a package without a version in repos", {
  # Ensure source installation to make sure test works also on mac and windows
  withr::with_options(list(pkgType = "source"), {
    expect_no_error(design <- check_rev_deps(
      file.path(sources_new, "pkg.suggests"),
      n = 1L,
      repos = repo,
      reporter = NULL
    ))
  })

  r <- results(design)
  expect_s3_class(r, "checked_results")
  expect_true(is.list(r))
  expect_length(
    list.dirs(file.path(design$output, "checks"), recursive = FALSE),
    4
  )
  expect_named(r)
  expect_length(r, 1L)
  expect_length(r[[1]], 2L)
  expect_s3_class(r[[1]], "rev_dep_dep_results")

  # pkg.none.broken
  none_broken_i <- which(grepl("pkg.none.broken-", names(r[[1]]), fixed = TRUE))
  expect_true(length(none_broken_i) == 1)
  r_none_broken <- r[[1]][[none_broken_i]]
  expect_s3_class(r_none_broken, "rcmdcheck_rev_dep_results")

  expect_length(r_none_broken$notes$issues, 0L)
  expect_length(r_none_broken$notes$potential_issues$new, 0L)
  expect_length(r_none_broken$notes$potential_issues$old, 0L)

  expect_length(r_none_broken$warnings$issues, 0L)
  expect_length(r_none_broken$warnings$potential_issues$new, 0L)
  expect_length(r_none_broken$warnings$potential_issues$old, 0L)

  expect_length(r_none_broken$errors$issues, 1L)
  expect_true(
    grepl("Running the tests in", r_none_broken$errors$issues)
  )
  expect_true(
    grepl("there is no package called", r_none_broken$errors$issues)
  )
  expect_length(r_none_broken$errors$potential_issues$new, 0L)
  expect_length(r_none_broken$errors$potential_issues$old, 0L)


  # pkg.none
  none_i <- which(grepl("pkg.none-", names(r[[1]])))
  expect_true(length(none_i) == 1)
  r_none <- r[[1]][[none_i]]
  expect_s3_class(r_none, "rcmdcheck_rev_dep_results")

  expect_length(r_none$notes$issues, 0L)
  expect_length(r_none$notes$potential_issues$new, 0L)
  expect_length(r_none$notes$potential_issues$old, 0L)

  expect_length(r_none$warnings$issues, 0L)
  expect_length(r_none$warnings$potential_issues$new, 0L)
  expect_length(r_none$warnings$potential_issues$old, 0L)

  expect_length(r_none$errors$issues, 1L)
  expect_true(
    grepl("Running the tests in", r_none$errors$issues)
  )
  expect_true(
    grepl("Reverse suggested deps detected", r_none$errors$issues)
  )
  expect_length(r_none$errors$potential_issues$new, 0L)
  expect_length(r_none$errors$potential_issues$old, 0L)

  # Plot works
  expect_no_error(plot(design$graph))
  expect_no_error(
    g_i <- plot(design$graph, interactive = TRUE)
  )
  expect_s3_class(g_i, "visNetwork")
})

test_that("plan_rev_dep_checks limits plan to the requested reverse dependencies", {
  withr::local_options(list(pkgType = "source"))
  path <- file.path(sources_new, "pkg.ok.error")

  full <- plan_rev_dep_checks(path, repos = repo)
  limited <- plan_rev_dep_checks(path, repos = repo, revdeps = "rev.both.ok")

  checked_packages <- function(plan) {
    tasks <- igraph::V(plan)$task
    is_check_task <- vlapply(tasks, inherits, "check_task")
    sort(unique(vcapply(tasks[is_check_task], package)))
  }
  expect_identical(
    checked_packages(full),
    c("rev.both.error", "rev.both.ok")
  )
  expect_identical(checked_packages(limited), "rev.both.ok")

  # dev and release check of each reverse dependency are kept together
  is_check_task <- vlapply(igraph::V(limited)$task, inherits, "check_task")
  expect_identical(sum(is_check_task), 2L)

  # the plan is a part of the full plan, so progress can be shared between them
  expect_true(all(igraph::V(limited)$name %in% igraph::V(full)$name))
  expect_lt(length(limited), length(full))

  # default does not change, order of the request does not matter
  expect_identical(
    igraph::V(plan_rev_dep_checks(path, repos = repo, revdeps = NULL))$name,
    igraph::V(full)$name
  )
  expect_identical(
    igraph::V(plan_rev_dep_checks(
      path, repos = repo, revdeps = c("rev.both.ok", "rev.both.error")
    ))$name,
    igraph::V(full)$name
  )
})

test_that("plan_rev_dep_checks matches requested reverse dependencies exactly", {
  withr::local_options(list(pkgType = "source"))
  path <- file.path(sources_new, "pkg.ok.error")

  # not a reverse dependency, including partial matches and other cases
  for (name in c("rev.both", "REV.BOTH.OK", "pkg.none", "rev.both.ok ")) {
    expect_error(
      plan_rev_dep_checks(path, repos = repo, revdeps = name),
      "Not reverse dependencies of 'pkg.ok.error'",
      fixed = TRUE
    )
  }

  # error lists what can be requested
  expect_error(
    plan_rev_dep_checks(path, repos = repo, revdeps = c("rev.both.ok", "nope")),
    "'nope'.*Reverse dependencies found: 'rev.both.error', 'rev.both.ok'"
  )

  # nothing is silently checked for an empty or malformed request
  expect_error(plan_rev_dep_checks(path, repos = repo, revdeps = character(0)))
  expect_error(plan_rev_dep_checks(path, repos = repo, revdeps = NA_character_))
  expect_error(plan_rev_dep_checks(path, repos = repo, revdeps = 1))

  # a package without reverse dependencies cannot have any requested
  expect_error(
    plan_rev_dep_checks(
      file.path(sources_new, "pkg.none"), repos = repo, revdeps = "rev.both.ok"
    ),
    "Reverse dependencies found: none"
  )
})

test_that("check_rev_deps checks only the requested reverse dependencies", {
  withr::local_options(list(pkgType = "source"))
  design <- check_rev_deps(
    file.path(sources_new, "pkg.ok.error"),
    n = 1L,
    repos = repo,
    revdeps = "rev.both.error",
    reporter = NULL
  )

  r <- results(design)
  expect_length(r, 1L)
  expect_length(r[[1]], 1L)
  expect_match(names(r[[1]]), "rev.both.error", fixed = TRUE)
  expect_s3_class(r[[1]][[1]], "rcmdcheck_rev_dep_results")
  expect_gt(length(r[[1]][[1]]$errors$issues), 0L)
})
