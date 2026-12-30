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
old <- getOption("pkgType")
options(pkgType = "source")

test_that("reporter_basic_tty works as expected for pkg.none", {
  # Entire testing suite takes too long on CRAN, we need to trim it
  skip_on_cran()

  plan <- plan_rev_dep_checks(
    file.path(sources_new, "pkg.none"),
    repos = repo
  )

  design <- checker$new(
    plan,
    n = 1L,
    repos = repo,
    restore = FALSE
  )

  reporter <- reporter_basic_tty()

  expect_snapshot(
    run(design, reporter = reporter),
    # We remove the last line as it reports the time which can change
    transform = function(lines) {
      utils::head(lines, -2L)
    }
  )
})

test_that("reporter_basic_tty works as expected for pkg.ok.error", {
  # Entire testing suite takes too long on CRAN, we need to trim it
  skip_on_cran()

  plan <- plan_rev_dep_checks(
    file.path(sources_new, "pkg.ok.error"),
    repos = repo
  )

  design <- checker$new(
    plan,
    n = 1L,
    repos = repo,
    restore = FALSE
  )

  reporter <- reporter_basic_tty()

  expect_snapshot(
    run(design, reporter = reporter),
    # We remove the last line as it reports the time which can change
    transform = function(lines) {
      lines <- gsub("\\d+(?:\\.\\d+)?(?:ms|s|m)", "", lines)
      lines <- lines[!startsWith(lines, "Results saved in:")]
      lines[!startsWith(lines, "ETA")]
    }
  )
})

test_that("reporter_ansi_tty works as expected for pkg.ok.error", {
  # Entire testing suite takes too long on CRAN, we need to trim it
  skip_on_cran()

  plan <- plan_rev_dep_checks(
    file.path(sources_new, "pkg.ok.error"),
    repos = repo
  )

  design <- checker$new(
    plan,
    n = 1L,
    repos = repo,
    restore = FALSE
  )
  reporter <- reporter_ansi_tty()

  expect_no_error(suppressMessages(
    capture.output(
      run(design, reporter = reporter)
    )
  ))

  expect_s3_class(reporter$buffer, "data.frame")
  expect_equal(NROW(reporter$buffer), 7)
  expect_all_true(reporter$buffer$final)
  expect_all_false(reporter$buffer$updated)
  expect_all_false(reporter$buffer$new)
})

test_that("reporters report where results are stored as the last line", {
  skip_on_cran()

  plan <- plan_rev_dep_checks(
    file.path(sources_new, "pkg.none"),
    repos = repo
  )
  design <- checker$new(plan, n = 1L, repos = repo, restore = FALSE)

  out <- capture.output(
    suppressMessages(run(design, reporter = reporter_ansi_tty())),
    type = "output"
  )
  out <- trimws(unlist(strsplit(cli::ansi_strip(out), "[\r\n]+")))
  out <- out[!startsWith(out, "ETA") & nzchar(out)]
  expect_equal(
    utils::tail(out, 1L),
    paste("Results saved in:", normalizePath(design$output))
  )

  design <- checker$new(plan, n = 1L, repos = repo, restore = FALSE)
  out <- testthat::capture_messages(
    run(design, reporter = reporter_basic_tty())
  )
  # progress bars left by the previous reporter may print after the last line
  out <- trimws(unlist(strsplit(cli::ansi_strip(out), "[\r\n]+")))
  out <- out[!startsWith(out, "ETA") & nzchar(out)]
  expect_equal(
    utils::tail(out, 1L),
    paste("Results saved in:", normalizePath(design$output))
  )
})

test_that("failed_task_summary describes failed install and check tasks", {
  install_node <- list(
    task = structure(
      list(origin = list(package = "pkg")),
      class = c("install_task", "task")
    ),
    process = list(list(log = "/some/log")),
    name = "n1"
  )
  check_node <- list(
    task = structure(
      list(origin = list(package = "pkg")),
      class = c("check_task", "task")
    ),
    process = list(NULL),
    name = "n2"
  )
  local_mocked_bindings(
    is_install = function(x) inherits(x, "install_task"),
    package = function(x) x$origin$package,
    format_task_type = function(x) sub("_task$", "", class(x)[[1]])
  )

  i <- failed_task_summary(install_node, tempdir())
  expect_match(i$reason, "installation")
  expect_equal(i$location, "log: /some/log")

  c <- failed_task_summary(check_node, tempdir())
  expect_match(c$reason, "R CMD check")
  expect_match(c$location, "^output: .*n2$")
})

check_levels <- c("", "NONE", "OK", "NOTE", "WARNING", "ERROR")

fake_check_process <- function(
  checks = factor(character(0), levels = check_levels),
  alive = FALSE,
  exit_status = 0L
) {
  structure(
    list(
      get_checks = function() checks,
      get_duration = function() as.difftime(5, units = "secs"),
      get_time_last_check_start = function() NULL,
      is_alive = function() alive,
      get_r_exit_status = function() exit_status,
      spin = function() "\u2834"
    ),
    class = c("check_process", "R6")
  )
}

test_that("ansi status line shows a check which did not complete as failed", {
  line <- cli::ansi_strip(
    format_status_line_ansi(fake_check_process(exit_status = 1L), width = 200)
  )
  expect_match(line, "failed")
  expect_match(line, "\u2a2f") # error symbol
  expect_false(grepl("starting", line))
  # counted as one error, the way results report it
  expect_match(line, "\\s0\\s+0\\s+0\\s+1\\s")

  # checks parsed before it died do not hide the failure
  checks <- factor(c(a = "OK", b = "OK"), levels = check_levels)
  line <- cli::ansi_strip(format_status_line_ansi(
    fake_check_process(checks, exit_status = 1L),
    width = 200
  ))
  expect_match(line, "failed")
  expect_match(line, "\u2a2f")
})

test_that("ansi status line distinguishes starting, running and finished", {
  starting <- cli::ansi_strip(
    format_status_line_ansi(fake_check_process(alive = TRUE), width = 200)
  )
  expect_match(starting, "starting")

  finished_empty <- cli::ansi_strip(
    format_status_line_ansi(fake_check_process(alive = FALSE), width = 200)
  )
  expect_match(finished_empty, "finished")
  expect_false(grepl("starting|failed", finished_empty))

  checks <- factor(c("one" = "OK", "two" = "WARNING"), levels = check_levels)
  done <- cli::ansi_strip(
    format_status_line_ansi(fake_check_process(checks), width = 200)
  )
  expect_match(done, "\\?") # warning symbol
  expect_false(grepl("failed", done))

  running <- cli::ansi_strip(format_status_line_ansi(
    fake_check_process(checks[1], alive = TRUE),
    width = 200
  ))
  expect_match(running, "checking one")
})

test_that("ansi status line is truncated to the requested width", {
  line <- format_status_line_ansi(
    fake_check_process(exit_status = 1L),
    width = 20
  )
  expect_lte(cli::ansi_nchar(line), 20)
})

test_that("cli_escape protects curly braces from cli interpolation", {
  txt <- "error in {fun}: unexpected '}' at {x}"
  expect_equal(cli::format_inline(cli_escape(txt)), txt)
  expect_equal(cli_escape("no braces"), "no braces")
})

test_that("report_output_location points at the output of the checker", {
  out <- tempfile("out")
  expect_equal(
    report_output_location(list(output = out)),
    paste("Results saved in:", normalizePath(out, mustWork = FALSE))
  )
})

test_that("null reporter prints nothing, not even the results location", {
  skip_on_cran()

  plan <- plan_rev_dep_checks(file.path(sources_new, "pkg.none"), repos = repo)
  design <- checker$new(plan, n = 1L, repos = repo, restore = FALSE)

  expect_silent(run(design, reporter = NULL))
})

test_that("ansi reporter finalizes an interrupted run without hanging", {
  skip_on_cran()

  plan <- plan_rev_dep_checks(
    file.path(sources_new, "pkg.ok.error"),
    repos = repo
  )
  design <- checker$new(plan, n = 1L, repos = repo, restore = FALSE)
  reporter <- reporter_ansi_tty()

  # start some tasks, but interrupt before the run completes
  suppressMessages(capture.output({
    report_start_setup(reporter, design)
    report_start_checks(reporter, design)
    # run until the first check is in progress, so it is reported in buffer
    v <- function() igraph::V(design$graph)
    deadline <- Sys.time() + 120
    while (
      !any(v()$status[is_meta(v()$task)] == STATUS$`in progress`) &&
        Sys.time() < deadline
    ) {
      report_step(reporter, design)
      report_status(reporter, design)
      Sys.sleep(0.1)
    }
    design$terminate()
  }))
  expect_false(design$is_done())
  expect_true(any(reporter$buffer$node != "HEADER" & !reporter$buffer$final))

  # a finalizer which waits for tasks that never finish would be stopped
  # by the time limit with an error
  setTimeLimit(elapsed = 60, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  out <- NULL
  expect_no_error(suppressMessages(
    out <- capture.output(report_finalize(reporter, design))
  ))
  expect_match(
    cli::ansi_strip(utils::tail(out[nzchar(out)], 1L)),
    "^Results saved in: "
  )
})

test_that("ansi reporter does not print empty failure lines on success", {
  skip_on_cran()

  plan <- plan_rev_dep_checks(file.path(sources_new, "pkg.none"), repos = repo)
  design <- checker$new(plan, n = 1L, repos = repo, restore = FALSE)

  out <- capture.output(
    suppressMessages(run(design, reporter = reporter_ansi_tty()))
  )
  out <- cli::ansi_strip(out)
  expect_false(any(grepl("package installation had non-zero", out)))
  out <- out[!grepl("^\\s*(ETA.*)?$", out)]
  expect_match(utils::tail(out, 1L), "^Results saved in:")
})

# log tty reporter ------------------------------------------------------------

log_lines <- function(expr) {
  out <- testthat::capture_messages(expr)
  lines <- trimws(
    unlist(strsplit(cli::ansi_strip(out), "[\r\n]+")),
    which = "right"
  )
  # progress bars of other reporters can be flushed after the output
  lines[!startsWith(lines, "ETA")]
}

test_that("reporter_default uses the log reporter outside of ansi terminals", {
  withr::local_options(cli.num_colors = 1L)
  expect_s3_class(reporter_default(), "reporter_log_tty")
  # the basic reporter stays available as it is
  expect_s3_class(reporter_basic_tty(), "reporter_basic_tty")
  expect_s3_class(reporter_basic_tty(checks_only = TRUE), "reporter")
})

test_that("reporter_log_tty reports installs, revdeps and the results", {
  skip_on_cran()

  plan <- plan_rev_dep_checks(
    file.path(sources_new, "pkg.ok.error"),
    repos = repo
  )
  design <- checker$new(plan, n = 2L, repos = repo, restore = FALSE)
  out <- log_lines(run(design, reporter = reporter_log_tty()))

  expect_true(any(grepl("checks +[0-9]+ tasks", out)))
  expect_true(any(grepl("time +done +task +package +result", out)))

  # installs are reported as they finish
  installs <- grep("\\binstall\\b", out, value = TRUE)
  expect_gt(length(installs), 0L)
  expect_false(any(grepl("started", out)))

  # each reverse dependency is a single row, checks of it are not reported
  # on their own
  revdeps <- grep("^\\s*\\S+\\s+\\d+/\\d+\\s+revdep ", out, value = TRUE)
  expect_length(revdeps, 2L)
  expect_false(any(grepl("\\bcheck\\b", out[-1])))
  expect_match(grep("rev.both.ok", revdeps, value = TRUE), "no new issues")
  expect_match(
    grep("rev.both.error", revdeps, value = TRUE),
    "new:.*E"
  )

  # counter reaches the total in the last reported row
  n_tasks <- sum(is_actionable_task(igraph::V(design$graph)$task))
  expect_match(
    utils::tail(revdeps, 1L),
    sprintf("%d/%d", n_tasks, n_tasks),
    fixed = TRUE
  )

  # summary and location of results are the last lines
  expect_match(out[length(out) - 1L], "^Finished in .*1 revdep with new issues")
  expect_equal(
    out[length(out)],
    paste("Results saved in:", normalizePath(design$output))
  )
})

test_that("reporter_log_tty prints a heartbeat only when asked to", {
  skip_on_cran()

  plan <- plan_rev_dep_checks(
    file.path(sources_new, "pkg.ok.error"),
    repos = repo
  )

  design <- checker$new(plan, n = 2L, repos = repo, restore = FALSE)
  out <- log_lines(run(design, reporter = reporter_log_tty(heartbeat = 0)))
  expect_true(any(grepl("done \\| running: ", out)))

  design <- checker$new(plan, n = 2L, repos = repo, restore = FALSE)
  out <- log_lines(run(design, reporter = reporter_log_tty(heartbeat = Inf)))
  expect_false(any(grepl("running: ", out)))
})

test_that("reporter_log_tty reports local checks as they finish", {
  skip_on_cran()

  examples_path <- system.file("example_packages", package = "checked")
  design <- checker$new(
    plan_local_checks(
      file.path(examples_path, c("exampleGood", "exampleBad")),
      repos = repo
    ),
    n = 1L,
    repos = repo,
    restore = FALSE
  )
  out <- log_lines(run(design, reporter = reporter_log_tty()))

  checks <- grep("\\bcheck\\b", out, value = TRUE)
  expect_length(checks, 2L)
  expect_match(grep("exampleGood", checks, value = TRUE), "OK|NOTE")
  expect_match(grep("exampleBad", checks, value = TRUE), "ERROR|WARNING")
  expect_false(any(grepl("\\brevdep\\b", out)))
})

test_that("reporter_log_tty finalizes an interrupted run", {
  skip_on_cran()

  plan <- plan_rev_dep_checks(
    file.path(sources_new, "pkg.ok.error"),
    repos = repo
  )
  design <- checker$new(plan, n = 2L, repos = repo, restore = FALSE)
  reporter <- reporter_log_tty()

  out <- log_lines({
    report_start_setup(reporter, design)
    report_step(reporter, design)
    design$terminate()
    report_finalize(reporter, design)
  })
  expect_match(out[length(out) - 1L], "^Interrupted after .* tasks done")
  expect_match(out[length(out)], "^Results saved in: ")
})

test_that("revdep verdict compares issues, not their counts", {
  g <- igraph::make_empty_graph(2)
  igraph::V(g)$name <- c("dev", "release")
  design <- list(graph = g, output = tempfile())
  one_note <- c(errors = 0L, warnings = 0L, notes = 1L)
  sides <- list(
    dev = list(failed = FALSE, counts = one_note),
    release = list(failed = FALSE, counts = one_note)
  )

  res <- function(new = 0L, potential = 0L) {
    empty <- list(
      issues = character(0),
      potential_issues = list(new = character(0), old = character(0))
    )
    r <- list(notes = empty, warnings = empty, errors = empty)
    r$notes$issues <- rep("a new note", new)
    r$notes$potential_issues$new <- rep("changed note", potential)
    r
  }
  verdict <- function(r, sides = sides) {
    local_mocked_bindings(results_revdep_check = function(...) r)
    log_revdep_verdict(design, 1L, 2L, sides)
  }

  # one note on both sides: it can be the same or another one
  expect_equal(verdict(res(), sides)$type, "none")
  v <- verdict(res(new = 1L), sides)
  expect_equal(v$type, "new")
  expect_match(cli::ansi_strip(v$text), "new: 1N")
  v <- verdict(res(potential = 1L), sides)
  expect_equal(v$type, "potential")
  expect_match(cli::ansi_strip(v$text), "potential: 1N")
  # new issues take precedence over potential ones
  expect_equal(verdict(res(new = 1L, potential = 1L), sides)$type, "new")

  # issues which are already in release are mentioned as such
  expect_match(
    cli::ansi_strip(verdict(res(), sides)$text),
    "no new issues \\(pre-existing\\)"
  )

  # check which did not complete cannot be compared
  sides$dev$failed <- TRUE
  expect_equal(verdict(res(), sides)$type, "failed")
})

test_that("log reporter helpers format counts of issues", {
  counts <- c(errors = 1L, warnings = 2L, notes = 0L)
  expect_equal(log_format_counts(counts), "1 ERROR, 2 WARNINGS")
  expect_equal(log_format_counts(counts, compact = TRUE), "1E 2W")
  expect_equal(log_level(counts), "error")
  expect_equal(log_level(c(errors = 0L, warnings = 0L, notes = 3L)), "note")
  expect_equal(log_level(c(errors = 0L, warnings = 0L, notes = 0L)), "ok")
  no_issues <- c(errors = 0L, warnings = 0L, notes = 0L)
  expect_match(cli::ansi_strip(log_format_result(no_issues)), "OK$")
  expect_equal(cli::ansi_nchar(pad_ansi(cli::col_red("ab"), 5L)), 5L)
})

# failing installs ------------------------------------------------------------

# Repository with a package whose installation fails (dep.bad), a reverse
# dependency of the package under test which needs it (rev.bad.dep) and one
# which calls a function dropped from the development version (rev.uses.g)
failing_repo <- local({
  repo <- NULL
  function() {
    if (!is.null(repo)) return(repo)
    src <- test_path("fixtures", "failing", "src")
    dir_repo <- tempfile("failing-repo")
    contrib_url <- utils::contrib.url(dir_repo, type = "source")
    dir.create(contrib_url, recursive = TRUE)
    build_dir <- tempfile("failing-build")
    dir.create(build_dir)
    for (pkg in list.files(src, full.names = TRUE)) {
      callr::rcmd_safe(
        "build",
        c("--no-build-vignettes", normalizePath(pkg)),
        wd = build_dir
      )
    }
    file.copy(
      list.files(build_dir, pattern = "\\.tar\\.gz$", full.names = TRUE),
      contrib_url
    )
    tools::write_PACKAGES(contrib_url, type = "source")
    repo <<- paste0("file:///", dir_repo)
    repo
  }
})

failing_checker <- function() {
  repos <- failing_repo()
  checker$new(
    plan_rev_dep_checks(
      test_path("fixtures", "failing", "dev", "pkg.target"),
      repos = repos
    ),
    n = 2L,
    repos = repos,
    restore = FALSE
  )
}

test_that("reporter_log_tty reports failed installs and new issues", {
  skip_on_cran()

  design <- failing_checker()
  out <- log_lines(run(design, reporter = reporter_log_tty()))

  failed <- grep("install +dep.bad", out, value = TRUE)
  expect_length(failed, 1L)
  expect_match(failed, "FAILED")
  # where to look for the reason is the next line
  expect_match(out[which(out == failed) + 1L], "log: .*dep.bad.*\\.log$")

  # development version removed `g`, which is used by rev.uses.g
  expect_match(
    grep("revdep +rev.uses.g", out, value = TRUE),
    "new: 1W"
  )
  expect_match(grep("revdep +rev.bad.dep", out, value = TRUE), "rel .*dev ")

  expect_match(
    out[length(out) - 1L],
    "1 revdep with new issues \\(rev.uses.g\\).*1 install failure"
  )
  expect_equal(
    out[length(out)],
    paste("Results saved in:", normalizePath(design$output))
  )
})

test_that("reporter_basic_tty reports failed installs with their log", {
  skip_on_cran()

  design <- failing_checker()
  out <- log_lines(run(design, reporter = reporter_basic_tty()))

  expect_match(grep("dep.bad failed", out, value = TRUE), "install")
  expect_true(any(grepl("log: .*dep.bad.*\\.log", out)))
  expect_equal(
    out[length(out)],
    paste("Results saved in:", normalizePath(design$output))
  )
})

test_that("reporter_ansi_tty summarizes failed installs at the end", {
  skip_on_cran()

  design <- failing_checker()
  reporter <- reporter_ansi_tty()
  out <- capture.output(suppressMessages(run(design, reporter = reporter)))
  out <- trimws(unlist(strsplit(cli::ansi_strip(out), "[\r\n]+")))
  out <- out[!startsWith(out, "ETA") & nzchar(out)]

  expect_true(any(grepl(
    "dep.bad install: package installation had non-zero exit status",
    out,
    fixed = TRUE
  )))
  expect_true(any(grepl("log: ", out, fixed = TRUE)))
  expect_equal(
    utils::tail(out, 1L),
    paste("Results saved in:", normalizePath(design$output))
  )
  expect_all_true(reporter$buffer$final)
})

# unit tests of reporters internals --------------------------------------------

test_that("ansi reporter notices a change of the console width", {
  reporter <- reporter_ansi_tty(width = 80L)
  local_mocked_bindings(console_width = function() 80L, .package = "cli")
  expect_false(ansi_width_changed(reporter))
  local_mocked_bindings(console_width = function() 120L, .package = "cli")
  expect_true(ansi_width_changed(reporter))
})

test_that("log heartbeat lists running tasks and checks waiting for sibling", {
  skip_on_cran()

  plan <- plan_rev_dep_checks(
    file.path(sources_new, "pkg.ok.error"),
    repos = repo
  )
  design <- checker$new(plan, n = 2L, repos = repo, restore = FALSE)
  reporter <- reporter_log_tty()
  log_lines(report_start_setup(reporter, design))

  v <- igraph::V(design$graph)
  is_ok_check <- vlapply(v$task, function(task) {
    is_check(task) && package(task) == "rev.both.ok"
  })
  seeds <- vcapply(v$task, function(x) x$seed %||% "")
  dev <- which(is_ok_check & seeds == "dev")
  rel <- which(is_ok_check & seeds == "release")
  task_graph_package_status(design$graph, dev) <- STATUS$done
  task_graph_package_status(design$graph, rel) <- STATUS$`in progress`

  out <- log_lines(log_heartbeat(reporter, design))
  expect_length(out, 1L)
  expect_match(out, "1/[0-9]+ done")
  expect_match(out, "running: rev.both.ok \\(rel\\)")
  expect_match(out, "waiting for sibling: rev.both.ok \\(dev\\)")

  # the sibling finishing, and the row of the revdep reported, ends waiting
  task_graph_package_status(design$graph, rel) <- STATUS$done
  reporter$reported_meta_children <- c(v$name[[dev]], v$name[[rel]])
  out <- log_lines(log_heartbeat(reporter, design))
  expect_false(grepl("waiting for sibling", out))
})

test_that("check_issue_counts prefers results of a finished check", {
  levels <- c("", "NONE", "OK", "NOTE", "WARNING", "ERROR")
  # parsed while reading the output the error was missed
  parsed <- factor(c(a = "OK", b = "NOTE", c = "WARNING"), levels = levels)
  process <- list(
    get_checks = function() parsed,
    get_counts = function() c(errors = 1L, warnings = 1L, notes = 1L)
  )
  expect_equal(
    check_issue_counts(process),
    c(errors = 1L, warnings = 1L, notes = 1L)
  )

  # results not available (yet): checks parsed so far are used
  process$get_counts <- function() NULL
  expect_equal(
    check_issue_counts(process),
    c(errors = 0L, warnings = 1L, notes = 1L)
  )

  # processes which do not know their results
  process$get_counts <- NULL
  expect_equal(
    check_issue_counts(process),
    c(errors = 0L, warnings = 1L, notes = 1L)
  )
})

test_that("ansi status line of a finished check follows its results", {
  checks <- factor(c(a = "OK", b = "WARNING"), levels = check_levels)
  process <- fake_check_process(checks)
  # the error was not seen when the output was parsed while it was read
  process$get_counts <- function() c(errors = 1L, warnings = 1L, notes = 0L)
  line <- cli::ansi_strip(format_status_line_ansi(process, width = 200))
  expect_match(line, "\u2a2f") # error symbol
  # columns: ok, notes, warnings, errors
  expect_match(line, "\\s1\\s+0\\s+1\\s+1\\s")
})

options(pkgType = old)
