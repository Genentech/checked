# Line-feed reporter with aligned columns. Output is only ever appended, so it
# works wherever `reporter_basic_tty()` does (RStudio, CI logs, pipes), but it
# prints one aligned line per finished task instead of a start and a finish
# line, and it reports a reverse dependency as a single row once both of its
# checks (development and release) are done, together with a verdict based on
# the issues of both runs, not their counts.

LOG_KIND_WIDTH <- 7L

#' @export
report_start_setup.reporter_log_tty <- function(
  reporter,
  checker,
  ...,
  envir = parent.frame()
) {
  # `run()` called with a path sets up the reporter before it runs the checker
  if (!is.null(reporter$time_start)) return(invisible())

  g <- checker$graph
  v <- igraph::V(g)
  tasks <- v$task
  is_actionable <- is_actionable_task(tasks)

  reporter$time_start <- Sys.time()
  reporter$time_out <- reporter$time_start
  reporter$n_tasks <- sum(is_actionable)
  reporter$reported <- character()
  reporter$verdicts <- character()
  reporter$check_failed <- character()
  reporter$reported_meta_children <- character()

  # packages installed more than once (e.g. development and release version
  # of the package under test) need their source in the label
  install_pkgs <- vcapply(tasks[is_install(tasks)], package)
  reporter$duplicated_pkgs <- unique(install_pkgs[duplicated(install_pkgs)])

  # checks whose result is reported with the reverse dependency they belong to
  is_revdep_meta <- vlapply(tasks, inherits, "rev_dep_check_meta_task")
  gated <- vlapply(seq_along(tasks), function(i) {
    if (!is_check(tasks[[i]])) return(FALSE)
    parents <- igraph::neighbors(g, i, "in")
    any(is_revdep_meta[as.integer(parents)])
  })
  names(gated) <- v$name
  reporter$gated <- gated

  labels <- c(
    vcapply(tasks[is_actionable], log_task_label, reporter = reporter),
    vcapply(tasks[is_revdep_meta], function(task) task$revdep)
  )
  reporter$label_width <- min(max(nchar(labels), 7L), 32L)

  type <- if (all(vlapply(tasks[is_actionable], is_install))) {
    "installs"
  } else {
    "checks"
  }
  cli::cli_verbatim(paste0(
    cli::style_bold(paste(utils::packageName(), type)),
    cli::col_grey(sprintf(
      "  %d tasks  (E errors, W warnings, N notes)",
      reporter$n_tasks
    ))
  ))
  cli::cli_verbatim("")
  cli::cli_verbatim(cli::col_grey(paste(
    sprintf("%8s", "time"),
    sprintf("%*s", 2L * nchar(reporter$n_tasks) + 1L, "done"),
    pad_ansi("task", LOG_KIND_WIDTH),
    pad_ansi("package", reporter$label_width),
    "result",
    sep = "  "
  )))
}

log_task_label <- function(task, reporter) {
  pkg <- package(task)
  seed <- task$seed
  if (is_check(task) && is.character(seed)) {
    sprintf("%s (%s)", pkg, if (identical(seed, "release")) "rel" else seed)
  } else if (is_install(task) && pkg %in% reporter$duplicated_pkgs) {
    src <- sub("^pkg_origin_", "", class(task$origin)[[1]])
    sprintf("%s (%s)", pkg, src)
  } else {
    pkg
  }
}

pad_ansi <- function(x, n) {
  paste0(x, strrep(" ", pmax(0L, n - cli::ansi_nchar(x))))
}

# symbols of the result, colors as in the theme of the other reporters
log_symbol <- function(level = c("ok", "note", "warning", "error")) {
  switch(
    match.arg(level),
    ok = cli::col_green(cli::symbol$tick),
    note = cli::col_blue("!"),
    warning = cli::col_magenta("?"),
    error = cli::col_yellow(cli::symbol$cross)
  )
}

log_color <- function(level) {
  switch(
    level,
    ok = cli::col_green,
    note = cli::col_blue,
    warning = cli::col_magenta,
    error = cli::col_yellow
  )
}

plural <- function(n, word) {
  paste(n, if (n == 1L) word else paste0(word, "S"))
}

# "1 ERROR, 2 NOTES" for counts named errors, warnings, notes, or "1E 2N" when
# `compact`
log_format_counts <- function(counts, compact = FALSE) {
  counts <- counts[c("errors", "warnings", "notes")]
  words <- c(errors = "ERROR", warnings = "WARNING", notes = "NOTE")
  parts <- vcapply(names(counts)[counts > 0L], function(i) {
    if (compact) {
      paste0(counts[[i]], substr(words[[i]], 1L, 1L))
    } else {
      plural(counts[[i]], words[[i]])
    }
  })
  paste(parts, collapse = if (compact) " " else ", ")
}

log_level <- function(counts) {
  if (counts[["errors"]] > 0L) {
    "error"
  } else if (counts[["warnings"]] > 0L) {
    "warning"
  } else if (counts[["notes"]] > 0L) {
    "note"
  } else {
    "ok"
  }
}

# colored "symbol text" for counts of a check
log_format_result <- function(counts, compact = FALSE) {
  level <- log_level(counts)
  text <- if (level == "ok") "OK" else log_format_counts(counts, compact)
  paste(log_symbol(level), log_color(level)(text))
}

# counts of issues reported by the check stored under `name`, or `NULL` if its
# results could not be read
log_check_counts <- function(output, name) {
  path <- file.path(path_check_output(output, name), "result.json")
  check <- tryCatch(rcmdcheck_from_json(path), error = function(e) NULL)
  if (is.null(check)) return(NULL)
  vapply(
    c(errors = "errors", warnings = "warnings", notes = "notes"),
    function(i) length(unlist(check[[i]])),
    integer(1L)
  )
}

log_process <- function(g, i) {
  procs <- igraph::V(g)$process
  if (is.null(procs)) NULL else procs[[i]]
}

log_process_failed <- function(p) {
  !is.null(p) && isTRUE(p$get_r_exit_status() != 0)
}

log_line <- function(reporter, checker, kind, label, status) {
  v <- igraph::V(checker$graph)
  is_actionable <- is_actionable_task(v$task)
  n_done <- sum(v$status[is_actionable] >= STATUS$done)
  width <- nchar(reporter$n_tasks)

  line <- paste(
    cli::col_grey(sprintf(
      "%8s  %*d/%d",
      format_time(Sys.time() - reporter$time_start),
      width,
      n_done,
      reporter$n_tasks
    )),
    cli::col_grey(pad_ansi(kind, LOG_KIND_WIDTH)),
    pad_ansi(label, reporter$label_width),
    status,
    sep = "  "
  )
  cli::cli_verbatim(line)
  reporter$time_out <- Sys.time()
}

# number of characters before the column with result
log_label_indent <- function(reporter) {
  8L + 2L + (2L * nchar(reporter$n_tasks) + 1L) + 2L + LOG_KIND_WIDTH + 2L
}

log_duration <- function(p) {
  dur <- if (!is.null(p) && !is.null(p$get_duration)) p$get_duration()
  if (is.null(dur)) "" else cli::col_grey(format_time(dur))
}

log_report_install <- function(reporter, checker, i) {
  g <- checker$graph
  task <- igraph::V(g)$task[[i]]
  p <- log_process(g, i)
  # nothing was installed (base packages, already installed): not worth a line
  if (is.null(p)) return(invisible())

  label <- log_task_label(task, reporter)
  if (log_process_failed(p)) {
    log_line(
      reporter, checker, "install", label,
      paste(log_symbol("error"), log_color("error")("FAILED"))
    )
    summary <- failed_task_summary(igraph::V(g)[[i]], checker$output)
    if (!is.null(summary$location)) {
      cli::cli_verbatim(cli::col_grey(paste0(
        strrep(" ", log_label_indent(reporter)),
        summary$location
      )))
    }
  } else {
    log_line(
      reporter, checker, "install", label,
      paste(log_symbol("ok"), log_duration(p))
    )
  }
}

# a check which is not a part of reverse dependency check is reported as is
log_report_check <- function(reporter, checker, i) {
  g <- checker$graph
  task <- igraph::V(g)$task[[i]]
  p <- log_process(g, i)
  label <- log_task_label(task, reporter)

  if (log_process_failed(p)) {
    status <- paste(
      log_symbol("error"),
      log_color("error")("FAILED"),
      cli::col_grey("R CMD check could not be completed")
    )
    reporter$check_failed <- c(reporter$check_failed, label)
  } else {
    counts <- log_check_counts(checker$output, igraph::V(g)$name[[i]])
    status <- if (is.null(counts)) {
      paste(log_symbol("error"), log_color("error")("no results"))
    } else {
      paste(log_format_result(counts), log_duration(p))
    }
  }
  log_line(reporter, checker, "check", label, status)
}

# side of a reverse dependency check, development or release
log_revdep_side <- function(reporter, checker, i, name) {
  p <- log_process(checker$graph, i)
  failed <- log_process_failed(p)
  counts <- if (!failed) {
    log_check_counts(checker$output, igraph::V(checker$graph)$name[[i]])
  }
  text <- if (failed || is.null(counts)) {
    paste(log_symbol("error"), log_color("error")("failed"))
  } else {
    log_format_result(counts, compact = TRUE)
  }
  list(
    text = paste(cli::col_grey(name), text),
    failed = failed || is.null(counts),
    counts = counts
  )
}

# Verdict of a reverse dependency based on issues of both runs: an issue
# in development which is not in release is new, one with the same header but
# different content is potential. Counts of issues are not enough, the same
# number of issues can be a different set of them.
log_revdep_verdict <- function(checker, dev, release, sides) {
  if (sides$dev$failed || sides$release$failed) {
    return(list(
      type = "failed",
      text = log_color("error")("check not completed")
    ))
  }

  res <- tryCatch(
    results_revdep_check(
      dev = igraph::V(checker$graph)$name[[dev]],
      release = igraph::V(checker$graph)$name[[release]],
      output = checker$output
    ),
    error = function(e) NULL
  )
  if (is.null(res)) {
    return(list(type = "failed", text = log_color("error")("no comparison")))
  }

  count_types <- function(f) {
    vapply(
      c(errors = "errors", warnings = "warnings", notes = "notes"),
      function(i) f(res[[i]]),
      integer(1L)
    )
  }
  new <- count_types(function(x) length(x$issues))
  potential <- count_types(function(x) length(x$potential_issues$new))

  parts <- c(
    if (sum(new) > 0L) {
      cli::style_bold(log_color("error")(
        paste("new:", log_format_counts(new, compact = TRUE))
      ))
    },
    if (sum(potential) > 0L) {
      log_color("warning")(paste(
        "potential:",
        log_format_counts(potential, compact = TRUE)
      ))
    }
  )

  if (length(parts) == 0L) {
    existing <- !is.null(sides$dev$counts) && sum(sides$dev$counts) > 0L
    list(
      type = "none",
      text = paste0(
        log_color("ok")("no new issues"),
        if (existing) cli::col_grey(" (pre-existing)")
      )
    )
  } else {
    list(
      type = if (sum(new) > 0L) "new" else "potential",
      text = paste(parts, collapse = "  ")
    )
  }
}

log_report_revdep <- function(reporter, checker, i) {
  g <- checker$graph
  task <- igraph::V(g)$task[[i]]
  checks <- as.integer(igraph::neighbors(g, i, "out"))
  seeds <- vcapply(checks, function(j) igraph::V(g)$task[[j]]$seed)
  dev <- checks[order(seeds)][[1L]]
  release <- checks[order(seeds)][[2L]]

  sides <- list(
    release = log_revdep_side(reporter, checker, release, "rel"),
    dev = log_revdep_side(reporter, checker, dev, "dev")
  )
  verdict <- log_revdep_verdict(checker, dev, release, sides)
  reporter$verdicts[[task$revdep]] <- verdict$type

  cell_width <- 14L
  log_line(
    reporter, checker, "revdep", cli::style_bold(task$revdep),
    paste(
      pad_ansi(sides$release$text, cell_width),
      pad_ansi(sides$dev$text, cell_width),
      verdict$text,
      sep = "  "
    )
  )
}

log_heartbeat <- function(reporter, checker) {
  g <- checker$graph
  v <- igraph::V(g)
  tasks <- v$task
  is_actionable <- is_actionable_task(tasks)
  is_done <- v$status >= STATUS$done
  labels <- function(idx, cap = 2L) {
    out <- vcapply(idx, function(i) log_task_label(tasks[[i]], reporter))
    if (length(out) > cap) {
      out <- c(out[seq_len(cap)], sprintf("+%d", length(out) - cap))
    }
    paste(out, collapse = ", ")
  }

  running <- which(is_actionable & !is_done & v$status > STATUS$ready)
  waiting <- which(
    is_actionable & is_done & reporter$gated[v$name] &
      !(v$name %in% reporter$reported_meta_children)
  )

  msg <- sprintf(
    "  \u22ef %s   %d/%d done",
    format_time(Sys.time() - reporter$time_start),
    sum(is_actionable & is_done),
    reporter$n_tasks
  )
  if (length(running) > 0L) {
    msg <- paste0(msg, " | running: ", labels(running))
  }
  if (length(waiting) > 0L) {
    msg <- paste0(msg, " | waiting for sibling: ", labels(waiting))
  }
  cli::cli_verbatim(cli::col_grey(msg))
  reporter$time_out <- Sys.time()
}

#' @export
report_status.reporter_log_tty <- function(reporter, checker, envir) {
  g <- checker$graph
  v <- igraph::V(g)
  tasks <- v$task
  is_done <- v$status >= STATUS$done
  is_actionable <- is_actionable_task(tasks)

  # installs and checks which finished since last time
  newly <- which(is_actionable & is_done & !(v$name %in% reporter$reported))
  for (i in newly) {
    reporter$reported <- c(reporter$reported, v$name[[i]])
    if (is_install(tasks[[i]])) {
      log_report_install(reporter, checker, i)
    } else if (!reporter$gated[[v$name[[i]]]]) {
      log_report_check(reporter, checker, i)
    }
  }

  # reverse dependencies once both of their checks are done
  is_revdep_meta <- vlapply(tasks, inherits, "rev_dep_check_meta_task")
  meta_done <- which(
    is_revdep_meta & is_done & !(v$name %in% reporter$reported)
  )
  for (i in meta_done) {
    reporter$reported <- c(reporter$reported, v$name[[i]])
    log_report_revdep(reporter, checker, i)
  }

  # which checks were already reported along their reverse dependency
  reporter$reported_meta_children <- unique(c(
    reporter$reported_meta_children,
    v$name[as.integer(unlist(lapply(
      v$name[meta_done],
      function(n) igraph::neighbors(g, n, "out")
    )))]
  ))

  heartbeat <- reporter$heartbeat
  if (
    is.numeric(heartbeat) && is.finite(heartbeat) &&
      difftime(Sys.time(), reporter$time_out, units = "secs") >= heartbeat
  ) {
    log_heartbeat(reporter, checker)
  }
  invisible()
}

log_plural <- function(n, word) {
  sprintf("%d %s", n, if (n == 1L) word else paste0(word, "s"))
}

log_names <- function(x, cap = 3L) {
  paste0(
    " (",
    paste(c(utils::head(x, cap), if (length(x) > cap) "..."), collapse = ", "),
    ")"
  )
}

#' @export
report_finalize.reporter_log_tty <- function(reporter, checker) {
  report_status(reporter, checker)

  v <- igraph::V(checker$graph)
  is_actionable <- is_actionable_task(v$task)
  n_done <- sum(v$status[is_actionable] >= STATUS$done)
  elapsed <- format_time(Sys.time() - reporter$time_start)

  verdicts <- reporter$verdicts
  pieces <- c(
    if (any(verdicts == "new")) {
      log_color("error")(paste0(
        log_plural(sum(verdicts == "new"), "revdep"), " with new issues",
        log_names(names(verdicts)[verdicts == "new"])
      ))
    },
    if (any(verdicts == "potential")) {
      log_color("warning")(paste0(
        log_plural(sum(verdicts == "potential"), "revdep"),
        " with potential issues",
        log_names(names(verdicts)[verdicts == "potential"])
      ))
    },
    if (any(verdicts == "none")) {
      sprintf("%d with no new issues", sum(verdicts == "none"))
    },
    if (any(verdicts == "failed")) {
      log_color("error")(paste0(
        log_plural(sum(verdicts == "failed"), "revdep"), " not completed",
        log_names(names(verdicts)[verdicts == "failed"])
      ))
    },
    if (length(reporter$check_failed) > 0L) {
      log_color("error")(paste0(
        log_plural(length(reporter$check_failed), "check"), " not completed",
        log_names(reporter$check_failed)
      ))
    },
    {
      failed_installs <- Filter(
        function(x) is_install(x$task[[1]]),
        unname(checker$failed_tasks())
      )
      if (length(failed_installs) > 0L) {
        log_color("error")(
          log_plural(length(failed_installs), "install failure")
        )
      }
    }
  )

  cli::cli_verbatim("")
  if (n_done < reporter$n_tasks) {
    cli::cli_verbatim(log_color("error")(sprintf(
      "Interrupted after %s: %d of %d tasks done",
      elapsed, n_done, reporter$n_tasks
    )))
  } else {
    cli::cli_verbatim(paste0(
      "Finished in ", elapsed,
      if (length(pieces) > 0L) paste0(": ", paste(pieces, collapse = ", "))
    ))
  }
  cli::cli_verbatim(report_output_location(checker))
}

#' @export
report_sleep.reporter_log_tty <- function(
  reporter,
  checker,
  sleep = options::opt("tty_tick_interval")
) {
  Sys.sleep(sleep)
}

#' @export
report_step.reporter_log_tty <- function(reporter, checker) {
  checker$start_next_task() >= 0
}
