#' Check checker Runner Reporters
#'
#' Reporters are used to configure how output is communicated while running
#' a [`checker`]. They range from glossy command-line tools intended for
#' displaying progress in an interactive R session, to line-feed logs which
#' may be better suited for automated execution, such as in continuous
#' itegration.
#'
#' ## [`reporter_default()`]
#'
#' Automatically chooses an appropriate reporter based on the calling context:
#' the ANSI one for reverse dependency checks in terminals which support it,
#' the log one otherwise.
#'
#' ## [`reporter_ansi_tty()`]
#'
#' Highly dynamic output for fully capable terminals. Requires multi-line
#' dynamic output, which may not be available in editors that that present a
#' terminal as a web component.
#'
#' ## [`reporter_basic_tty()`]
#'
#' A line-feed reporter presenting output one line at a time, providing
#' a reporter with minimal assumptions about terminal capabilities.
#'
#' ## [`reporter_log_tty()`]
#'
#' A line-feed reporter which, like the basic one, only appends output, but
#' prints one aligned line per finished task, which makes it easier to read.
#' Reverse dependency checks are reported as a single row, once both the
#' development and release checks are done, with a verdict based on comparing
#' the issues of both runs. When nothing is printed for a while, a status line
#' with running tasks is added.
#'
#' @param checks_only whether basic tty reporter should report only check tasks.
#' @param heartbeat `numeric` number of seconds without any output after which
#'  the log tty reporter prints a status line with running tasks. Use `Inf` to
#'  turn it off.
#' @param checker checker object required to properly derive default reporter.
#' @param ... additional values which should be assigned to the reported
#'  environment.
#'
#' @family reporters
#' @name reporters
NULL

reporter <- function(type, ...) {
  type <- paste0("reporter_", type)
  reporter_options <- list(...)
  structure(
    list2env(reporter_options, parent = baseenv(), hash = TRUE),
    class = c(type, "reporter")
  )
}

#' @rdname reporters
#' @export
reporter_ansi_tty <- function(...) {
  reporter("ansi_tty", ...)
}

#' @rdname reporters
#' @export
reporter_ansi_tty2 <- function(...) {
  reporter("ansi_tty2", ...)
}

#' @rdname reporters
#' @export
reporter_basic_tty <- function(checks_only = FALSE, ...) {
  reporter("basic_tty", checks_only = checks_only, ...)
}

#' @rdname reporters
#' @export
reporter_log_tty <- function(heartbeat = 30, ...) {
  reporter("log_tty", heartbeat = heartbeat, ...)
}

#' @rdname reporters
#' @export
reporter_default <- function(checker = NULL) {
  is_revdep <-
    !is.null(checker) && "rev_dep_check_meta_task" %in% checker$tasks()

  if (cli::is_ansi_tty() && is_revdep) {
    reporter_ansi_tty()
  } else {
    reporter_log_tty()
  }
}

#' Reporter Internal Methods
#'
#' Each of the internal methods for reporters take a reporter, the check
#' checker object and a calling environment.
#'
#' @param reporter A object produced using [`reporters`]. Each reporter is a
#'   thin wrapper around an environment with a class name for dispatch. The
#'   reporter is mutable and captures any necessary state that needs to be
#'   tracked while reporting.
#' @param checker [`checker`] The check checker to report as it evaluates.
#' @param envir `environment` An environment to attach to, to leverage on-exit
#'   hooks.
#' @param sleep `numeric` An interval to pause between reporter steps.
#'
#' @name reporters-internal
#' @rdname reporters-internal
#' @keywords internal
NULL

#' @rdname reporters-internal
report_sleep <- function(reporter, checker, sleep) {
  UseMethod("report_sleep")
}

#' @rdname reporters-internal
#' @export
report_sleep.default <- function(reporter, checker, sleep = 1) {
  Sys.sleep(sleep)
}

#' @rdname reporters-internal
report_start_setup <- function(reporter, checker, ..., envir = parent.frame()) {
  UseMethod("report_start_setup")
}

#' @rdname reporters-internal
report_start_checks <- function(reporter, checker, ..., envir = parent.frame()) { # nolint
  UseMethod("report_start_checks")
}

#' @rdname reporters-internal
#' @export
report_start_checks.default <- function(reporter, checker, ..., envir = parent.frame()) { # nolint
  NULL
}

#' @rdname reporters-internal
report_status <- function(reporter, checker, envir = parent.frame()) {
  UseMethod("report_status")
}

#' @rdname reporters-internal
report_finalize <- function(reporter, checker) {
  UseMethod("report_finalize")
}

#' @rdname reporters-internal
report_task <- function(reporter, g, v) {
  UseMethod("report_task")
}

#' @rdname reporters-internal
report_step <- function(reporter, checker) {
  UseMethod("report_step")
}

# Description of a task which failed, shared by reporters.
#
# Returns a list with the `package`, a `type` of the task, a `reason` and the
# `location` (log of the installation or the output directory of the check)
# where more details can be found.
failed_task_summary <- function(node, output) {
  task <- node$task
  if (is.list(task) && !inherits(task, "task")) task <- task[[1]]
  process <- node$process
  if (is.list(process)) process <- process[[1]]

  if (is_install(task)) {
    reason <- "package installation had non-zero exit status"
    location <- process$log
    label <- "log"
  } else {
    reason <- "R CMD check could not be completed (non-zero exit status)"
    location <- path_check_output(output, node$name[[1]])
    label <- "output"
  }

  list(
    package = package(task),
    type = format_task_type(task),
    reason = reason,
    location = if (length(location) && !is.null(location)) {
      sprintf("%s: %s", label, location)
    }
  )
}

failed_task_summaries <- function(checker) {
  lapply(
    unname(checker$failed_tasks()),
    failed_task_summary,
    output = checker$output
  )
}

# Escape curly braces so a text can be safely passed to `cli` functions
cli_escape <- function(x) {
  gsub("\\}", "}}", gsub("\\{", "{{", x))
}

# Location where the results of the checker were stored, reported as the last
# line of reporters output
report_output_location <- function(checker) {
  sprintf(
    "Results saved in: %s",
    normalizePath(checker$output, mustWork = FALSE)
  )
}

# Message of a condition, or the value itself (as text) otherwise
conditionMessage_safe <- function(x) {
  if (inherits(x, "condition")) conditionMessage(x) else as.character(x)
}

# Numbers of errors, warnings and notes of a check process. Once the process
# finished they come from its results, as reported later. Before that (or
# when results are not available) from checks parsed so far.
check_issue_counts <- function(process) {
  final <- if (is.function(process$get_counts)) process$get_counts()
  if (!is.null(final)) return(final)

  parsed <- table(process$get_checks())
  c(
    errors = as.integer(parsed[["ERROR"]]),
    warnings = as.integer(parsed[["WARNING"]]),
    notes = as.integer(parsed[["NOTE"]])
  )
}
