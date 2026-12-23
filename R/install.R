#' @importFrom utils packageName install.packages
#' @importFrom R6 R6Class
#' @importFrom callr r_process r_process_options
install_process <- R6::R6Class(
  "install_process",
  inherit = callr::r_process,
  public = list(
    log = NULL,
    initialize = function(
      pkgs,
      ...,
      lib = .libPaths()[[1]],
      libpaths = .libPaths(),
      log = NULL,
      env = options::opt("install_envvars")
    ) {
      if (!dir.exists(lib)) dir.create(lib, recursive = TRUE)
      private$package <- pkgs
      self$log <- log
      env <- isolate_libs_env(env)
      cmdargs <- options::opt("install_cmdargs")
      hooks <- if (any(c("--vanilla", "--no-init-file") %in% cmdargs)) {
        callr::r_process_options()$load_hook
      } else {
        ""
      }
      private$callr_r_bg(
        function(..., opts_to_inherit, libpaths, hooks) {
          eval(parse(text = hooks))
          do.call(options, opts_to_inherit)
          # If --vanilla set, libapths option is skipped, therefore
          # we make sure it is always set properly
          .libPaths(libpaths)
          # `utils::install.packages()` runs `R CMD INSTALL`, which is a new
          # R process, and it starts as any R does: reading Renviron and profile
          # files, which can name libraries (`R_LIBS_USER`, `R_LIBS`,
          # `.libPaths()`) which the task is not allowed to use, or replace the
          # ones it was given. Which files are read is up to the environment this
          # process inherited, e.g. user's `~/.Renviron`, or the site files
          # of an outer `callr` process (`R_ENVIRON`, `R_PROFILE`), as when
          # run within `R CMD check` started by `rcmdcheck`. Hence the user
          # level files are empty and the site level ones are the default ones.
          empty_startup_file <- tempfile("checked-empty-startup")
          file.create(empty_startup_file)
          Sys.setenv(R_ENVIRON_USER = empty_startup_file)
          Sys.unsetenv(c("R_ENVIRON", "R_PROFILE"))

          # Record what the installation can see, in the log of the installation.
          # Which libraries a package is installed with decides, e.g., which
          # version of a dependency it is loaded and built against, so it has to
          # be possible to check it afterwards. What is logged is what this
          # process was given and, as it is not necessarily the same, what each R
          # process which `R CMD INSTALL` starts (it starts a few) really had:
          # they run a startup profile, which writes their library paths to a
          # file, which is added to the log at the end.
          record_file <- tempfile("checked-libs-record")
          record_hook <- tempfile("checked-libs-hook")
          writeLines(
            c(
              "local({",
              "  f <- Sys.getenv('CHECKED_LIBS_RECORD')",
              "  if (nzchar(f)) cat(",
              "    sprintf(",
              "      '%s | %s\\n',",
              "      paste(utils::head(commandArgs()[-1L], 3L), collapse = ' '),",
              "      paste(.libPaths(), collapse = '|')",
              "    ),",
              "    file = f, append = TRUE",
              "  )",
              "})"
            ),
            record_hook
          )
          Sys.setenv(R_PROFILE_USER = record_hook, CHECKED_LIBS_RECORD = record_file)
          local({
            record <- function(what, value) {
              cat(
                sprintf("[checked] %s: %s\n", what, paste(value, collapse = "|"))
              )
            }
            args <- list(...)
            libp <- .libPaths()
            libp <- libp[!libp %in% .Library]
            record("installing", args[[1L]])
            record("install library", args$lib)
            record("library paths of the install process", .libPaths())
            record("R_LIBS of R CMD INSTALL", libp)
          })
          on.exit(
            if (file.exists(record_file)) {
              cat(
                "[checked] R processes started by R CMD INSTALL",
                "(arguments | library paths at their start):\n"
              )
              cat(paste0("[checked]   ", readLines(record_file, warn = FALSE)), sep = "\n")
            },
            add = TRUE
          )
          invisible(capture.output(withCallingHandlers(
            utils::install.packages(..., quiet = FALSE, verbose = TRUE),
            warning = function(w) {
              print(w$message)
            }
          ), split = TRUE))
        },
        args = list(
          private$package,
          ...,
          lib = lib,
          opts_to_inherit = do.call(
            options, options::opt("install_opts_to_inherit")
          ),
          libpaths = libpaths,
          hooks = hooks
        ),
        libpath = libpaths,
        stdout = self$log,
        stderr = "2>&1",
        system_profile = options::opt("install_system_profile"),
        user_profile = options::opt("install_user_profile"),
        cmdargs = cmdargs,
        env = env
      )
    },
    get_duration = function() {
      if (!self$is_alive() && is.null(private$time_finish)) {
        private$time_finish <- Sys.time()
      }
      (private$time_finish %||% Sys.time()) - self$get_start_time()
    },
    set_finisher = function(callback) {
      private$finish_callback <- callback
      if (!self$is_alive()) callback(self)
    },
    finish = function() {
      private$time_finish <- Sys.time()
      private$free_file_descriptors()
      if (is.function(f <- private$finish_callback)) f(self)
    },
    get_r_exit_status = function() {
      res <- self$get_results_safe()
      if (inherits(res, "callr_error")) {
        1L
      } else if (any(is_install_failure_warning(res))) {
        1L
      } else {
        0L
      }

    },
    get_results_safe = function() {
      tryCatch(
        gsub("\\n", "\n", self$get_result(), fixed = TRUE),
        error = function(e) {
          e
        },
        warning = function(w) {
          w
        }
      )
    }
  ),
  private = list(
    options = NULL,
    package = NULL,
    finish_callback = NULL,
    time_finish = NULL,
    callr_r_bg = function(...) {
      # default formal argument values
      options <- formals(callr::r_bg)
      options <- options[vlapply(options, function(x) !identical(x, bquote()))]
      options <- lapply(options, eval, envir = asNamespace("callr"))

      # ellipsis arguments
      dots <- match.call(callr::r_bg, expand.dots = TRUE)[-1]
      dots <- lapply(dots, eval, envir = parent.frame())
      options[names(dots)] <- dots

      # other things set internally in callr::r_bg
      options$extra <- list()
      options$load_hook <- .callr$default_load_hook()

      private$options <- options
      super$initialize(options = options)
    },
    free_file_descriptors = function() {
      if (self$has_output_connection()) close(self$get_output_connection())
      if (self$has_error_connection())  close(self$get_error_connection())
      if (self$has_poll_connection())   close(self$get_poll_connection())
      if (self$has_input_connection())   close(self$get_input_connection())
    }
  )
)

is_install_failure_warning <- function(w) {
  patterns <- c(
    "download of package .* failed",
    "(dependenc|package).*(is|are) not available",
    "installation of package.*had non-zero exit status",
    "installation of one or more packages failed",
    "cannot open compressed file",
    "(C|c)ouldn't connect to server",
    "Timeout.*was reached"
  )

  re <- paste0("(", paste0(patterns, collapse = "|"), ")")
  grepl(re, w)
}

#' Isolate library search path of a subprocess
#'
#' R builds the library search path from, among others, `R_LIBS`,
#' `R_LIBS_USER` and `R_LIBS_SITE` environment variables. `callr` only takes
#' care of `R_LIBS` (through `libpath`), so any site or user library of the
#' parent process would leak into the subprocess and, through
#' `utils::install.packages()`, into the spawned `R CMD INSTALL`. Isolation
#' requires that a task can see only the libraries it was explicitly given
#' (and the ones under `R_HOME`, which are always used by R).
#'
#' Setting these variables to an empty value is not enough as R treats them as
#' unset and falls back to the defaults, hence they are pointed to a directory
#' that never exists, which R silently drops from the library paths.
#'
#' @param env named `character` vector of environment variables.
#' @return `env` with `R_LIBS_USER` and `R_LIBS_SITE` set to a non-existing
#'   directory.
#'
#' @keywords internal
isolate_libs_env <- function(env = NULL) {
  void <- file.path(tempdir(), "checked-no-library")
  env <- c(env, c("R_LIBS_USER" = void, "R_LIBS_SITE" = void))
  env[!duplicated(names(env), fromLast = TRUE)]
}
