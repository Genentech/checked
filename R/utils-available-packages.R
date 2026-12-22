#' Available Packages
#'
#' Functionally Equivalent to [`utils::available.packages()`], assuming
#' `utils`'s cache doesn't expire in the middle of a top-level call evaluation.
#' Modifications were made so that the results for queries with unique
#' arguments are only called once for each top-level expression.
#'
#' Though [`utils::available.packages()`] will cache the `PACKAGES` index,
#' it must still be parsed with each call. Since this can happen hundreds of
#' times when building a `R CMD check` plan, this can cause a signficiant
#' bottleneck to the responsiveness of this package.
#'
#'     system.time({ for (i in 1:10) available.packages() })
#'     #>    user  system elapsed
#'     #>   3.453   0.196   3.655
#'
#'     system.time({ for (i in 1:10) available_packages() })
#'     #>    user  system elapsed
#'     #>   0.325   0.002   0.328
#'
#' @note This _could_ be removed by propagating the `available.packages()`
#'   database matrix through all the calls that need to use it, though this
#'   would be a sizable refactor.
#'
#' @keywords internal
available_packages <- local({
  callback_name <- paste0(packageName(), "-top-level-ap")
  callback_index <- 0L

  increment_index <- function(...) {
    callback_index <<- callback_index + 1L
    FALSE
  }

  maybe_add_callback <- function() {
    if (!callback_name %in% getTaskCallbackNames()) {
      addTaskCallback(name = callback_name, increment_index)
    }
  }

  memoise::memoise(
    hash = function(x) rlang::hash(list(x, callback_index)),
    function(...) {
      maybe_add_callback()
      utils::available.packages(...)
    }
  )
})

#' Row of a package in the available packages database
#'
#' Looking a package up in the database with `%in%` or by row name builds
#' a hash table of all ~20k package names on every call, which adds up as
#' it is done for every package of every task graph. The lookup table is built
#' once for each distinct database and the first row of a package wins, as
#' with matching by row names.
#'
#' @param db database as returned by [`available_packages()`].
#' @param package name(s) of the package(s).
#' @return `integer` row number(s), `NA` for packages not in `db`.
#'
#' @keywords internal
available_packages_row <- local({
  last_db <- NULL
  last_address <- NULL
  lookup <- NULL

  function(db, package) {
    # `last_db` is kept alive, hence its address cannot be reused by another
    # object and comparing addresses is a safe (and cheap) identity check,
    # whereas `identical()` has to compare the content of every string.
    if (is.null(lookup) || !identical(rlang::obj_address(db), last_address)) {
      pkgs <- db[, "Package"]
      rev_idx <- rev(seq_along(pkgs))
      lookup <<- list2env(
        structure(as.list(rev_idx), names = pkgs[rev_idx]),
        hash = TRUE,
        parent = emptyenv()
      )
      last_db <<- db
      last_address <<- rlang::obj_address(db)
    }
    rows <- mget(package, envir = lookup, ifnotfound = NA_integer_)
    unlist(rows, use.names = FALSE)
  }
})
