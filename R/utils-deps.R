#' Convert a value to a set of dependency types
#'
#' Implements conventions established by both [`tools::package_dependencies()`]
#' and [`pkgdepends::as_pkg_dependencies()`], following
#' [`pkgdepends::as_pkg_dependencies()`] return type structure of a list
#' including `$direct` and `$indirect` dependency types. Reimplemented to
#' avoid dependence on `pkgdepends` compilation requirements.
#'
#' @param x A `logical` scalar, `character` string of `"all"`, `"most"`,
#'   `"hard"` or `"soft"`, `NA` or a vector of dependency types.
#'
#' @note locally defined and bespoke dispatch system to avoid registering
#'   methods when loaded in combination with `pkgdepends`
#'
#' @keywords internal
as_pkg_dependencies <- function(x) {
  into_deptype_vec <- function(x) {
    if (length(x) == 1L && is.na(x)) {
      x <- "hard"
    } else if (identical(x, TRUE)) {
      x <- "most"
    } else if (identical(x, FALSE) || identical(x, "self")) {
      x <- character(0L)
    }

    if ((is.character(x) || is.factor(x)) && length(x) > 0) {
      x <- as.character(x)
      # Keywords are only meaningful on their own, whereas anything else is
      # treated as a vector of dependency types.
      x <- if (length(x) == 1L) {
        switch(x,
          "all" = DEP,
          "most" = DEP[c("Depends", "Imports", "LinkingTo", "Suggests")],
          "hard" = DEP[c("Depends", "Imports", "LinkingTo")],
          "soft" = DEP[c("Suggests", "Enhances")],
          DEP[x]
        )
      } else {
        DEP[x]
      }
    }

    stopifnot(all(x %in% DEP))

    x
  }

  into_deptype_list <- function(direct = "all", indirect = "hard") {
    list(
      direct = into_deptype_vec(direct),
      indirect = into_deptype_vec(indirect)
    )
  }

  if (!is.list(x)) x <- list(x)
  do.call(into_deptype_list, x)
}

#' Build Package Dependencies Table
#'
#' Inspired by `tools::package_dependencies`, but with the added benefit
#' of recording the dependency type and relationships throughout the
#' dependency tree.
#'
#' @inheritParams tools::package_dependencies
#' @param dependencies A `logical` scalar, `character` string of
#'   `"all"`, `"most"`, `"hard"` or `"soft"`, `NA` or a vector of dependency
#'   types compatible with [`as_pkg_dependencies()`] function.
#'
#' @keywords internal
pkg_dependencies <- function(
  packages,
  dependencies = TRUE,
  db = available_packages(),
  verbose = FALSE
) {
  dependencies <- as_pkg_dependencies(dependencies)

  na_version <- package_version(NA_character_, strict = FALSE)
  proto_df <- data.frame(
    package = character(0L),
    type = character(0L),
    name = character(0L),
    op = character(0L),
    version = na_version[c()]
  )

  # The same package listed twice would be expanded twice
  packages <- unique(packages)

  depth <- 0L
  processed <- character(0L)
  out <- list(proto_df)
  while (length(packages) > 0L) {
    depth <- depth + 1L
    deptypes <- if (depth == 1L) dependencies$direct else dependencies$indirect
    # db does not need to have all the dependencies types.
    deptypes <- intersect(colnames(db), deptypes)
    depstrs <- safe_db_subset(db, packages, deptypes, drop = FALSE)

    # Every (package, dependency type) pair, with packages varying fastest.
    # Dependency strings are parsed once per unique string and the level is
    # assembled into a single data.frame, instead of one data.frame per pair.
    pairs_package <- rep(packages, times = length(deptypes))
    pairs_type <- rep(deptypes, each = length(packages))
    parsed <- lapply(as.vector(depstrs), parse_dependency_string)
    n_deps <- viapply(parsed, function(p) length(p$name))

    # Packages are marked as processed only if at least a single dependency
    # type was inspected
    new_processed <- pairs_package

    if (sum(n_deps) > 0L) {
      level <- proto_df[seq_len(sum(n_deps)), , drop = FALSE]
      level$package <- rep(pairs_package, n_deps)
      level$type <- DEP[rep(pairs_type, n_deps)]
      level$name <- unlist(lapply(parsed, `[[`, "name"), use.names = FALSE)
      level$op <- unlist(lapply(parsed, `[[`, "op"), use.names = FALSE)
      level$version <- unlist(
        lapply(parsed, `[[`, "version"),
        recursive = FALSE,
        use.names = FALSE
      )
      rownames(level) <- NULL
      level <- drop_redundant_dependencies(level)
      out[[length(out) + 1L]] <- level
      new_deps <- level$name
    } else {
      new_deps <- character(0L)
    }

    processed <- c(processed, new_processed)
    packages <- setdiff(new_deps, c(processed, base_pkgs()))
  }

  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

#' Drop redundant dependency declarations
#'
#' A package can declare the same dependency under more than one type, which
#' is common (e.g. `Imports` and `LinkingTo` for 'Rcpp' like packages, in
#' around 14% of CRAN packages) and legitimate. Each of these declarations
#' would become a separate (parallel) edge of the task graph pointing to the
#' same package, hence a single one is kept: the strongest one, as strong
#' dependencies are the ones which block installation of a package, while any
#' of them blocks the check. Order of the remaining rows is preserved.
#'
#' @param x `data.frame` as built by [`pkg_dependencies()`].
#' @return `x` without redundant rows.
#'
#' @keywords internal
drop_redundant_dependencies <- function(x) {
  key <- paste(x$package, x$name, sep = "\r")
  if (!anyDuplicated(key)) {
    return(x)
  }

  strength <- match(
    as.character(x$type),
    c("Depends", "Imports", "LinkingTo", "Suggests", "Enhances")
  )
  by_strength <- order(strength)
  redundant <- logical(length(key))
  redundant[by_strength] <- duplicated(key[by_strength])
  x <- x[!redundant, , drop = FALSE]
  rownames(x) <- NULL
  x
}

# Parsed dependency strings are a pure function of the string and a lot of
# packages share them, so they are parsed only once.
dependency_string_cache <- new.env(parent = emptyenv())

parse_dependency_string <- function(depstr) {
  if (is.na(depstr)) {
    return(list(
      name = character(0L),
      op = character(0L),
      version = list()
    ))
  }

  cached <- dependency_string_cache[[depstr]]
  if (!is.null(cached)) {
    return(cached)
  }

  na_version <- package_version(NA_character_, strict = FALSE)
  deps <- .tools$.split_dependencies(depstr)
  name <- vcapply(deps, `[[`, "name")

  # TODO: Although CRAN does not seem to officially support < and <=
  # TODO: requirements for hard dependencies, as of 01.07.2025
  # TODO: there is a singe package MatrixModels which specifies it.
  # TODO: For now we decided to skip such requirements to assess
  # TODO: the severity of this.
  # Additionally, the current logic behind revdep check is to always
  # use the latest available version in the repo, as this is the only
  # way to reasonable assess satisfiability. Therefore constraints are
  # ignored for now letting R CMD check and deps installation
  # speak for itself. Subject for possible discussions in the future.
  keep <- !duplicated(name)
  deps <- deps[keep]

  parsed <- list(
    name = name[keep],
    op = vcapply(deps, function(i) i$op %||% NA_character_),
    version = lapply(deps, function(i) i$version %||% na_version)
  )
  dependency_string_cache[[depstr]] <- parsed
  parsed
}

safe_db_subset <- function(db, r, c, drop = FALSE) {
  if (is.character(r) && !all(r %in% rownames(db))) {
    missing <- r[!r %in% rownames(db)]
    missing <- matrix(
      NA,
      nrow = length(missing),
      ncol = NCOL(db),
      dimnames = list(
        missing,
        colnames(db)
      )
    )
    db <- rbind(db, missing)
  }

  c <- intersect(colnames(db), c)
  db[r, c, drop = drop]
}
