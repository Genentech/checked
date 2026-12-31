#' Package specification
#'
#' Create package specification list which consists of all the details required
#' to identify and acquire source of the package.
#'
#' @param package name of the package.
#' @param repos repository where package with given name should identified.
#' @param path path to the source of the package (either bundled or not). URLs
#' are acceptable.
#' @param remote remote specification string, as written in the `Remotes` field
#'   of a DESCRIPTION file (e.g. `"r-lib/cli@v3.6.0"`, `"gitlab::owner/repo"`,
#'   `"git::https://host/repo.git@ref"`, `"url::https://host/pkg.tar.gz"`,
#'   `"local::/path/to/pkg"`, `"pkg=owner/repo"`), used to identify and acquire
#'   non-standard packages.
#' @param .class Additional subclasses.
#' @param ... parameters passed to downstream constructors.
#'
#' @family specs
#' @export
pkg_origin <- function(package, ..., .class = c()) {
  structure(list(package = package, ...), class = c(.class, "pkg_origin"))
}

#' @export
format.pkg_origin_source <- function(x, ...) {
  if (is.null(x$source)) {
    character(0L)
  } else if (is.null(names(x$source))) {
    format(x$source, ...)
  } else {
    names(x$source)
  }
}

#' @export
format.pkg_origin_local <- function(x, ...) {
  simple_paths <- format_simplify_path(x$source)
  names(x$source) <- simple_paths
  x$source
}

#' @export
format.pkg_origin_base <- function(x, ...) {
  character(0L)
}

#' @export
format.pkg_origin <- function(x, ...) {
  format(x$source, ...)
}

#' @export
format.pkg_origin_remote <- function(x, ...) {
  as.character(x$remote)
}

#' @export
#' @rdname pkg_origin
pkg_origin_repo <- function(package, repos, ...) {
  ap <- available_packages(repos = repos)
  ap_pkg <- ap[available_packages_row(ap, package), ]

  version <- package_version(ap_pkg["Version"])
  repo <- strip_src_contrib(ap_pkg["Repository"], repos = repos)

  pkg_origin(
    package = package,
    version = version,
    source = repo,
    repos = repo,
    ...,
    .class = "pkg_origin_repo"
  )
}


try_pkg_origin_repo <- function(package, repos, ...) {
  if (package %in% base_pkgs()) {
    pkg_origin_base(package, ...)
  } else if (!is.na(available_packages_row(
    available_packages(repos = repos), package
  ))) {
    pkg_origin_repo(package = package, repos = repos, ...)
  } else {
    pkg_origin_unknown(package = package, ...)
  }
}


#' @export
#' @rdname pkg_origin
pkg_origin_base <- function(package, ...) {
  pkg_origin(
    package = package,
    .class = "pkg_origin_base"
  )
}


#' @export
#' @rdname pkg_origin
pkg_origin_unknown <- function(package, ...) {
  pkg_origin(
    package = package,
    .class = "pkg_origin_unknown"
  )
}

#' @export
#' @rdname pkg_origin
pkg_origin_local <- function(path = NULL, ...) {
  package <- get_package_name(path)
  version <- package_version(get_package_version(path))
  source <- filepath(normalizePath(path))

  pkg_origin(
    package = package,
    version = version,
    source = source,
    ...,
    .class = "pkg_origin_local"
  )
}

#' @export
#' @rdname pkg_origin
pkg_origin_remote <- function(remote = NULL, ...) {
  source <- get_remote_package_source(remote)
  package <- get_package_name(source)
  version <- package_version(get_package_version(source))

  pkg_origin(
    package = package,
    version = version,
    remote = remote,
    source = source,
    ...,
    .class = c("pkg_origin_remote", "pkg_origin_local")
  )
}

sanitize_pkg_origin_remote <- function(x) {
  if (is.null(x$source) || !dir.exists(x$source)) {
    x$source <- get_remote_package_source(x$remote)
  }
  x
}

#' @export
#' @rdname pkg_origin
pkg_origin_archive <- function(path = NULL, ...) {
  pkg_origin(..., path = path, .class = "pkg_origin_archive")
}

pkg_deps <- function(
  x,
  repos = getOption("repos"),
  dependencies = TRUE,
  db = available_packages(repos = repos)
) {
  UseMethod("pkg_deps")
}

#' @export
pkg_deps.default <- function(
  x,
  repos = getOption("repos"),
  dependencies = TRUE,
  db = available_packages(repos = repos)
) {
  NULL
}

#' @export
pkg_deps.pkg_origin <- function(
  x,
  repos = getOption("repos"),
  dependencies = TRUE,
  db = available_packages(repos = repos)
) {
  df <- pkg_dependencies(package(x), db = db, dependencies = dependencies)
  # Packages here come from CRAN only hence we can assume that all entries
  # with the name the same as the x are direct dependencies
  df$depth <- ifelse(df$package == package(x), "direct", "indirect")
  df
}

#' @export
pkg_deps.pkg_origin_local <- function(
  x,
  repos = getOption("repos"),
  dependencies = TRUE,
  db = available_packages(repos = repos)
) {
  # We need to temporarily switch the object to data.frame, as subsetting
  # assignment for matrix does not have drop parameter and always simplifies
  # one row matrices to vectors.
  row <- read.dcf(file.path(x$source, "DESCRIPTION"))

  rownames(row) <- package(x)
  direct_deps <- pkg_dependencies(
    packages = package(x),
    dependencies = dependencies,
    db = row
  )
  direct_deps$depth <- rep.int("direct", NROW(direct_deps))

  indirect_deps <- pkg_dependencies(
    packages = direct_deps$name,
    dependencies = "hard",
    db = db
  )
  indirect_deps$depth <- rep.int("indirect", NROW(indirect_deps))

  # The same dependency can be found both as a direct and as an indirect one,
  # e.g. when a package suggests one which depends on it, and each would
  # become a parallel edge of the task graph. Direct ones come first, so these
  # are the ones to stay.
  drop_redundant_dependencies(rbind(direct_deps, indirect_deps))
}

#' @export
pkg_deps.pkg_origin_remote <- function(
  x,
  repos = getOption("repos"),
  dependencies = TRUE,
  db = available_packages(repos = repos)
) {
  x <- sanitize_pkg_origin_remote(x)
  NextMethod()
}

#' @export
pkg_deps.pkg_origin_archive <- function(
  x,
  repos = getOption("repos"),
  dependencies = TRUE,
  db = available_packages(repos = repos)
) {
  # TODO: Implement it by fetching tarball, untarring it and dispatching
  # TODO: to origin_local
  pkg_deps.pkg_origin_local(x = x, repos = repos, dependencies = dependencies)
}


install_params <- function(x, ...) {
  UseMethod("install_params")
}

#' @export
install_params.pkg_origin <- function(x, output, ...) {
  stop(sprintf("Can't determine origin of package '%s'", x$name))
}

#' @export
install_params.pkg_origin_unknown <- function(x, output, ...) {
  list()  # no source identified, installation shall be skipped
}

#' @export
install_params.pkg_origin_base <- function(x, ...) {
  list()  # no installation needed, distributed with R
}

#' @export
install_params.pkg_origin_repo <- function(x, ...) {
  list(package = x$package, repos = x$repos)
}

#' @export
install_params.pkg_origin_local <- function(x, ...) {
  list(package = x$source, repos = NULL)
}

#' @export
install_params.pkg_origin_remote <- function(x, ...) {
  x <- sanitize_pkg_origin_remote(x)
  NextMethod()
}

#' @export
install_params.pkg_origin_archive <- function(x, ...) {
  list(package = x$path, repos = NULL)
}

package_install_type <- function(x, ...) {
  UseMethod("package_install_type")
}

#' @export
package_install_type.pkg_origin <- function(x, output, ...) {
  getOption("pkgType")
}

#' @export
package_install_type.pkg_origin_local <- function(x, ...) {
  "source"
}

check_path <- function(x, ...) {
  UseMethod("check_path")
}

#' @export
check_path.pkg_origin <- function(x, output, ...) {
  stop(sprintf("Can't determine origin of package '%s'", x$name))
}

#' @export
check_path.pkg_origin_repo <- function(x, output, ...) {
  get_package_source(x$package, x$repos, destdir = output)
}

#' @export
check_path.pkg_origin_local <- function(x, ...) {
  x$source
}

#' @export
check_path.pkg_origin_remote <- function(x, ...) {
  x <- sanitize_pkg_origin_remote(x)
  NextMethod()
}

#' @export
check_path.pkg_origin_archive <- function(x, ...) {
  x$source
}
