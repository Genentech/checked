strip_src_contrib <- function(x, repos) {
  # Repositories are matched by prefix rather than equality. For CRAN-like
  # repositories the `Repository` field is exactly the contrib url, but some
  # repositories (notably R-universe) report it as the full, per-package
  # tarball url, e.g.
  # `https://<user>.r-universe.dev/src/contrib/<pkg>_<ver>.tar.gz?sha256=...&file=` # nolint 
  match <- vlapply(repos, function(r) {
    startsWith(x, utils::contrib.url(r))
  })
  repos[match]
}

check_dependencies <- function(dependencies) {
  is_all <- isTRUE(dependencies) ||
    (is.character(dependencies) && identical(dependencies, "all"))
  is_strong <- (length(dependencies) == 1 && is.na(dependencies)) ||
    (is.character(dependencies) && identical(dependencies, "strong"))

  dependencies <- if (is_all) {
    as.character(unlist(DEP))
  } else if (is_strong) {
    as.character(unlist(DEP_STRONG))
  } else if (is.character(dependencies)) {
    valid_deps <- dependencies %in% unlist(DEP)
    if (!all(valid_deps)) {
      warning(
        "Passed dependencies names does not match standard R dependencies ",
        "names. The non-standard names has been removed."
      )
    }
    dependencies[valid_deps]
  } else {
    stop(
      "Dependencies has to be a TRUE/NA logical or character vector with ",
      "names of standard R dependencies."
    )
  }

  stopifnot(is.character(dependencies), length(dependencies) >= 1)
  dependencies
}

get_desc_field <- function(path, field) {
  desc <- file.path(path, "DESCRIPTION")
  if (!file.exists(desc)) {
    return(path)
  }
  read.dcf(desc)[, field]
}

get_package_name <- function(path) {
  get_desc_field(path, "Package")
}

get_package_version <- function(path) {
  get_desc_field(path, "Version")
}

fetch_package_source <- function(archive_url, destdir) {
  bn <- basename(archive_url)
  destfile <- file.path(destdir, bn)
  if (!file.exists(destfile)) {
    # Download to a temporary name and move into place only on success, so
    # an interrupted or failed download is never mistaken for a cached source.
    tmpfile <- tempfile("download-", tmpdir = destdir, fileext = ".part")
    on.exit(unlink(tmpfile), add = TRUE)
    status <- tryCatch(
      suppressWarnings(utils::download.file(
        archive_url,
        destfile = tmpfile,
        quiet = TRUE,
        mode = "wb"
      )),
      error = function(e) conditionMessage(e)
    )
    if (!identical(status, 0L) || !file.exists(tmpfile) ||
          file.size(tmpfile) == 0) {
      reason <- if (is.character(status)) paste0(": ", status) else ""
      stop(sprintf(
        "Failed to download package source from '%s'%s",
        archive_url,
        reason
      ))
    }
    if (!file.rename(tmpfile, destfile)) {
      stop(sprintf("Failed to store package source '%s'", destfile))
    }
  }
  destfile
}

get_package_source <- function(package, repos, db = NULL, destdir = NULL) {
  if (is.null(db)) {
    db <- available_packages(repos = repos)
  }
  pkg <- db[package, ]
  archive_url <- sprintf(
    "%s/%s_%s.tar.gz",
    pkg["Repository"],
    pkg["Package"],
    pkg["Version"]
  )

  if (!is.null(destdir)) {
    fetch_package_source(archive_url, destdir)
  } else {
    archive_url
  }
}
