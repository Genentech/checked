# Parsing of remote specifications, i.e. the entries of the `Remotes` field of
# a DESCRIPTION file (see
# <https://remotes.r-lib.org/articles/dependencies.html>). The semantics follow
# the `remotes` package, but nothing from it is used and parsing is a pure
# function of the specification (no network, no files, no foreign code).
#
# A parsed remote is a list with (at least) `type` and `spec`, and:
#
# * `github`:    `host`, `username`, `repo`, `subdir`, `ref`, `pull`, `release`
# * `gitlab`:    `host`, `path`, `ref`
# * `bitbucket`: `host`, `username`, `repo`, `subdir`, `ref`
# * `git`:       `url`, `ref`
# * `svn`:       `url`
# * `url`:       `url`
# * `local`:     `path`
# * `bioc`:      `repo`, `release`, `commit`
# * `cran`:      (nothing, resolved from repositories rather than a remote)
#
# plus `package` when given explicitly (`pkg=...`).

remote_types <- c(
  "github", "gitlab", "bitbucket", "git", "git2r", "svn", "url", "local",
  "bioc", "cran"
)

# Entries of a `Remotes` field. Entries are separated with commas, whitespace
# within an entry is an error (missing comma).
split_remotes_field <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0L) {
    return(character(0L))
  }
  entries <- trimws(unlist(strsplit(x, ",[[:space:]]*")))
  entries <- entries[nzchar(entries)]
  bad <- grepl("[[:space:]]", entries)
  if (any(bad)) {
    stop(
      "Missing commas separating Remotes: ",
      paste0("'", entries[bad], "'", collapse = ", "),
      call. = FALSE
    )
  }
  entries
}

#' Parse the `Remotes` field of a package
#'
#' @param x character, value of the `Remotes` field
#' @return list of parsed remotes (see `parse_remote()`)
#' @noRd
parse_remotes_field <- function(x) {
  lapply(split_remotes_field(x), parse_remote)
}

#' @param spec single remote specification
#' @noRd
parse_remote <- function(spec) {
  if (!is.character(spec) || length(spec) != 1L || is.na(spec)) {
    stop(
      "A remote has to be a single specification string, as written in the ",
      "`Remotes` field of DESCRIPTION, e.g. \"r-lib/cli@v3.6.0\".",
      call. = FALSE
    )
  }
  spec <- trimws(spec)
  if (!nzchar(spec)) {
    stop("Empty remote specification.", call. = FALSE)
  }

  pieces <- strsplit(spec, "::", fixed = TRUE)[[1L]]
  package <- NULL
  if (length(pieces) == 1L) {
    type <- if (grepl("/", pieces, fixed = TRUE)) "github" else "cran"
    repo <- pieces
    host <- NULL
  } else if (length(pieces) == 2L) {
    type <- pieces[[1L]]
    repo <- pieces[[2L]]
    if (grepl("^[.a-zA-Z0-9]+=", type)) {
      package <- sub("=.*$", "", type)
      type <- sub("^[.a-zA-Z0-9]+=", "", type)
    }
    host <- NULL
    if (grepl("@", type, fixed = TRUE)) {
      type_host <- strsplit(type, "@", fixed = TRUE)[[1L]]
      type <- type_host[[1L]]
      host <- type_host[[2L]]
    }
  } else {
    stop("Malformed remote specification '", spec, "'", call. = FALSE)
  }

  type <- tolower(type)
  if (!type %in% remote_types) {
    stop(
      "Unknown remote type: ", type, " (in '", spec, "'). Supported types: ",
      paste(setdiff(remote_types, "git2r"), collapse = ", "), ".",
      call. = FALSE
    )
  }
  if (type == "git2r") type <- "git"

  parsed <- switch(
    type,
    github = parse_remote_github(repo, host),
    gitlab = parse_remote_gitlab(repo, host),
    bitbucket = parse_remote_bitbucket(repo, host),
    git = parse_remote_git(repo),
    svn = list(url = repo),
    url = list(url = repo),
    local = list(path = repo),
    bioc = parse_remote_bioc(repo),
    cran = list(name = repo)
  )

  if (is.null(package)) package <- parsed$package
  parsed$package <- NULL
  structure(
    c(list(type = type, spec = spec, package = package), parsed),
    class = "checked_remote"
  )
}

# Regular expression matches with named groups (PCRE). Returns NULL for no
# match, otherwise list of captured groups ("" for those not participating).
re_named <- function(pattern, text) {
  m <- regexpr(pattern, text, perl = TRUE)
  if (m == -1L) {
    return(NULL)
  }
  start <- attr(m, "capture.start")[1L, ]
  len <- attr(m, "capture.length")[1L, ]
  groups <- substring(text, start, start + len - 1L)
  groups[start < 0L] <- ""
  names(groups) <- attr(m, "capture.names")
  as.list(groups[nzchar(names(groups))])
}

# `[package=]username/repo[/subdir][@ref|#pull|@*release]` or a GitHub url
parse_repo_spec <- function(repo) {
  package_name_rx <- "(?:(?<package>[[:alpha:]][[:alnum:].]*[[:alnum:]])=)?"
  username_rx <- "(?:(?<username>[^/]+)/)"
  repo_rx <- "(?<repo>[^/@#]+)"
  subdir_rx <- "(?:/(?<subdir>[^@#]*[^@#/])/?)?"
  ref_rx <- "(?:@(?<ref>[^*].*))"
  pull_rx <- "(?:#(?<pull>[0-9]+))"
  release_rx <- "(?:@(?<release>[*]release))"
  suffix_rx <- sprintf("(?:%s|%s|%s)?", ref_rx, pull_rx, release_rx)
  spec_rx <- sprintf(
    "^%s%s%s%s%s$",
    package_name_rx, username_rx, repo_rx, subdir_rx, suffix_rx
  )
  params <- re_named(spec_rx, repo)
  if (is.null(params)) {
    stop("Invalid git repo specification: '", repo, "'", call. = FALSE)
  }
  params
}

# `https://github.com/user/repo[/tree/ref|/commit/sha|/pull/1|/releases/tag/v]`
# and `git@github.com:user/repo.git`
parse_github_url <- function(repo) {
  rx <- paste0(
    "(?:github[^/:]+[/:])",
    "(?:(?<username>[^/]+)/)",
    "(?<repo>[^/@#]+)",
    "(?:/((?:(?:tree|commit|releases/tag)/(?<ref>.+$))|",
    "(?:pull/(?<pull>.+$))|(?:releases/)(?<release>.+$)))?"
  )
  params <- re_named(rx, repo)
  if (is.null(params)) {
    stop("Invalid GitHub URL: '", repo, "'", call. = FALSE)
  }
  if (!nzchar(params$ref) && !nzchar(params$pull) && !nzchar(params$release)) {
    params$repo <- sub("\\.git$", "", params$repo)
  }
  if (identical(params$release, "latest")) {
    params$release <- "*release"
  }
  params
}

parse_git_repo <- function(repo) {
  params <- if (grepl("^https://github|^git@github", repo)) {
    parse_github_url(repo)
  } else {
    parse_repo_spec(repo)
  }
  params <- params[nzchar(unlist(params))]
  params
}

parse_remote_github <- function(repo, host = NULL) {
  meta <- parse_git_repo(repo)
  list(
    host = host %||% "api.github.com",
    package = meta$package,
    username = meta$username,
    repo = meta$repo,
    subdir = meta$subdir,
    ref = meta$ref,
    pull = meta$pull,
    release = !is.null(meta$release)
  )
}

parse_remote_gitlab <- function(repo, host = NULL) {
  meta <- parse_git_repo(repo)
  list(
    host = host %||% "gitlab.com",
    package = meta$package,
    # nested groups: everything which is not a ref is the path of the project
    path = paste(c(meta$username, meta$repo, meta$subdir), collapse = "/"),
    ref = meta$ref %||% "HEAD"
  )
}

parse_remote_bitbucket <- function(repo, host = NULL) {
  meta <- parse_git_repo(repo)
  list(
    host = host %||% "api.bitbucket.org/2.0",
    package = meta$package,
    username = meta$username,
    repo = meta$repo,
    subdir = meta$subdir,
    ref = meta$ref %||% "HEAD"
  )
}

# `url[@ref]`; the `@` of ssh style urls (`git@host:path`) is not a ref
# separator, only the one which follows the path is.
parse_remote_git <- function(url) {
  ref <- NULL
  if (!file.exists(url)) {
    rest <- sub("^[^/]*://", "", url)
    prefix <- substr(url, 1L, nchar(url) - nchar(rest))
    slash <- regexpr("/", rest, fixed = TRUE)
    if (slash > 0L) {
      at <- regexpr("@", substring(rest, slash), fixed = TRUE)
      if (at > 0L) {
        cut <- slash + at - 1L
        ref <- substring(rest, cut + 1L)
        url <- paste0(prefix, substr(rest, 1L, cut - 1L))
      }
    }
  }
  if (!is.null(ref) && !nzchar(ref)) ref <- NULL
  list(url = url, ref = ref)
}

# `[user:password@][release/]repo[#commit]`
parse_remote_bioc <- function(repo) {
  rx <- paste0(
    "^(?:(?<username>[^:]+):(?<password>[^:@]+)@)?",
    "(?:(?<release>devel|release|[0-9.]+)/)?",
    "(?<repo>[^/@#]+)(?:[#](?<commit>[a-zA-Z0-9]+))?$"
  )
  params <- re_named(rx, repo)
  if (is.null(params)) {
    stop("Invalid bioc repo: ", repo, call. = FALSE)
  }
  params <- params[nzchar(unlist(params))]
  if (!is.null(params$release) && !is.null(params$commit)) {
    stop("release and commit should not both be specified", call. = FALSE)
  }
  params
}

#' @export
format.checked_remote <- function(x, ...) x$spec

#' @export
as.character.checked_remote <- function(x, ...) x$spec

#' @export
print.checked_remote <- function(x, ...) {
  cat("<remote> ", x$spec, " (", x$type, ")\n", sep = "")
  invisible(x)
}
