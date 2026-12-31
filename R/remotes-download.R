# Acquiring sources of parsed remotes (see `parse_remote()`).
#
# Everything here only moves files: HTTP(S) downloads with base R's libcurl
# (`utils::download.file()`), archives are unpacked with `utils::untar()` /
# `utils::unzip()` and VCS checkouts are done by the system `git`/`svn`
# executables run as child processes. No code of the acquired packages is ever
# loaded or executed.
#
# Each `remote_fetch_*()` returns the path of a directory with a package (not
# necessarily the root of what has been downloaded) located in `dir`, a fresh
# directory owned by the caller.

remote_fetch <- function(x, dir) {
  switch(
    x$type,
    github = remote_fetch_github(x, dir),
    gitlab = remote_fetch_gitlab(x, dir),
    bitbucket = remote_fetch_bitbucket(x, dir),
    git = remote_fetch_git(x, dir),
    svn = remote_fetch_svn(x, dir),
    url = remote_fetch_url(x, dir),
    local = remote_fetch_local(x, dir),
    bioc = remote_fetch_bioc(x, dir),
    cran = stop(
      "'", x$spec, "' is not a remote, it is resolved from repositories.",
      call. = FALSE
    )
  )
}

# -- authentication ----------------------------------------------------------

# Same variables as used by `remotes`
github_pat <- function() {
  for (var in c("GITHUB_PAT", "GITHUB_TOKEN")) {
    pat <- Sys.getenv(var)
    if (nzchar(pat)) return(pat)
  }
  NULL
}

gitlab_pat <- function() {
  pat <- Sys.getenv("GITLAB_PAT")
  if (nzchar(pat)) pat else NULL
}

bitbucket_basic_auth <- function() {
  user <- Sys.getenv("BITBUCKET_USER")
  password <- Sys.getenv("BITBUCKET_PASSWORD")
  if (!nzchar(user) || !nzchar(password)) {
    return(NULL)
  }
  paste("Basic", jsonlite::base64_enc(charToRaw(paste0(user, ":", password))))
}

# -- http --------------------------------------------------------------------

with_scheme <- function(url) {
  if (grepl("^[[:alpha:]]+://", url)) url else paste0("https://", url)
}

url_join <- function(host, ...) {
  parts <- c(...)
  paste(c(sub("/+$", "", with_scheme(host)), parts), collapse = "/")
}

url_encode <- function(x) utils::URLencode(x, reserved = TRUE)

# Download `url` to `dest`, authorization is never reported in errors
http_download <- function(url, dest, headers = NULL) {
  timeout <- getOption("timeout")
  options(timeout = max(timeout, 600L))
  on.exit(options(timeout = timeout), add = TRUE)

  warnings <- character(0L)
  status <- tryCatch(
    withCallingHandlers(
      utils::download.file(
        url,
        dest,
        mode = "wb",
        quiet = TRUE,
        method = "libcurl",
        headers = headers
      ),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      stop(http_error_message(url, c(conditionMessage(e), warnings)), call. = FALSE)
    }
  )
  if (!identical(as.integer(status), 0L)) {
    stop(http_error_message(url, warnings), call. = FALSE)
  }
  invisible(dest)
}

http_error_message <- function(url, details) {
  details <- details[nzchar(details) & !grepl("downloaded length", details)]
  details <- paste(unique(details), collapse = "; ")
  hint <- if (grepl("404", details, fixed = TRUE)) {
    paste0(
      "\n  Check the spelling of the owner, repository and ref; for private ",
      "repositories a token (GITHUB_PAT, GITLAB_PAT or BITBUCKET_USER and ",
      "BITBUCKET_PASSWORD) is required."
    )
  } else if (grepl("401|403|429", details)) {
    paste0(
      "\n  Access denied or rate limited; set GITHUB_PAT, GITLAB_PAT or ",
      "BITBUCKET_USER and BITBUCKET_PASSWORD."
    )
  } else {
    ""
  }
  sprintf("Cannot download %s: %s%s", url, details, hint)
}

http_json <- function(url, headers = NULL) {
  tmp <- tempfile("checked-remote-json")
  on.exit(unlink(tmp), add = TRUE)
  http_download(url, tmp, headers)
  jsonlite::read_json(tmp)
}

# -- archives ----------------------------------------------------------------

# Kind of an archive recognised by its first bytes rather than by an extension
# (an url does not have to have any, and hosting services use none)
archive_kind <- function(path) {
  magic <- readBin(path, "raw", n = 6L)
  if (length(magic) >= 2L && all(magic[1:2] == as.raw(c(0x50, 0x4b)))) {
    "zip"
  } else if (length(magic) >= 2L && all(magic[1:2] == as.raw(c(0x1f, 0x8b)))) {
    "tar"
  } else if (length(magic) >= 3L && all(magic[1:3] == charToRaw("BZh"))) {
    "tar"
  } else if (length(magic) >= 6L &&
               all(magic[1:6] == as.raw(c(0xfd, 0x37, 0x7a, 0x58, 0x5a, 0x00)))) {
    "tar"
  } else {
    # uncompressed tar has the signature at 257, assume it for anything else
    # which the tar reader accepts
    "tar"
  }
}

assert_safe_archive_names <- function(names, archive) {
  unsafe <- grepl("(^|[/\\\\])\\.\\.([/\\\\]|$)", names) |
    grepl("^([/\\\\]|[A-Za-z]:)", names)
  if (any(unsafe)) {
    stop(
      "Archive ", basename(archive), " has entries outside of its directory: ",
      paste(utils::head(names[unsafe], 3L), collapse = ", "),
      call. = FALSE
    )
  }
}

# Unpack `archive` into `exdir`, returns the path of the package, i.e. either
# `exdir` itself or the single directory with a DESCRIPTION in it.
unpack_archive <- function(archive, exdir) {
  dir_create(exdir)
  tryCatch(
    if (identical(archive_kind(archive), "zip")) {
      assert_safe_archive_names(utils::unzip(archive, list = TRUE)$Name, archive)
      utils::unzip(archive, exdir = exdir)
    } else {
      assert_safe_archive_names(utils::untar(archive, list = TRUE), archive)
      utils::untar(archive, exdir = exdir)
    },
    warning = function(w) {
      stop("Cannot unpack ", basename(archive), ": ", conditionMessage(w), call. = FALSE)
    },
    error = function(e) {
      stop("Cannot unpack ", basename(archive), ": ", conditionMessage(e), call. = FALSE)
    }
  )
  find_package_root(exdir)
}

find_package_root <- function(dir) {
  if (file.exists(file.path(dir, "DESCRIPTION"))) {
    return(dir)
  }
  # archives generated by hosting services have a single root directory named
  # arbitrarily (`repo-<sha>`)
  dirs <- list.dirs(dir, full.names = TRUE, recursive = FALSE)
  with_description <- dirs[file.exists(file.path(dirs, "DESCRIPTION"))]
  if (length(with_description) >= 1L) {
    return(with_description[[1L]])
  }
  if (length(dirs) == 1L) {
    return(dirs[[1L]])
  }
  dir
}

# Locate `subdir` of a package root
with_subdir <- function(root, subdir) {
  if (is.null(subdir) || !nzchar(subdir)) {
    return(root)
  }
  assert_safe_archive_names(subdir, subdir)
  path <- file.path(root, subdir)
  if (!dir.exists(path)) {
    stop("Subdirectory '", subdir, "' does not exist in the remote.", call. = FALSE)
  }
  path
}

fetch_archive <- function(url, dir, headers = NULL, subdir = NULL) {
  archive <- file.path(dir, "download")
  http_download(url, archive, headers)
  root <- unpack_archive(archive, file.path(dir, "unpacked"))
  with_subdir(root, subdir)
}

# -- github, gitlab, bitbucket ----------------------------------------------

github_headers <- function() {
  pat <- github_pat()
  c(
    Accept = "application/vnd.github+json",
    if (!is.null(pat)) c(Authorization = paste("token", pat))
  )
}

remote_fetch_github <- function(x, dir) {
  username <- x$username
  repo <- x$repo
  ref <- x$ref %||% "HEAD"
  headers <- github_headers()

  if (!is.null(x$pull)) {
    pull <- http_json(
      url_join(x$host, "repos", username, repo, "pulls", x$pull),
      headers
    )
    full_name <- pull$head$repo$full_name
    if (!is.null(full_name)) {
      owner_repo <- strsplit(full_name, "/", fixed = TRUE)[[1L]]
      username <- owner_repo[[1L]]
      repo <- owner_repo[[2L]]
    } else {
      username <- pull$head$user$login
    }
    ref <- pull$head$ref
  } else if (isTRUE(x$release)) {
    releases <- http_json(
      url_join(x$host, "repos", username, repo, "releases"),
      headers
    )
    if (length(releases) == 0L) {
      stop("No releases found for repo ", username, "/", repo, ".", call. = FALSE)
    }
    ref <- releases[[1L]]$tag_name
  }

  fetch_archive(
    url_join(x$host, "repos", username, repo, "tarball", url_encode(ref)),
    dir,
    headers = headers,
    subdir = x$subdir
  )
}

remote_fetch_gitlab <- function(x, dir) {
  pat <- gitlab_pat()
  url <- url_join(
    x$host, "api", "v4", "projects", url_encode(x$path),
    "repository", "archive.tar.gz"
  )
  if (!identical(x$ref, "HEAD")) {
    url <- paste0(url, "?sha=", url_encode(x$ref))
  }
  fetch_archive(
    url,
    dir,
    headers = if (!is.null(pat)) c("Private-Token" = pat)
  )
}

remote_fetch_bitbucket <- function(x, dir) {
  auth <- bitbucket_basic_auth()
  headers <- if (!is.null(auth)) c(Authorization = auth)
  info <- http_json(url_join(x$host, "repositories", x$username, x$repo), headers)
  html <- info$links$html$href
  if (is.null(html)) {
    stop("Cannot find the repository ", x$username, "/", x$repo, ".", call. = FALSE)
  }
  fetch_archive(
    paste0(url_join(html, "get", x$ref), ".tar.gz"),
    dir,
    headers = headers,
    subdir = x$subdir
  )
}

# -- url, local --------------------------------------------------------------

remote_fetch_url <- function(x, dir) {
  fetch_archive(x$url, dir)
}

remote_fetch_local <- function(x, dir) {
  path <- normalizePath(x$path, mustWork = FALSE)
  if (dir.exists(path)) {
    return(path)
  }
  if (!file.exists(path)) {
    stop("Path '", x$path, "' does not exist.", call. = FALSE)
  }
  unpack_archive(path, file.path(dir, "unpacked"))
}

# -- git, svn, bioconductor --------------------------------------------------

run_tool <- function(tool, args, wd = NULL, what = tool) {
  exe <- Sys.which(tool)
  if (!nzchar(exe)) {
    stop(
      "Cannot acquire the remote: `", tool, "` was not found on the PATH.",
      call. = FALSE
    )
  }
  res <- processx::run(
    unname(exe),
    args,
    wd = wd,
    env = c("current", GIT_TERMINAL_PROMPT = "0", GCM_INTERACTIVE = "never"),
    error_on_status = FALSE
  )
  if (!identical(res$status, 0L)) {
    stop(
      "`", what, "` failed", if (!is.null(res$status)) paste0(" (", res$status, ")"),
      ":\n", trimws(paste(res$stderr, res$stdout)),
      call. = FALSE
    )
  }
  invisible(res)
}

git_clone <- function(url, dir, ref = NULL, branch = NULL, shallow = TRUE) {
  if (grepl("^-", url) || (!is.null(ref) && grepl("^-", ref))) {
    stop("Invalid git url or ref.", call. = FALSE)
  }
  bundle <- file.path(dir, "git")
  git <- function(...) run_tool(
    "git",
    c("-c", "protocol.ext.allow=never", ...),
    wd = if (dir.exists(bundle)) bundle else dir,
    what = "git"
  )

  clone_args <- c("clone", "--no-hardlinks")
  # `--depth` is ignored (and warns) for clones from the local file system
  if (shallow && !file.exists(url)) clone_args <- c(clone_args, "--depth", "1")
  if (!is.null(branch)) clone_args <- c(clone_args, "--branch", branch)
  git(c(clone_args, "--", url, bundle))

  if (!is.null(ref)) {
    fetched <- tryCatch(
      {
        git("fetch", "--depth", "1", "origin", ref)
        TRUE
      },
      error = function(e) FALSE
    )
    # servers which do not allow fetching (shallow) by sha
    if (!fetched) {
      tryCatch(
        git("fetch", "origin", ref),
        error = function(e) {
          # git can not look up an abbreviated commit on a remote
          hint <- if (grepl("^[0-9a-fA-F]{4,39}$", ref)) {
            paste0(
              "\n  `", ref, "` looks like an abbreviated commit sha, which git ",
              "can not fetch from a remote. Use the full 40 character sha ",
              "or a tag."
            )
          } else {
            ""
          }
          stop(conditionMessage(e), hint, call. = FALSE)
        }
      )
    }
    git("checkout", "--quiet", "FETCH_HEAD")
  }
  bundle
}

remote_fetch_git <- function(x, dir) {
  git_clone(x$url, dir, ref = x$ref)
}

remote_fetch_svn <- function(x, dir) {
  bundle <- file.path(dir, "svn")
  run_tool("svn", c("co", "--non-interactive", x$url, bundle), what = "svn")
  bundle
}

bioc_branch <- function(x) {
  if (!is.null(x$commit)) {
    return(x$commit)
  }
  release <- x$release %||% Sys.getenv("R_BIOC_VERSION", "release")
  if (tolower(release) == "devel") {
    return(NULL)
  }
  if (tolower(release) == "release") {
    tmp <- tempfile("checked-bioc-config")
    on.exit(unlink(tmp), add = TRUE)
    http_download("https://bioconductor.org/config.yaml", tmp)
    line <- grep("^release_version:", readLines(tmp, warn = FALSE), value = TRUE)
    release <- gsub("[^0-9.]", "", line[[1L]])
  }
  paste0("RELEASE_", gsub(".", "_", release, fixed = TRUE))
}

remote_fetch_bioc <- function(x, dir) {
  if (!is.null(x$username)) {
    stop("Credentials in bioc remotes are not supported.", call. = FALSE)
  }
  mirror <- getOption("BioC_git", "https://git.bioconductor.org/packages")
  branch <- bioc_branch(x)
  url <- paste0(with_scheme(sub("/+$", "", mirror)), "/", x$repo)
  if (!is.null(x$commit)) {
    git_clone(url, dir, ref = x$commit, shallow = FALSE)
  } else {
    git_clone(url, dir, branch = branch)
  }
}
