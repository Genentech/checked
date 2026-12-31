checked
================

<!-- README.md is generated from README.Rmd. Please edit that file -->

> Batch `R CMD check` management

<!-- badges: start -->

[![R-CMD-check](https://github.com/Genentech/checked/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Genentech/checked/actions/workflows/R-CMD-check.yaml/badge.svg)
[![CRAN](https://img.shields.io/cran/v/checked.svg)](https://cran.r-project.org/package=checked)
[![coverage](https://codecov.io/gh/Genentech/checked/branch/main/graph/badge.svg)](https://app.codecov.io/gh/Genentech/checked/tree/main)
<!-- badges: end -->

# Running Checks

Although `checked` is broadly capable of running arbitrary sets of
`R CMD check` tasks, reverse dependency checking is one of the most
common use cases where batch `R CMD check`s are needed.

Running reverse dependency checks is as easy as

``` r
library(checked)
x <- run("/home/dev/praise", n = 4)
results(x)
```

    #> # praise reverse dependency check results (1c999505a831-meta-revdeps-of-praise) 
    #> 
    #> testthat (v3.3.2) package R CMD check diff 
    #> notes: OK 
    #> warnings: OK 
    #> errors: OK 
    #> 
    #> templr (v0.2-4) package R CMD check diff 
    #> notes: OK 
    #> warnings: OK 
    #> errors: OK 
    #> 
    #> pkgcheck (v0.3.4) package R CMD check diff 
    #> notes: OK 
    #> warnings: OK 
    #> errors: OK 
    #> 
    #> goodpractice (v1.2.0) package R CMD check diff 
    #> notes: OK 
    #> warnings: OK 
    #> errors: OK

## Monitoring Runs

Because running many checks in parallel can be a difficult process to
monitor, capable interfaces will provide a convenient output for
tracking various runs, check results and package installations; keeping
a log of any issues that might arise during the process.

If your editor doesn’t support the full output, you might consider
launching your checks in a terminal which should be less constrained.
This would also free up your preferred editor for you to use while your
checks run.

``` r
library(checked)
check_rev_deps("/home/dev/praise", revdeps = c("templr", "goodpractice"))
```

<img src="man/figures/README/log_tty_demo.gif" alt="Reverse dependency checks of praise reported by reporter_log_tty()" width="100%" />

# Dependencies from `Remotes`

Packages listed in the `Remotes` field of `DESCRIPTION` are resolved by
`checked` itself (the `remotes` package is not used) and added to the
plan as dependencies of the package that declares them, as long as they
are also listed in `Depends`, `Imports`, `LinkingTo` or `Suggests`. This
can be turned off with the `add_remotes` option. Entries are separated
by commas (newlines are fine). Any entry may start with `pkg=` to name
the package.

| Source | Examples | Notes |
|:---|:---|:---|
| GitHub | `owner/repo`, `github::owner/repo`, `owner/repo@v1.0`, `owner/repo@<sha>`, `owner/repo/subdir@main`, `owner/repo#12`, `owner/repo@*release` | Tag, branch, commit, pull request, latest release and subdirectory. Authentication with `GITHUB_PAT` or `GITHUB_TOKEN`. |
| GitHub URL | `https://github.com/owner/repo`, `git@github.com:owner/repo.git` | A `/tree/<ref>`, `/commit/<sha>` or `/pull/<n>` suffix is read as the ref. |
| GitHub Enterprise | `github@ghe.example.com/api/v3::owner/repo@v1.0` | The host is the API root of the instance. It may contain a scheme, a port or a path prefix. |
| GitLab | `gitlab::group/subgroup/repo@ref`, `gitlab@host::group/repo` | Nested groups and custom hosts. Authentication with `GITLAB_PAT`. |
| Bitbucket | `bitbucket::owner/repo@ref` | Authentication with `BITBUCKET_USER` and `BITBUCKET_PASSWORD`. |
| git | `git::https://host/repo.git@ref`, `git::git@host:owner/repo.git`, `git::file:///path/to/repo`, `git::/path/to/repo` | `@ref` is a tag, a branch or a full 40 character commit sha. Requires `git`, which uses its own credentials (ssh keys, credential helpers). |
| svn | `svn::https://host/trunk` | Requires `svn`. |
| URL | `url::https://host/pkg.tar.gz` | Archives: `tar.gz`, `tgz`, `tar`, `bz2`, `xz`, `zip`. |
| local | `local::/path/to/dir`, `local::/path/to/pkg.tar.gz` | A source directory or an archive. |
| Bioconductor | `bioc::S4Vectors`, `bioc::3.18/S4Vectors` | Cloned from the Bioconductor git server. Requires `git`. |
| CRAN, bare names | `cran::pkg`, `pkg` | Not downloaded as a remote, resolved from the configured repositories. |

A malformed list (for example a missing comma) or an unknown source type
is an error, and an error raised while fetching a remote names the
remote that failed. The `GITHUB_PAT` / `GITHUB_TOKEN` token is sent to
every GitHub host listed in the `Remotes` field, so use a token which is
acceptable for all of them.
