# checked 1.0.0

* The `Remotes` field of DESCRIPTION is no longer handled by the `remotes`
  package, which is not needed (nor used) anymore and has been removed from
  `Suggests`. Entries are parsed by `checked` itself (same syntax as before:
  `github`, `gitlab`, `bitbucket`, `git`, `svn`, `url`, `local`, `bioc`,
  `owner/repo[/subdir][@ref|#pull|@*release]`, `pkg=`, custom hosts with
  `type@host::`) and sources are downloaded with base R (libcurl) and the system
  `git`/`svn` executables (run with `processx`, now in `Imports`), so
  `add_remotes` does not depend on any package being installed.
  `GITHUB_PAT`/`GITHUB_TOKEN`, `GITLAB_PAT` and
  `BITBUCKET_USER`/`BITBUCKET_PASSWORD` are respected. New: zip archives, git
  remotes given as plain paths, subdirectories of GitHub and Bitbucket
  repositories, archives are unpacked safely and failures say which remote
  failed. `cran::` entries and bare package names are left to repositories.

* Remotes can be pinned to a tag, a branch or a commit (`owner/repo@<ref>`,
  `git::<url>@<ref>`). `git::` remotes need the full 40 character sha, an
  abbreviated one fails with a hint (GitHub tarballs accept both).

* `Remotes` documentation: the README lists all accepted remote sources with
  examples and the environment variables used for authentication.

* For GitHub Enterprise the host after `github@` is the API root of the
  instance, e.g. `github@ghe.example.com/api/v3::owner/repo`; it can contain a
  scheme, a port or a path prefix. A token from `GITHUB_PAT`/`GITHUB_TOKEN` is
  sent to every GitHub host in the `Remotes` field, `git::` remotes use the
  credentials of the system `git` instead.

* Acquired sources of remotes are cached for the whole R session, per
  remote specification, so a branch or `HEAD` is not fetched again within a
  session even if it moves. Remotes of a remote (its own `Remotes` field) are
  resolved recursively, as before.

* `format()` of a remote origin prints the remote specification. The internal
  `as.package.remotes()` helper is removed together with the `remotes` package.

* Bioconductor remotes (`bioc::pkg`, `bioc::<release>/pkg`) are cloned from the
  Bioconductor git server; credentials in the specification are rejected.

* `pkg_origin_remote(remote=)` takes the remote specification string (as in
  `Remotes`) instead of a `remotes` remote object. This is a breaking change.

* New `reporter_log_tty()`, now the default reporter wherever the ANSI reporter
  cannot be used (e.g. the RStudio console). It only appends output like
  `reporter_basic_tty()`, but prints one aligned line per finished task (no
  separate "started" lines). A reverse dependency is reported as a single row
  once both its development and release checks are done, together with
  a verdict based on comparing the issues of both runs (not their counts):
  `no new issues`, `new: ...` or `potential: ...`. After `heartbeat` seconds
  (30 by default) without any output a status line lists the running tasks and
  the checks waiting for their sibling. `reporter_basic_tty()` is unchanged
  and remains available, e.g. for installation plans.

* All tty reporters print where the results are saved
  (`Results saved in: <output>`) as the last line, so it is easy to find them
  when `output` is a temporary directory.

* `reporter_ansi_tty()`: failures are listed also for check tasks which could not
  be completed (with the directory of their output), not only for failed
  installations; such a check is shown as failed with an error in its row,
  instead of `starting ...` or a clean row. Redrawing on terminal resize works
  (the width was compared with the function and never differed), finalizing an
  interrupted run no longer loops forever, and no blank line is printed when
  nothing failed.

* `reporter_basic_tty()` and `reporter_ansi_tty()` report the numbers of errors,
  warnings and notes of a finished check from its results (the same ones
  `results()` returns), not from checks parsed while its output was being read,
  which could miss an issue depending on how the output was split between reads
  (seen as random differences of snapshots on Windows).

* `reporter_basic_tty()`: details of a failed task are printed verbatim (curly
  braces in a message no longer break `cli` interpolation) and also for
  failed check tasks.

# checked 0.9.0

* Minimal R version is now 4.1.0 (`gregexec()` was already in use, which comes
  with that version) and minimal `testthat` version is 3.3.0. `R CMD check`
  also runs on the previous release of R (`oldrel-1`).

* Log of each installation has `[checked]` records of what the installation
  could see: the package, the library installed to, library paths of the install
  process and `R_LIBS` handed to `R CMD INSTALL`, followed (at the end) by the
  library paths each R process started by `R CMD INSTALL` really had at its
  start. They are written also when the installation fails.

* Processes which installation starts (`R CMD INSTALL`) no longer read the user
  level `.Renviron` and profile, nor the site level files inherited from an
  outer process (like `callr` started by `rcmdcheck`). They could add libraries
  a task was not given (via `R_LIBS_USER`, `R_LIBS` or `.libPaths()`), or reset
  the ones it was given, which made installs from source directories fail with
  "dependency is not available" when run within `R CMD check` on Windows.

* `lib_path_isolated()` gains `name`: tasks with the same name share an
  isolation level, that is a library. The package under test is installed to
  levels `dev-<hash>` and `release-<hash>`, together with the packages which
  have to be built against it. Before, such packages were installed against
  the release version into the shared library, visible to every check, and a
  failed installation of the development version was silently replaced with
  the release one.

* Check which could not be carried out (e.g. a dependency could not be
  installed) is reported as an error in results instead of as a clean check.

* Soft dependency cycles (e.g. a package suggesting its reverse dependency) no
  longer leave tasks nothing needs in the task graph, nor duplicate edges.

* Tasks which are not needed anymore after replacing a package with the one from
  the plan (and their dependencies) are removed from the task graph. Before,
  only the first level was, so with restricted dependency types unneeded
  packages could be installed.

* Cycles of hard dependencies are reported with the packages involved.

* Completion of meta tasks is propagated to the root of the task graph.

* `plan_rev_dep_checks()` and `check_rev_deps()` gain the `revdeps` argument,
  a whitelist (matched exactly) of reverse dependencies to check. It is useful
  when only some of them matter, e.g. the ones the developer maintains. Names
  which are not reverse dependencies are an error. A plan for a subset shares
  vertex names with the plan for all, so results can be restored between runs.

* Install and check subprocesses no longer inherit `R_LIBS_USER` and
  `R_LIBS_SITE` of the parent process, so tasks see only the libraries they
  were explicitly given (and those under `R_HOME`).

* `check_process` no longer fails when the process finishes before any check
  was parsed.

* `check_dependencies()` and `as_pkg_dependencies()` accept `NA` and vectors
  of dependency types, as documented.

* Package sources are downloaded to a temporary file and moved into place only
  after a successful, binary-mode download.

* Missing `result.json` now raises a descriptive error.

* A dependency declared under more than one type (e.g. `Imports` and
  `LinkingTo`) is now a single dependency of the strongest type. Previously
  the parallel edges made task graph deduplication leave a duplicate install
  task behind, e.g. the release version of the package under development
  ending up in the shared library.

* Remote dependencies are resolved with the requested dependency types, so
  `Enhances` remotes are found and a restriction is not applied to an already
  reduced set of declarations.

* Planning and orchestration are several times faster on large reverse
  dependency sets: vertex names are built without 'cli', dependency tables are
  assembled once per level with cached parsing, package lookups use a lookup
  table, and task graph deduplication and readiness are computed on whole edge
  lists. Resulting graphs and task order are unchanged.

* In `pkg_dependencies` don't fail if a dependency type is declared but no
  packages are specified.

# checked 0.6.3

* When fetching remotes dependencies, untar output if git endpoint
  returns `.tar.gz` file.

# checked 0.6.2

* Ignore package-dep pairs duplicate in the `pkg_dependencies` helper
  when constructing dependencies data.frame. This makes sure `checked`
  does not fail with packages that have multiple entries for the same dep
  in the DESCRIPTION,.

# checked 0.6.1

* Further improve the logic behind install_process making it less
  vulnerable to errors coming from user configuration.
  
* Fix `subscript out of bounds` error when `repos` includes an R-universe
  repository. Such repositories report the `Repository` field as a full
  per-package tarball url rather than a plain `src/contrib` path, which
  prevented packages from being traced back to their originating repository.
  (@ddsjoberg, #106)

# checked 0.6.0

* Add 'install_cmdargs' option which can be used to specify R CMD args
  for subprocesses installing packages.
  
* Add version information R CMD check diff output.

# checked 0.5.5

* Add 'install_opts_to_inherit' option which can be used to specify parameters
  that install subprocess should inherit from the main process

# checked 0.5.4

* Improve error messaging when using basic_tty

* Various improvements to reporters and minor display tweaks

# checked 0.5.3

* Make is possible to construct reporter environments with additional values
  to better control their behavior.

* Add `checks_only` parameter to `reporter_basic_tty` which if set to TRUE
  will make the reporter broadcast only check tasks instead of both
  install and check.

* Address changes related to default parameters changes in `callr`
  and resulting NULL comparison in `checked` (@gaborcsardi, #93)
  
* Multiple API changes facilitating additional customization for tasks. 

* Ensure packages destined into isolated libraries or those coming from
  non-standard sources are always installed.

* Redesign logs by grouping them into package specific directories.

# checked 0.5.2

* Add timers striping to `strip_details_from_issue()` to avoid false-positives.

* Remove `pkg_origin_is_base()` helper function and use memoised `base_pkgs()`.

* Update `RE_CHECK` to capture even more edge cases while parsing R CMD check
  output.

* Finish check process even if checks seem incomplete but 3 or mire minutes have
  passed since the process ended to avoid infinite loops.

* Further improvements to the check process finisher.

* Make `graph_dedup_attrs` rebuild the graph from scratch with deduplicated
  attributes rather than manipulating the exiting graph. I significantly speeds
  up the function.

# checked 0.5.1

* Export STATUS vector to make external statuses analysis easier.

* Allow obtaining partial results for uncompleted checks.

* Export `results_to_df()` and make it a generic.

# checked 0.5.0

* Entire package refactor

# checked 0.2.3

* Fix check processes hanging forever in some system configurations.

* Remove all whitespaces (`"[[:space:]]"`) before comparing potential issues
  to skip most of the false positives.

* Shortened many user-facing function names. In general, uses of `reverse`
  were shortened to `rev`, `dependencies` was shortened to `deps`,
  `development` was shortened to `dev` and `package` was shortened to `pkg`.
  For example, `check_reverse_dependencies_development()` was shortened to
  `check_dev_rev_deps()` (@dgkf-roche)

* Fix names in the `enum` function for R lower than 4.3.

* Add tests for the reverse dependency check use case.

* Make `install_process` capture session's `available_packages_filters`
  and reuse them when installing packages to ensure consistency with the main
  session filtering.

* Prettify output by stripping excessive new lines.

* Force garbage collection before scheduling task, to make sure any already
  finished processes are removed from the memory.

# checked 0.2.3

* Use custom `checked` `finisher`'s instead of the `processx` `finalizer`'s
  when cleaning up finished processes to avoid executing callbacks when
  objects are garbage collected.
  
* In `rev_dep_check_tasks_df` add custom package value for each check associated
  with the release version of the package to make sure, the current release
  version of the package is always fetched and installed.
  
* Prevent `results` from attempting to read results for unfinished checks.

# checked 0.2.2

* Clear some of the unused utils functions (`can_symlink`, `symlink_or_copy`).

* Make sure output directory is always created.

# checked 0.2.1 

* Add `results_to_file` function.

# checked 0.2.0 

* Change default private `lib.loc` value in `check_process` R6 class
  to NULL to avoid staged installation failures.
  
* Terminate all the subprocesses if the `run` function is interrupted to
  comply with CRAN requirements.
  
* Reorganize methods in the `check_design` making some of the private.

* Remove warning about possible problems with isolation.

* Rename `development_only` parameter to `versions` in the `rev_dep_check_tasks_df`

* Make sure `check_reverse_dependencies` works when package is not available
  in the remote sources or has no reverse dependencies.
  
* Add `keep` parameters to the the `print.checked_results_check_task_spec`.

* Add `error_on` parameters to the the `results.check_design`.

* Add `$get_r_exit_status()` method to both check and install processes.

* Add warnings to the reporter whenever sub-processes have non-zero exit status.

* Fix race condition when reporting progress for check processes.

# checked 0.1.0

* Package released to CRAN