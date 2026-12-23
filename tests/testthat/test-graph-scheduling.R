# Scheduling: tasks of the graph are started in an order which respects what
# they depend on, never more of them than allowed run at once, each is started
# exactly once and the states of the graph reflect what happens.

test_that("every task starts once, after everything it waits for", {
  rec <- local_fake_tasks(instant = TRUE)
  ck <- scheduling_checker()
  g <- ck$graph
  while (!ck$is_done()) ck$step()

  # each install and check is started exactly once, meta tasks never
  actionable <- igraph::V(g)$name[graph_kinds(g) %in% c("check", "install")]
  expect_setequal(rec$started, actionable)
  expect_false(anyDuplicated(rec$started) > 0)

  # a check waits for all its dependencies (also the soft ones), an
  # installation waits for the strong ones
  edges <- graph_edges(g)
  kinds <- stats::setNames(graph_kinds(g), igraph::V(g)$name)
  edges <- edges[kinds[edges$from] != "meta", ]
  blocking <- edges$type %in% names(DEP_STRONG) | kinds[edges$from] == "check"
  edges <- edges[blocking, ]
  expect_gt(nrow(edges), 0L)
  expect_true(all(
    match(edges$to, rec$started) < match(edges$from, rec$started)
  ))

  # in particular rv_double needs its soft dependency to be installed first
  depC <- graph_nodes(g, "install", "depC")
  for (check in graph_nodes(g, "check", "rv_double")) {
    expect_lt(match(depC, rec$started), match(check, rec$started))
  }
})

test_that("installation does not wait for soft dependencies", {
  repo <- local_repo(list(depC = list(), depD = list()))
  pkg <- local_source_pkg("pkg", imports = "depD", suggests = "depC")
  rec <- local_fake_tasks()
  ck <- checker$new(
    plan_local_install(pkg, repos = repo),
    n = 5L, output = withr::local_tempdir(), repos = repo, restore = FALSE
  )
  g <- ck$graph
  ck$step()

  # depC and depD are leaves, so they start at once; pkg waits for depD only
  started <- vcapply(
    rec$started, function(n) package(graph_tasks(g)[[match(n, igraph::V(g)$name)]])
  )
  expect_setequal(unname(started), c("depC", "depD"))
  rec$processes[[graph_nodes(g, "install", "depD")]]$complete()
  ck$step()
  # without waiting for depC which is still running
  expect_true(rec$processes[[graph_nodes(g, "install", "depC")]]$is_alive())
  expect_true(graph_nodes(g, "install", "pkg") %in% rec$started)
})

test_that("no more processes than allowed run at the same time", {
  for (n in 1:3) {
    rec <- local_fake_tasks()
    ck <- scheduling_checker(n = n)
    max_active <- 0L
    for (i in 1:200) {
      ck$step()
      max_active <- max(max_active, length(ck$active_processes()))
      if (ck$is_done()) break
      complete_running(ck, rec)
    }
    expect_true(ck$is_done(), label = paste("n =", n))
    expect_lte(max_active, n)
    # and the allowed number is used when there is something to do
    expect_identical(max_active, as.integer(n))
  }
})

test_that("meta tasks follow the state of their children", {
  rec <- local_fake_tasks()
  ck <- scheduling_checker(n = 1L)
  g <- ck$graph
  metas <- graph_nodes(g, "meta")
  root <- igraph::V(g)$name[igraph::degree(g, mode = "in") == 0]
  expect_true(all(status_of(ck, metas) == "pending"))

  checks <- graph_nodes(g, "check")
  parent_meta <- function(check) igraph::neighbors(g, check, mode = "in")$name

  seen_in_progress <- FALSE
  for (i in 1:300) {
    ck$step()
    states <- status_of(ck, metas)

    # a task is done only when all of its children are, and in progress once
    # any of the checks below it started
    for (meta in metas[states == "done"]) {
      children <- igraph::neighbors(g, meta, mode = "out")$name
      expect_true(all(status_of(ck, children) == "done"))
    }
    started <- intersect(checks, rec$started)
    if (length(started) > 0L) {
      seen_in_progress <- TRUE
      expect_true(all(states[unique(unlist(lapply(started, parent_meta)))] != "pending")) # nolint
      expect_false(status_of(ck, root)[[1]] == "pending")
    }

    if (ck$is_done()) break
    complete_running(ck, rec)
  }
  expect_true(seen_in_progress)
  expect_true(ck$is_done())
  # including the one at the very top
  expect_true(all(status_of(ck, metas) == "done"))
})

test_that("failure of a task is recorded but does not stop the others", {
  rec <- local_fake_tasks(exit_status = c(depB = 1L, rv_one = 1L))
  ck <- scheduling_checker(n = 2L)
  g <- ck$graph
  for (i in 1:200) {
    ck$step()
    if (ck$is_done()) break
    complete_running(ck, rec)
  }

  expect_true(ck$is_done())
  failed <- ck$failed_tasks()
  expect_length(failed, 3L) # depB and both checks of rv_one
  expect_setequal(
    vapply(failed, function(v) package(v$task[[1]]), character(1L)),
    c("depB", "rv_one")
  )
  # everything else was still carried out
  expect_setequal(
    rec$started,
    igraph::V(g)$name[graph_kinds(g) %in% c("check", "install")]
  )
})

test_that("tasks running when checker is terminated are killed", {
  rec <- local_fake_tasks()
  ck <- scheduling_checker(n = 3L)
  ck$step()
  expect_gt(length(rec$processes), 0L)
  ck$terminate()
  expect_true(all(vapply(rec$processes, function(p) p$killed, logical(1L))))
})

test_that("only checks decide whether checks are done", {
  rec <- local_fake_tasks()
  ck <- scheduling_checker(n = 5L)
  g <- ck$graph
  expect_false(ck$is_done())

  # a graph without checks is done when everything is
  repo <- local_repo(list(depC = list()))
  pkg <- local_source_pkg("pkg", imports = "depC")
  inst <- checker$new(
    plan_local_install(pkg, repos = repo),
    n = 5L, output = withr::local_tempdir(), repos = repo, restore = FALSE
  )
  expect_false(inst$is_done())
  while (!inst$is_done()) {
    inst$step()
    complete_running(inst, rec)
  }
  expect_true(all(
    igraph::vertex_attr(inst$graph, "status") == STATUS$done
  ))
})

test_that("checks which have results are restored and not started again", {
  rec <- local_fake_tasks(instant = TRUE)
  output <- withr::local_tempdir()
  setup <- universe_setup()
  fresh <- scheduling_checker(setup = setup, output = output, restore = FALSE)
  g <- fresh$graph

  # results exist for both checks of rv_one
  done <- graph_nodes(g, "check", "rv_one")
  expect_length(done, 2L)
  for (node in done) {
    dir <- path_check_output(output, node)
    dir.create(dir, recursive = TRUE)
    writeLines("{}", file.path(dir, "result.json"))
  }

  ck <- scheduling_checker(setup = setup, output = output, restore = TRUE)
  expect_true(all(status_of(ck, done) == "done"))
  others <- setdiff(graph_nodes(g, "check"), done)
  expect_true(all(status_of(ck, others) == "pending"))

  # the meta task of the restored checks has nothing left to do
  metas <- graph_nodes(g, "meta")
  rv_one_meta <- metas[vapply(metas, function(m) {
    identical(graph_tasks(g)[[match(m, igraph::V(g)$name)]]$revdep, "rv_one")
  }, logical(1L))]
  expect_identical(status_of(ck, rv_one_meta)[[1]], "done")

  while (!ck$is_done()) ck$step()
  expect_false(any(done %in% rec$started))
  expect_true(all(others %in% rec$started))

  # while without restoring everything is checked again
  rec$started <- character()
  ck2 <- scheduling_checker(setup = setup, output = output, restore = FALSE)
  while (!ck2$is_done()) ck2$step()
  expect_true(all(done %in% rec$started))
})

test_that("previous output is restored, discarded or asked about", {
  dir_with_file <- function() {
    dir <- withr::local_tempdir(.local_envir = parent.frame())
    writeLines("x", file.path(dir, "old"))
    dir
  }

  d <- dir_with_file()
  check_past_output(d, restore = TRUE, ask = FALSE)
  expect_true(file.exists(file.path(d, "old")))

  d <- dir_with_file()
  check_past_output(d, restore = FALSE, ask = FALSE)
  expect_false(dir.exists(d))

  # no decision, and nobody to ask: previous results are not trusted
  d <- dir_with_file()
  check_past_output(d, restore = NA, ask = FALSE)
  expect_false(dir.exists(d))

  d <- dir_with_file()
  testthat::local_mocked_bindings(restore_menu = function() "1")
  check_past_output(d, restore = NA, ask = TRUE)
  expect_true(file.exists(file.path(d, "old")))

  d <- dir_with_file()
  testthat::local_mocked_bindings(restore_menu = function() "2")
  check_past_output(d, restore = NA, ask = TRUE)
  expect_false(dir.exists(d))

  # nothing happens when there is nothing to restore
  expect_silent(check_past_output(file.path(tempdir(), "none"), TRUE, FALSE))
})

test_that("scheduling does not depend on cached task kinds", {
  rec <- local_fake_tasks(instant = TRUE)
  ck <- scheduling_checker()
  # graphs which come from elsewhere (or were built by an older version) do
  # not have them
  ck$graph <- igraph::delete_vertex_attr(ck$graph, "kind")
  expect_null(igraph::vertex_attr(ck$graph, "kind"))

  while (!ck$is_done()) ck$step()
  expect_setequal(
    rec$started,
    igraph::V(ck$graph)$name[graph_kinds(ck$graph) %in% c("check", "install")]
  )
})

test_that("a task removed from the graph after planning is not started", {
  # this is how autovalidateutils drops what must not be installed
  rec <- local_fake_tasks(instant = TRUE)
  ck <- scheduling_checker()
  victim <- graph_nodes(ck$graph, "install", "depC")
  ck$graph <- igraph::delete_vertices(ck$graph, victim)

  while (!ck$is_done()) ck$step()
  expect_false(victim %in% rec$started)
  expect_true(all(status_of(ck, graph_nodes(ck$graph, "check")) == "done"))
})

test_that("plan which cannot be solved is reported, not waited for", {
  rec <- local_fake_tasks(instant = TRUE)
  ck <- scheduling_checker()
  g <- ck$graph

  # make the first dependency never become ready, by making it wait for a task
  # which waits for it
  depC <- graph_nodes(g, "install", "depC")
  depA <- graph_nodes(g, "install", "depA")
  g <- igraph::add_edges(g, c(depC, depA), attr = list(type = DEP$Imports))
  # edge attributes lose their class when edges are added
  igraph::E(g)$type <- DEP[igraph::E(g)$type]
  ck$graph <- g

  expect_error(
    while (!ck$is_done()) ck$step(),
    "unsolved dependency requirements"
  )
})

test_that("cycle of hard dependencies is reported with packages involved", {
  repo <- local_repo(c(
    graph_universe(),
    list(
      tgt = list(imports = "depA"),
      cyc_a = list(imports = "cyc_b"),
      cyc_b = list(imports = "cyc_a"),
      rv_cyc = list(imports = c("tgt", "cyc_a"))
    )
  ))
  tgt <- local_source_pkg("tgt", version = "2.0.0", imports = "depA")
  expect_error(
    scheduling_checker(setup = list(repo = repo, tgt = tgt), revdeps = "rv_cyc"),
    "form a cycle.*[(]cyc_a, cyc_b[)]"
  )
})

test_that("only direct dependencies can be soft, so these cannot form cycles", {
  # a package which is suggested, and suggests the package which checks it
  repo <- local_repo(c(
    graph_universe(),
    list(
      tgt = list(imports = "depA"),
      cyc_a = list(suggests = "cyc_b"),
      cyc_b = list(suggests = "cyc_a"),
      rv_cyc = list(imports = "tgt", suggests = c("cyc_a", "cyc_b"))
    )
  ))
  tgt <- local_source_pkg("tgt", version = "2.0.0", imports = "depA")
  rec <- local_fake_tasks(instant = TRUE)
  ck <- scheduling_checker(
    setup = list(repo = repo, tgt = tgt), revdeps = "rv_cyc"
  )
  expect_valid_task_graph(ck$graph)
  while (!ck$is_done()) ck$step()

  started <- vcapply(rec$started, function(n) {
    package(graph_tasks(ck$graph)[[match(n, igraph::V(ck$graph)$name)]])
  })
  expect_true(all(c("cyc_a", "cyc_b") %in% started))
})
