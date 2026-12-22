# Structure and correctness of task graphs.
#
# Graphs are checked through the properties they must satisfy (see
# `expect_valid_task_graph()`) over many plans, rather than through snapshots.

test_that("reverse dependency task graph is valid and complete", {
  ck <- universe_checker()
  g <- ck$graph
  expect_valid_task_graph(g)

  # every direct reverse dependency, whatever the type of the declaration,
  # and nothing else (indirect and unrelated packages are not checked)
  checks <- graph_nodes(g, "check")
  expect_setequal(
    unique(graph_packages(g)[match(checks, igraph::V(g)$name)]),
    c("rv_one", "rv_double", "rv_mid", "rv_soft", "rv_enh")
  )

  # each of them is checked twice: for development and release version
  expect_length(checks, 2L * 5L)
  for (revdep in c("rv_one", "rv_double", "rv_mid", "rv_soft", "rv_enh")) {
    nodes <- graph_nodes(g, "check", revdep)
    expect_length(nodes, 2L)
    expect_false(anyDuplicated(nodes) > 0)
  }

  # single root which is the only way to reach everything else
  roots <- igraph::V(g)$name[igraph::degree(g, mode = "in") == 0]
  expect_length(roots, 1L)
  expect_s3_class(
    graph_tasks(g)[[match(roots, igraph::V(g)$name)]],
    "rev_dep_dep_meta_task"
  )
  expect_setequal(
    graph_reachable(g, roots),
    setdiff(igraph::V(g)$name, roots)
  )
})

test_that("each reverse dependency has a development and a release check", {
  g <- universe_checker()$graph
  metas <- graph_nodes(g, "meta")
  tasks <- graph_tasks(g)

  per_revdep <- metas[vlapply(
    tasks[match(metas, igraph::V(g)$name)],
    inherits,
    "rev_dep_check_meta_task"
  )]
  expect_length(per_revdep, 5L)

  for (meta in per_revdep) {
    children <- igraph::neighbors(g, meta, mode = "out")
    seeds <- vcapply(children$task, function(t) t$seed)
    expect_identical(sort(seeds), c("dev", "release"))
  }
})

test_that("graphs of limited plans are valid and share names with the full one", {
  setup <- universe_setup()
  full <- universe_checker(setup = setup)$graph
  limited <- universe_checker(
    setup = setup, revdeps = c("rv_soft", "rv_double")
  )$graph
  expect_valid_task_graph(limited)

  checked <- unique(graph_packages(limited)[
    match(graph_nodes(limited, "check"), igraph::V(limited)$name)
  ])
  expect_setequal(checked, c("rv_soft", "rv_double"))

  # nothing which is not needed is planned...
  expect_lt(length(igraph::V(limited)), length(igraph::V(full)))
  expect_false("rv_one" %in% graph_packages(limited))

  # ...while all of it is the same task as in the full plan
  expect_true(all(igraph::V(limited)$name %in% igraph::V(full)$name))
})

test_that("task graph is valid for any allowed dependency types", {
  specs <- list(
    TRUE, "all", "hard", "soft", "Imports", "LinkingTo", "Suggests",
    "Enhances", c("Imports", "Suggests"), c("Depends", "LinkingTo"), FALSE
  )

  for (spec in specs) {
    label <- paste(format(spec), collapse = "+")
    g <- universe_checker(dependencies = spec)$graph
    expect_valid_task_graph(g, label)

    # The package under test is installed from source exactly once for the
    # development checks and exactly once as a release, whatever is allowed.
    tgt <- graph_nodes(g, "install", "tgt")
    expect_length(tgt, 2L)
    expect_identical(
      sort(unname(vlapply(tgt, is_local_install, g = g))),
      c(FALSE, TRUE),
      label = label
    )
    expect_true(all(vcapply(tgt, install_lib_kind, g = g) == "isolated"))
  }
})

test_that("dependency types allowed limit what is installed, not what is checked", {
  installs <- function(spec) {
    g <- universe_checker(dependencies = spec)$graph
    sort(unique(graph_packages(g)[graph_kinds(g) == "install"]))
  }

  # rv_double suggests depC, rv_one imports depA (-> depB -> depC)
  expect_setequal(installs("Suggests"), c("tgt", "depC"))
  expect_setequal(installs(FALSE), "tgt")
  expect_setequal(installs("hard"), c("tgt", "depA", "depB", "depC"))
  expect_true(all(installs("hard") %in% installs(TRUE)))
  expect_true(all(installs("Imports") %in% installs("hard")))
})

test_that("dependency declared under several types is a single dependency", {
  g <- universe_checker()$graph

  # rv_double imports and links to tgt, which is one dependency
  for (node in graph_nodes(g, "check", "rv_double")) {
    edges <- graph_edges(g)
    out <- edges[edges$from == node, ]
    tgt_edges <- out[
      graph_packages(g)[match(out$to, igraph::V(g)$name)] == "tgt",
    ]
    expect_identical(NROW(tgt_edges), 1L)
  }

  # also when only the weaker declaration is allowed
  g_soft <- universe_checker(dependencies = "LinkingTo")$graph
  expect_valid_task_graph(g_soft)
})

test_that("vertices are named after the task they hold", {
  g <- universe_checker()$graph
  tasks <- graph_tasks(g)

  expect_identical(igraph::V(g)$name, vcapply(tasks, as_vertex_name))

  # development and release version of the package are never the same task
  tgt <- graph_nodes(g, "install", "tgt")
  expect_false(tgt[[1]] == tgt[[2]])

  # names do not depend on the plan, but on the task only
  setup <- universe_setup()
  g1 <- universe_checker(setup = setup)$graph
  g2 <- universe_checker(setup = setup)$graph
  expect_setequal(igraph::V(g2)$name, igraph::V(g1)$name)
})

test_that("task graph can be planned for local checks and installs", {
  repo <- local_repo(graph_universe())
  a <- local_source_pkg("pkg_a", imports = "depA", suggests = "depC")
  b <- local_source_pkg("pkg_b", imports = c("depB", "pkg_a"))

  g <- task_graph(
    plan_local_checks(c(a, "rv_one"), repos = repo),
    repos = repo
  )
  expect_valid_task_graph(g)
  expect_setequal(
    graph_packages(g)[graph_kinds(g) == "check"],
    c("pkg_a", "rv_one")
  )
  roots <- igraph::V(g)$name[igraph::degree(g, mode = "in") == 0]
  expect_s3_class(
    graph_tasks(g)[[match(roots, igraph::V(g)$name)]],
    "local_check_meta_task"
  )

  g_install <- task_graph(plan_local_install(a, repos = repo), repos = repo)
  expect_valid_task_graph(g_install)
  expect_length(graph_nodes(g_install, "check"), 0L)
  expect_true("pkg_a" %in% graph_packages(g_install))
  expect_true(all(
    c("depA", "depB", "depC") %in% graph_packages(g_install)
  ))
  # the installed package is the local one
  expect_true(is_local_install(
    g_install,
    graph_nodes(g_install, "install", "pkg_a")
  ))
})

test_that("only meta tasks can be roots of a graph", {
  g <- universe_checker()$graph

  # removing the way to a task makes it an orphan which is dropped
  to_tgt <- graph_nodes(g, "install", "depC")
  cut <- g
  cut <- igraph::delete_edges(
    cut,
    which(graph_edges(cut)$to == to_tgt)
  )
  expect_true(to_tgt %in% names(
    igraph::V(cut)[igraph::degree(cut, mode = "in") == 0]
  ))

  cleaned <- task_graph_removed_orphaned(cut)
  expect_false(to_tgt %in% igraph::V(cleaned)$name)
  # meta tasks are the roots and have to stay, even if they have no children
  expect_true(any(graph_kinds(cleaned) == "meta"))
})

test_that("sorting puts strong dependencies before the tasks which need them", {
  # Sorting prioritises tasks, it does not decide when a task can start (that
  # is up to the readiness of the dependencies). What it promises is that,
  # whatever the shape of the graph, a strong dependency is never positioned
  # after the task which depends on it. Checked on random acyclic graphs
  # with both strong and soft dependencies and a few checks.
  set.seed(42)
  for (i in 1:25) {
    n <- sample(6:25, 1)
    pkgs <- paste0("p", seq_len(n))
    # edges go from a lower to a higher index only, which makes it acyclic
    pairs <- t(utils::combn(n, 2))
    pairs <- pairs[stats::runif(nrow(pairs)) < 0.2, , drop = FALSE]
    skip_if(nrow(pairs) == 0L)
    tasks <- lapply(seq_len(n), function(k) {
      if (k <= 3L) {
        check_task(origin = pkg_origin(package = pkgs[[k]]))
      } else {
        install_task(origin = pkg_origin(package = pkgs[[k]]))
      }
    })
    # "from depends on to": dependencies are the packages with higher index
    g <- igraph::graph_from_data_frame(
      data.frame(from = pkgs[pairs[, 1]], to = pkgs[pairs[, 2]]),
      vertices = data.frame(name = pkgs)
    )
    igraph::V(g)$task <- tasks
    igraph::E(g)$type <- sample(
      c("Imports", "Depends", "Suggests", "LinkingTo"),
      nrow(pairs),
      replace = TRUE
    )

    sorted <- task_graph_sort(g)
    id <- function(x) match(x, igraph::V(sorted)$name)
    e <- igraph::as_data_frame(sorted, "edges")
    strong <- e$type %in% names(DEP_STRONG)
    expect_true(
      all(id(e$to[strong]) < id(e$from[strong])),
      label = sprintf("random graph %d", i)
    )
    # nothing is lost
    expect_setequal(igraph::V(sorted)$name, igraph::V(g)$name)
    expect_equal(igraph::ecount(sorted), igraph::ecount(g))
  }
})

test_that("order of the reverse dependencies follows the plan", {
  setup <- universe_setup()
  g <- universe_checker(setup = setup)$graph
  checks <- graph_nodes(g, "check")
  packages <- graph_packages(g)[match(checks, igraph::V(g)$name)]

  # the order in which the checks are scheduled is stable between plans
  g2 <- universe_checker(setup = setup)$graph
  checks2 <- graph_nodes(g2, "check")
  expect_identical(
    graph_packages(g2)[match(checks2, igraph::V(g2)$name)],
    packages
  )
})

test_that("graph_dedup_attrs consolidates attributes of united graphs", {
  g1 <- igraph::make_graph(c("a", "b", "b", "c"), directed = TRUE)
  igraph::V(g1)$colour <- c("red", NA, "blue")
  igraph::E(g1)$weight <- c(1, NA)
  g2 <- igraph::make_graph(c("b", "c", "c", "d"), directed = TRUE)
  igraph::V(g2)$colour <- c("green", "yellow", "pink")
  igraph::E(g2)$weight <- c(5, 7)
  class(g1) <- c("task_graph", class(g1))

  united <- suppressWarnings(igraph::union(g1, g2))
  expect_true(any(grepl("_\\d+$", names(igraph::vertex_attr(united)))))

  out <- graph_dedup_attrs(united)
  expect_false(any(grepl("_\\d+$", names(igraph::vertex_attr(out)))))
  expect_false(any(grepl("_\\d+$", names(igraph::edge_attr(out)))))
  expect_identical(class(out), class(united))
  expect_setequal(igraph::V(out)$name, c("a", "b", "c", "d"))

  # first non-missing value wins, in the order of the graphs
  colour <- stats::setNames(igraph::V(out)$colour, igraph::V(out)$name)
  expect_identical(colour[["a"]], "red")
  expect_identical(colour[["b"]], "green")
  expect_identical(colour[["c"]], "blue")
  expect_identical(colour[["d"]], "pink")

  weight <- stats::setNames(
    igraph::E(out)$weight,
    paste(graph_edges(out)$from, graph_edges(out)$to)
  )
  expect_identical(weight[["a b"]], 1)
  expect_identical(weight[["b c"]], 5)
  expect_identical(weight[["c d"]], 7)

  # nothing to do for a graph which was not united
  expect_identical(graph_dedup_attrs(g2), g2)
})

test_that("sequence and star graphs have expected shape", {
  tasks <- lapply(c("a", "b", "c"), function(p) {
    install_task(origin = pkg_origin(package = p))
  })

  s <- sequence_graph(task = tasks)
  expect_equal(igraph::ecount(s), 2)
  expect_identical(igraph::V(s)$name, vcapply(tasks, as_vertex_name))
  e <- graph_edges(s)
  expect_identical(e$from, igraph::V(s)$name[1:2])
  expect_identical(e$to, igraph::V(s)$name[2:3])

  st <- star_graph(task = tasks)
  e <- graph_edges(st)
  expect_identical(e$from, rep(igraph::V(st)$name[[1]], 2L))
  expect_identical(e$to, igraph::V(st)$name[2:3])

  # extra edge attributes are attached in the same order
  st2 <- star_graph(task = tasks, edge_attrs = list(type = c("x", "y")))
  expect_identical(graph_edges(st2)$type, c("x", "y"))
})

test_that("cycle which nothing leads to anymore is removed", {
  tasks <- list(
    meta_task(origin = NULL, .subclass = "local_check"),
    install_task(origin = pkg_origin(package = "a")),
    install_task(origin = pkg_origin(package = "x")),
    install_task(origin = pkg_origin(package = "y")),
    install_task(origin = pkg_origin(package = "z"))
  )
  # root -> a, whereas x and y need each other, and z, which is needed
  # by x only
  g <- igraph::graph_from_data_frame(
    data.frame(from = c("r", "x", "y", "x"), to = c("a", "y", "x", "z")),
    vertices = data.frame(name = c("r", "a", "x", "y", "z"))
  )
  igraph::V(g)$task <- tasks

  out <- task_graph_removed_orphaned(g)
  expect_setequal(igraph::V(out)$name, c("r", "a"))

  # what is reachable stays, whatever the shape
  g2 <- igraph::add_edges(g, c("a", "x"))
  expect_setequal(
    igraph::V(task_graph_removed_orphaned(g2))$name,
    c("r", "a", "x", "y", "z")
  )
})

test_that("packages built against a package in a named level share its level", {
  level <- lib_path_isolated(name = "dev-12345678")
  pin <- install_task(
    origin = pkg_origin(package = "tgt", version = package_version("2.0")),
    lib = level
  )
  task <- function(p) install_task(origin = pkg_origin(package = p))
  pkgs <- c("tgt", "dep_x", "dep_y", "soft", "other", "below")
  # dep_y -> dep_x -> tgt, other -> below, soft is only suggested by tgt
  g <- igraph::graph_from_data_frame(
    data.frame(
      from = c("dep_y", "dep_x", "other", "tgt", "dep_x"),
      to = c("dep_x", "tgt", "below", "soft", "below"),
      type = c("Imports", "LinkingTo", "Imports", "Suggests", "Imports")
    ),
    vertices = data.frame(name = pkgs)
  )
  igraph::V(g)$task <- lapply(pkgs, task)
  igraph::E(g)$type <- DEP[igraph::E(g)$type]

  tasks <- inherit_isolation_level(g, list(pin))
  lib_name <- function(p) tasks[[match(p, pkgs)]]$lib$name
  expect_identical(lib_name("dep_x"), "dev-12345678")
  expect_identical(lib_name("dep_y"), "dev-12345678")
  # not the package itself (it comes with its own task), nor anything else
  expect_null(lib_name("other"))
  expect_null(lib_name("below"))
  expect_null(lib_name("soft"))
  # the rest is untouched
  expect_identical(tasks[[match("other", pkgs)]], igraph::V(g)$task[[5]])

  # packages without name are their own level, so there is nothing to share
  plain <- install_task(
    origin = pkg_origin(package = "tgt"), lib = lib_path_isolated()
  )
  expect_identical(
    inherit_isolation_level(g, list(plain)),
    igraph::vertex_attr(g, "task")
  )

  # a dependency which is only soft does not make it built against
  g_soft <- g
  igraph::E(g_soft)$type <- DEP[rep("Suggests", igraph::ecount(g))]
  soft_tasks <- inherit_isolation_level(g_soft, list(pin))
  expect_null(soft_tasks[[match("dep_x", pkgs)]]$lib$name)
})

test_that("check of a package and its installation are separate tasks", {
  # rv_loop is checked, and also has to be installed for qq, which it suggests
  # and which imports it. The check and the installation are the same package,
  # so they stay apart only thanks to the root of the check being marked.
  setup <- universe_setup(extra = list(
    rv_loop = list(imports = "tgt", suggests = "qq"),
    qq = list(imports = "rv_loop")
  ))
  rec <- local_fake_tasks(instant = TRUE)
  ck <- universe_checker(setup = setup, revdeps = "rv_loop")
  g <- ck$graph
  expect_valid_task_graph(g)

  expect_length(graph_nodes(g, "check", "rv_loop"), 2L)
  expect_length(graph_nodes(g, "install", "rv_loop"), 1L)
  expect_length(graph_nodes(g, "install", "qq"), 1L)

  # qq waits for the installation of rv_loop, not for its check
  qq <- graph_nodes(g, "install", "qq")
  needs <- igraph::neighbors(g, qq, mode = "out")$name
  expect_true(graph_nodes(g, "install", "rv_loop") %in% needs)
  expect_false(any(graph_nodes(g, "check", "rv_loop") %in% needs))

  while (!ck$is_done()) ck$step()
  expect_true(ck$is_done())
})
