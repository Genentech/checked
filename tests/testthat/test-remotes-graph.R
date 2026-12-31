# Remotes as a part of a task graph. Engine agnostic, offline.

single_task_graph <- function(path) {
  t <- install_task(pkg_origin_local(path))
  task_graph_class(igraph::graph_from_data_frame(
    data.frame(from = character(), to = character()),
    vertices = vertex_df(name = as_vertex_name(t), task = list(t))
  ))
}

test_that("remotes_permitted reflects the add_remotes option", {
  withr::local_options(list(checked.add_remotes = TRUE))
  expect_true(remotes_permitted())

  withr::local_options(list(checked.add_remotes = FALSE))
  expect_false(remotes_permitted())
})

test_that("remotes are added to the graph as dependencies of the package", {
  fx <- local_remote_fixtures()
  repo <- local_repo(list(depA = list()))
  withr::local_options(repos = c(CRAN = repo))
  path <- local_consumer(paste0("local::", fx$dir), imports = "depA")

  g <- remotes_graph(single_task_graph(path))

  expect_true("depA" %in% graph_packages(g))
  expect_true("consumer" %in% graph_packages(g))
  edges <- graph_edges(g)
  pkgs <- stats::setNames(graph_packages(g), igraph::V(g)$name)
  from <- unname(pkgs[edges$from])
  to <- unname(pkgs[edges$to])
  expect_true(any(from == "consumer" & to == "depA"))
  expect_identical(
    edges$type[from == "consumer" & to == "depA"],
    as.character(as.integer(DEP$Imports))
  )
})

test_that("added tasks install the remote from its acquired source", {
  fx <- local_remote_fixtures()
  repo <- local_repo(list(depA = list()))
  withr::local_options(repos = c(CRAN = repo))
  path <- local_consumer(paste0("local::", fx$dir), imports = "depA")

  g <- remotes_graph(single_task_graph(path))
  tasks <- graph_tasks(g)
  remote_task <- tasks[[which(graph_packages(g) == "depA")]]

  expect_s3_class(remote_task$origin, "pkg_origin_remote")
  expect_package_source(
    install_params(remote_task$origin)$package,
    "depA",
    "0.1.0"
  )
})

test_that("remotes of remotes are added transitively", {
  fx <- local_remote_fixtures()
  repo <- local_repo(list(depA = list(), middle = list(imports = "depA")))
  withr::local_options(repos = c(CRAN = repo))
  middle <- local_consumer(
    paste0("local::", fx$dir),
    package = "middle",
    imports = "depA"
  )
  top <- local_consumer(paste0("local::", middle), imports = "middle")

  g <- remotes_graph(single_task_graph(top))

  expect_setequal(graph_packages(g), c("consumer", "middle", "depA"))
})

test_that("a remote which is not declared as a dependency is ignored", {
  fx <- local_remote_fixtures()
  repo <- local_repo(list(depA = list()))
  withr::local_options(repos = c(CRAN = repo))
  path <- local_consumer(paste0("local::", fx$dir), imports = "other")

  g <- remotes_graph(single_task_graph(path))

  expect_identical(graph_packages(g), "consumer")
})

test_that("only requested dependency types of remotes are added", {
  fx <- local_remote_fixtures()
  repo <- local_repo(list(depA = list(), depN = list()))
  withr::local_options(repos = c(CRAN = repo))
  path <- local_consumer(
    c(paste0("local::", fx$dir), paste0("local::", fx$mismatched)),
    imports = "depA",
    suggests = "depN"
  )

  hard <- remotes_graph(single_task_graph(path), dependencies = "hard")
  all <- remotes_graph(single_task_graph(path), dependencies = TRUE)
  soft <- remotes_graph(single_task_graph(path), dependencies = "Suggests")

  expect_setequal(graph_packages(hard), c("consumer", "depA"))
  expect_setequal(graph_packages(all), c("consumer", "depA", "depN"))
  expect_setequal(graph_packages(soft), c("consumer", "depN"))
})

test_that("tasks which are not install or check tasks have no remotes", {
  expect_equal(igraph::gorder(remotes_graph(task())), 0L)
})

test_that("the same remote required twice yields one task", {
  fx <- local_remote_fixtures()
  repo <- local_repo(list(depA = list(), middle = list(imports = "depA")))
  withr::local_options(repos = c(CRAN = repo))
  middle <- local_consumer(
    paste0("local::", fx$dir),
    package = "middle",
    imports = "depA"
  )
  top <- local_consumer(
    c(paste0("local::", middle), paste0("local::", fx$dir)),
    imports = c("middle", "depA")
  )

  g <- remotes_graph(single_task_graph(top))

  expect_identical(sum(graph_packages(g) == "depA"), 1L)
})
