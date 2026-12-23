test_that("pkg_dependencies resolves the closure from a database", {
  db <- matrix(
    c(
      # Package, Depends, Imports, LinkingTo, Suggests, Enhances
      "a", NA, "b (>= 1.0), c, R6", NA, "s", NA,
      "b", NA, "c", NA, NA, NA,
      "c", NA, NA, NA, NA, NA,
      "s", NA, "c", NA, NA, NA
    ),
    ncol = 6,
    byrow = TRUE,
    dimnames = list(
      c("a", "b", "c", "s"),
      c("Package", "Depends", "Imports", "LinkingTo", "Suggests", "Enhances")
    )
  )

  deps <- pkg_dependencies("a", db = db)
  expect_identical(
    deps[deps$package == "a", "name"],
    c("b", "c", "R6", "s")
  )
  # each package is expanded only once, even if reachable in many ways
  expect_identical(sum(deps$package == "c"), 0L)
  expect_identical(sum(deps$package == "b"), 1L)
  expect_identical(sum(deps$package == "s"), 1L)
  expect_identical(deps$op[deps$name == "b"], ">=")
  expect_identical(
    as.character(deps$version[[which(deps$name == "b")]]),
    "1.0"
  )
  expect_true(all(is.na(deps$version[[which(deps$name == "c")[[1]]]])))

  # soft dependencies are not followed for indirect dependencies
  expect_identical(
    deps[deps$package == "s", "name"],
    "c"
  )
  expect_identical(NROW(pkg_dependencies("a", dependencies = FALSE, db = db)), 0L)
})

test_that("available_packages_row finds the first row of a package", {
  db <- matrix(
    c("a", "b", "a", "1", "2", "3"),
    ncol = 2,
    dimnames = list(c("a", "b", "a"), c("Package", "Version"))
  )
  expect_identical(available_packages_row(db, c("a", "b", "zzz")), c(1L, 2L, NA))
  # a different database is not served from the lookup of the previous one
  db2 <- db[c(2, 3), ]
  expect_identical(available_packages_row(db2, "a"), 2L)
})

test_that("vertex names keep the format they had when built with cli", {
  origin <- pkg_origin(package = "my.pkg", version = package_version("1.0"))
  task <- install_task(origin = origin)
  expect_match(as_vertex_name(task), "^[0-9a-f]{12}-install-my\\.pkg$")
  expect_match(
    as_vertex_name(check_task(origin = origin)),
    "^[0-9a-f]{12}-check-my\\.pkg$"
  )
  expect_match(
    as_vertex_name(meta_task(
      origin = origin, revdep = "other", .subclass = "rev_dep_check"
    )),
    "^[0-9a-f]{12}-meta-revdep-other-of-my\\.pkg$"
  )
  expect_match(
    as_vertex_name(meta_task(origin = origin, .subclass = "rev_dep_dep")),
    "^[0-9a-f]{12}-meta-revdeps-of-my\\.pkg$"
  )
  expect_match(
    as_vertex_name(meta_task(origin = NULL, .subclass = "local_check")),
    "^[0-9a-f]{12}-meta-checks$"
  )
})

test_that("deduplicate_task_graph keeps the lowest id child of each package", {
  # `a` depends on two tasks of the package `p`, `b` on a single one
  tasks <- list(
    install_task(origin = pkg_origin(package = "a")),
    install_task(origin = pkg_origin(package = "p", version = "1")),
    install_task(origin = pkg_origin(package = "p", version = "2")),
    install_task(origin = pkg_origin(package = "b"))
  )
  g <- igraph::make_graph(c(1, 2, 1, 3, 4, 3), directed = TRUE)
  igraph::V(g)$task <- tasks

  out <- deduplicate_task_graph(g)
  expect_identical(
    igraph::as_edgelist(out, names = FALSE)[, 2],
    c(2, 3)
  )
  expect_identical(igraph::ecount(deduplicate_task_graph(igraph::make_empty_graph(2))), 0)
})

test_that("deduplicate_task_graph detaches all parallel edges of a duplicate", {
  tasks <- list(
    install_task(origin = pkg_origin(package = "a")),
    install_task(origin = pkg_origin(package = "p", version = "1")),
    install_task(origin = pkg_origin(package = "p", version = "2"))
  )
  # the dependency on the second `p` is declared under two types
  g <- igraph::make_graph(c(1, 2, 1, 3, 1, 3), directed = TRUE)
  igraph::V(g)$task <- tasks
  igraph::E(g)$type <- c("Depends", "Imports", "LinkingTo")

  out <- deduplicate_task_graph(g)
  expect_identical(igraph::as_edgelist(out, names = FALSE)[, 2], 2)
  expect_false(any(igraph::which_multiple(out)))
})

test_that("pkg_dependencies keeps a single, the strongest, declaration", {
  db <- matrix(
    c(
      "a", NA, "b, c", "b", "c, d", NA,
      "b", NA, NA, NA, NA, NA,
      "c", NA, NA, NA, NA, NA,
      "d", NA, NA, NA, NA, NA
    ),
    ncol = 6,
    byrow = TRUE,
    dimnames = list(
      c("a", "b", "c", "d"),
      c("Package", "Depends", "Imports", "LinkingTo", "Suggests", "Enhances")
    )
  )

  deps <- pkg_dependencies("a", db = db)
  expect_false(anyDuplicated(paste(deps$package, deps$name)) > 0)
  expect_identical(as.character(deps$type[deps$name == "b"]), "Imports")
  # soft declaration of a hard dependency is not the one which is kept
  expect_identical(as.character(deps$type[deps$name == "c"]), "Imports")
  expect_identical(as.character(deps$type[deps$name == "d"]), "Suggests")
  expect_identical(deps$name, c("b", "c", "d"))

  # a package passed twice is expanded once
  expect_identical(
    NROW(pkg_dependencies(c("a", "a"), db = db)),
    NROW(deps)
  )
})

test_that("task_graph_update_ready marks only tasks with satisfied dependencies", {
  tasks <- list(
    install_task(origin = pkg_origin(package = "root")),
    install_task(origin = pkg_origin(package = "mid")),
    install_task(origin = pkg_origin(package = "leaf"))
  )
  g <- igraph::make_graph(c(1, 2, 2, 3), directed = TRUE)
  igraph::V(g)$task <- tasks
  igraph::V(g)$status <- STATUS$pending
  igraph::E(g)$type <- DEP$Imports

  g <- task_graph_update_ready(g)
  expect_true(igraph::V(g)$status[[3]] == STATUS$ready)
  expect_true(all(igraph::V(g)$status[1:2] == STATUS$pending))

  igraph::V(g)$status[[3]] <- STATUS$done
  g <- task_graph_update_ready(g)
  expect_true(igraph::V(g)$status[[2]] == STATUS$ready)
  expect_true(igraph::V(g)$status[[1]] == STATUS$pending)
})

test_that("declarations are reduced after dependency types were restricted", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "Package: loc", "Version: 1.0.0", "Title: T", "Description: D.",
      "License: GPL-3", "Imports: dep", "LinkingTo: dep", "Suggests: dep, sug",
      "Enhances: enh"
    ),
    file.path(dir, "DESCRIPTION")
  )
  empty <- matrix(
    NA_character_, nrow = 3, ncol = 6,
    dimnames = list(
      c("dep", "sug", "enh"),
      c("Package", "Depends", "Imports", "LinkingTo", "Suggests", "Enhances")
    )
  )
  type_of <- function(spec, pkg = "dep") {
    deps <- pkg_deps(pkg_origin_local(dir), dependencies = spec, db = empty)
    deps <- deps[deps$depth == "direct" & deps$name == pkg, ]
    as.character(deps$type)
  }

  expect_identical(type_of(TRUE), "Imports")
  expect_identical(type_of("all"), "Imports")
  expect_identical(type_of("Suggests"), "Suggests")
  expect_identical(type_of("soft"), "Suggests")
  expect_identical(type_of("LinkingTo"), "LinkingTo")
  expect_identical(type_of(c("LinkingTo", "Suggests")), "LinkingTo")
  expect_identical(type_of("Imports", "sug"), character(0))
  expect_identical(type_of("Enhances", "enh"), "Enhances")
  # Enhances is not part of the default set
  expect_identical(type_of(TRUE, "enh"), character(0))
})

test_that("dependency found as direct and indirect one is a single dependency", {
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "Package: loc", "Version: 1.0.0", "Title: T", "Description: D.",
      "License: GPL-3", "Imports: dep", "Suggests: rv"
    ),
    file.path(dir, "DESCRIPTION")
  )
  db <- matrix(
    c(
      "dep", NA, NA, NA, NA, NA,
      "rv", NA, "loc, dep", NA, NA, NA
    ),
    ncol = 6, byrow = TRUE,
    dimnames = list(
      c("dep", "rv"),
      c("Package", "Depends", "Imports", "LinkingTo", "Suggests", "Enhances")
    )
  )

  # `rv` suggested by the package depends on it, which leads back to its
  # dependency `dep`
  deps <- pkg_deps(pkg_origin_local(dir), dependencies = TRUE, db = db)
  expect_false(anyDuplicated(paste(deps$package, deps$name)) > 0)
  expect_identical(deps$depth[deps$package == "loc" & deps$name == "dep"], "direct")
  expect_true(all(c("rv", "dep") %in% deps$name))
})
