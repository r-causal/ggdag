# The time-ordered layout clears its nodes of the edges as they will be drawn,
# so it has to know the edge type and the engine that draw them. A quick
# plotter that lays a DAG out itself hands the layout the `edge_type` and
# `edge_engine` it was given, so an argument and the matching option lay the
# DAG out the same way.

# One row per node of the data `plot` was built with, ordered by name.
plotted_node_coordinates <- function(plot) {
  data <- as.data.frame(plot$data)
  coords <- unique(data.frame(
    name = as.character(data$name),
    x = as.numeric(data$x),
    y = as.numeric(data$y)
  ))
  coords <- coords[order(coords$name, coords$x, coords$y), ]
  rownames(coords) <- NULL
  coords
}

# A confounder triangle. Its z -> y edge spans two time points, so the layout
# moves x clear of the straight chord to one side and clear of the drawn arc to
# the other.
confounder_dag <- function() {
  dagify(y ~ x + z, x ~ z, exposure = "x", outcome = "y")
}

# `plotter(...)` with the edge settings in `edge_args` passed as arguments, and
# again with them set as options, must give the same node coordinates.
expect_argument_matches_option <- function(plotter, args, edge_args, what) {
  local_ggdag_option_state()
  by_argument <- plotted_node_coordinates(
    rlang::exec(plotter, !!!args, !!!edge_args)
  )

  do.call(ggdag_options_set, edge_args)
  by_option <- plotted_node_coordinates(rlang::exec(plotter, !!!args))

  expect_equal(by_argument, by_option, label = paste(what, "by argument"))
}

test_that("the option moves the nodes, so the comparisons below test something", {
  skip_if_slow()
  local_ggdag_option_state()
  ggdag_options_reset()
  straight <- plotted_node_coordinates(ggdag(confounder_dag()))

  ggdag_options_set(edge_type = "arc")
  arcs <- plotted_node_coordinates(ggdag(confounder_dag()))
  expect_false(isTRUE(all.equal(straight, arcs)))

  ggdag_options_set(edge_engine = "ggarrow")
  ggarrow_arcs <- plotted_node_coordinates(ggdag(confounder_dag()))
  expect_false(isTRUE(all.equal(arcs, ggarrow_arcs)))
})

test_that("ggdag() lays a DAG out for the edge type and engine it is given", {
  skip_if_slow()
  local_ggdag_option_state()
  ggdag_options_reset()

  expect_argument_matches_option(
    ggdag,
    list(confounder_dag()),
    list(edge_type = "arc"),
    "ggdag(edge_type = \"arc\")"
  )

  ggdag_options_set(edge_type = "arc")
  expect_argument_matches_option(
    ggdag,
    list(confounder_dag()),
    list(edge_engine = "ggarrow"),
    "ggdag(edge_engine = \"ggarrow\")"
  )
})

test_that("the quick plotters lay a DAG out for the edge type they are given", {
  skip_if_slow()
  local_ggdag_option_state()
  ggdag_options_reset()
  dag <- confounder_dag()

  plotters <- list(
    ggdag_status = list(dag),
    ggdag_canonical = list(dag),
    ggdag_parents = list(dag, "y"),
    ggdag_children = list(dag, "z"),
    ggdag_ancestors = list(dag, "y"),
    ggdag_descendants = list(dag, "z"),
    ggdag_markov_blanket = list(dag, "x"),
    ggdag_adjacent = list(dag, "x"),
    ggdag_collider = list(dag),
    ggdag_exogenous = list(dag),
    ggdag_instrumental = list(dag),
    ggdag_dconnected = list(dag),
    ggdag_dseparated = list(dag),
    ggdag_drelationship = list(dag),
    ggdag_equivalent_dags = list(dag),
    ggdag_adjust = list(dag, "z"),
    ggdag_paths = list(dag)
  )

  for (name in names(plotters)) {
    expect_argument_matches_option(
      get(name, envir = asNamespace("ggdag")),
      plotters[[name]],
      list(edge_type = "arc"),
      paste0(name, "(edge_type = \"arc\")")
    )
  }
})

test_that("the quick plotters lay a DAG out for the edge engine they are given", {
  skip_if_slow()
  local_ggdag_option_state()
  ggdag_options_reset()
  ggdag_options_set(edge_type = "arc")
  dag <- confounder_dag()

  plotters <- list(
    ggdag_adjust = list(dag, "z"),
    ggdag_adjustment_set = list(dag),
    ggdag_equivalent_class = list(dag),
    ggdag_equivalent_dags = list(dag),
    ggdag_paths = list(dag),
    ggdag_paths_fan = list(dag)
  )

  for (name in names(plotters)) {
    expect_argument_matches_option(
      get(name, envir = asNamespace("ggdag")),
      plotters[[name]],
      list(edge_engine = "ggarrow"),
      paste0(name, "(edge_engine = \"ggarrow\")")
    )
  }
})

test_that("a DAG tidied beforehand keeps the layout the options gave it", {
  local_ggdag_option_state()
  ggdag_options_reset()
  tidied <- tidy_dagitty(confounder_dag())

  expect_equal(
    plotted_node_coordinates(ggdag(tidied, edge_type = "arc")),
    plotted_node_coordinates(ggdag(tidied))
  )
})

test_that("a DAG tidied inside the call is laid out for the plot's edges", {
  skip_if_slow()
  local_ggdag_option_state()
  ggdag_options_reset()
  dag <- confounder_dag()

  # The DAG is tidied only when the plotter first reads it, after the
  # plotter has handed the layout its edge arguments, so the layout clears
  # the arcs this plot draws, just as it does for an untidied DAG
  expect_equal(
    plotted_node_coordinates(ggdag(tidy_dagitty(dag), edge_type = "arc")),
    plotted_node_coordinates(ggdag(dag, edge_type = "arc"))
  )

  by_argument <- dag_saturate(dag) |> ggdag(edge_type = "arc")
  ggdag_options_set(edge_type = "arc")
  by_option <- dag_saturate(dag) |> ggdag()
  expect_equal(
    plotted_node_coordinates(by_argument),
    plotted_node_coordinates(by_option)
  )

  # while a DAG tidied beforehand keeps the layout it was given then
  ggdag_options_reset()
  tidied <- tidy_dagitty(dag)
  expect_false(isTRUE(all.equal(
    plotted_node_coordinates(ggdag(tidied, edge_type = "arc")),
    plotted_node_coordinates(ggdag(tidy_dagitty(dag), edge_type = "arc"))
  )))
})

# A bidirected edge between two time points a node sits between, so the arc
# drawn for it decides where that node goes.
spanning_bidirected_dag <- function() {
  dagify(y ~ x + z, x ~ z, z ~ ~y)
}

test_that("ggdag_classic() lays a DAG out for the ggraph edges it draws", {
  skip_if_slow()
  local_ggdag_option_state()
  ggdag_options_reset()
  dag <- spanning_bidirected_dag()
  drawn <- plotted_node_coordinates(ggdag_classic(dag))

  # the options move the nodes of this DAG, so the comparisons test something
  ggdag_options_set(edge_engine = "ggarrow")
  expect_false(isTRUE(all.equal(drawn, plotted_node_coordinates(ggdag(dag)))))

  # ggdag_classic() draws ggraph links and arcs whatever the options say
  expect_equal(plotted_node_coordinates(ggdag_classic(dag)), drawn)
  ggdag_options_set(edge_engine = "ggraph", edge_type = "arc")
  expect_equal(plotted_node_coordinates(ggdag_classic(dag)), drawn)
})

test_that("plotters that draw only links and arcs lay a DAG out for them", {
  skip_if_slow()
  local_ggdag_option_state()
  dag <- confounder_dag()

  plotters <- list(
    ggdag_adjustment_set = list(dag),
    ggdag_equivalent_class = list(dag),
    ggdag_paths_fan = list(dag)
  )

  for (engine in c("ggraph", "ggarrow")) {
    for (name in names(plotters)) {
      plotter <- get(name, envir = asNamespace("ggdag"))
      ggdag_options_reset()
      ggdag_options_set(edge_engine = engine)
      drawn <- plotted_node_coordinates(rlang::exec(
        plotter,
        !!!plotters[[name]]
      ))

      # these plotters take no edge type: they draw links and arcs, so the
      # edge type option has no say in their layout
      ggdag_options_set(edge_type = "arc")
      expect_equal(
        plotted_node_coordinates(rlang::exec(plotter, !!!plotters[[name]])),
        drawn,
        label = paste0(name, "() under edge_type = \"arc\" with ", engine)
      )
    }
  }
})

test_that("an edge type or engine the geoms reject is still theirs to reject", {
  local_ggdag_option_state()
  ggdag_options_reset()

  expect_error(ggdag(confounder_dag(), edge_type = "curly"), "should be one of")
  expect_error(
    ggdag(confounder_dag(), edge_engine = "grid"),
    "should be one of"
  )
  # and the layout of the next plot is untouched by the rejected values
  expect_null(ggdag_options_get("edge_type"))
  expect_null(ggdag_options_get("edge_engine"))
})
