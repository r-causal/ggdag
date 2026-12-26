# Scenes and measurement for the automatic label placer's work budget, used by
# test-label-auto-budget.R.
#
# The budget is calibrated so that it never binds on the scenes below: the
# pinned placement fixture's scenes under both edge routes, the canonical DAGs
# with labels of 8 to 20 characters, and the labelled quick plots of the
# ten-node scene, each drawn at 7 x 5 and 4 x 3 inches. The dense generator
# at the end draws the larger graphs the budget exists for.

# A seeded draw of `n` labels of 8 to 20 characters from the property
# harness's word list, single words and pairs of words alike.
label_budget_text <- function(n, seed) {
  words <- label_property_words
  pairs <- as.vector(outer(words, words, paste))
  pairs <- pairs[as.vector(outer(words, words, `!=`))]
  pool <- unique(c(words, pairs))
  pool <- pool[nchar(pool) >= 8 & nchar(pool) <= 20]
  withr::with_seed(seed, sample(pool, n, replace = n > length(pool)))
}

# The property harness's dense graph of `n` nodes, an edge from each earlier
# node with probability `3 / n`, carrying labels of 8 to 20 characters.
label_budget_dense_dag <- function(n, seed = n) {
  dag <- random_label_dag(seed, n, p = 3 / n)
  labels <- label_budget_text(n, seed)
  names(labels) <- names(label(dag))
  label(dag) <- labels
  dag
}

# The random DAG of `n` nodes of the recorded placement corpus: an edge from
# each earlier node with probability `3 / n`, short node names, labels of 8
# to 20 characters, laid out in time order.
label_budget_random_plot <- function(n) {
  seed <- 1000 + n
  dag <- random_label_dag(seed, n, p = 3 / n, style = "short")
  labels <- label_budget_text(n, seed + 1e5)
  names(labels) <- names(label(dag))
  label(dag) <- labels
  tidy <- withr::with_options(
    list(ggdag.layout = "time_ordered"),
    tidy_dagitty(dag)
  )
  ggdag(tidy, use_labels = TRUE) + theme_dag()
}

# The calibration scenes, each a function returning the plot to draw. The
# plot is built inside the scene's options, as `with_perf_options()` asks.
label_budget_scenes <- function() {
  scenes <- list()
  for (route in c("straight", "spline")) {
    for (scene in names(perf_label_dags)) {
      scenes[[paste("fixture", scene, route, sep = "|")]] <- local({
        scene_route <- route
        scene_name <- scene
        function() {
          with_perf_options(
            scene_route,
            perf_label_plot(perf_label_dags[[scene_name]]())
          )
        }
      })
    }
  }
  for (name in names(canonical_dag_specs)) {
    scenes[[paste("canonical", name, sep = "|")]] <- local({
      spec <- canonical_dag_specs[[name]]
      function() {
        dag <- dagitty::dagitty(paste0(
          "dag {",
          paste(spec, collapse = "; "),
          "}"
        ))
        labels <- label_budget_text(length(names(dag)), length(spec))
        names(labels) <- names(dag)
        label(dag) <- labels
        withr::with_options(
          list(ggdag.layout = "time_ordered"),
          ggdag(dag, use_labels = TRUE) + theme_dag()
        )
      }
    })
  }
  ten <- perf_ten_node_dag()
  quick <- list(
    status = function() ggdag_status(ten, use_labels = TRUE),
    adjustment_set = function() ggdag_adjustment_set(ten, use_labels = TRUE),
    paths = function() ggdag_paths(ten, use_labels = TRUE),
    parents = function() ggdag_parents(ten, "y", use_labels = TRUE),
    dseparated = function() {
      ggdag_dseparated(ten, controlling_for = "g", use_labels = TRUE)
    }
  )
  for (name in names(quick)) {
    scenes[[paste("quick", name, sep = "|")]] <- local({
      make <- quick[[name]]
      function() {
        withr::with_options(list(ggdag.layout = "time_ordered"), make())
      }
    })
  }
  scenes
}

# Every `dag_labels_auto` gTree of a forced grob tree, in panel order.
label_budget_trees <- function(grob) {
  if (inherits(grob, "dag_labels_auto")) {
    return(list(grob))
  }
  children <- grob$children
  if (is.null(children)) {
    return(list())
  }
  unlist(lapply(children, label_budget_trees), recursive = FALSE)
}

# The work each panel of one forced render of `plot` spent placing its labels
# and the budget it was given, one row per panel, together with whether the
# budget was reached. The draw's unresolved-label warning is muffled: what a
# scene resolves is pinned elsewhere.
label_budget_work <- function(plot, size) {
  file <- tempfile(fileext = ".png")
  open_test_ragg(file, size[[1]], size[[2]], res = 150)
  on.exit(
    {
      grDevices::dev.off()
      unlink(file)
    },
    add = TRUE
  )
  trees <- withCallingHandlers(
    {
      gtable <- ggplot2::ggplot_gtable(ggplot2::ggplot_build(plot))
      grid::grid.newpage()
      label_budget_trees(grid::forceGrob(gtable))
    },
    ggdag_label_unresolved_warning = function(cnd) rlang::cnd_muffle(cnd)
  )
  data.frame(
    work = vapply(trees, function(tree) tree$work[["work"]], numeric(1)),
    budget = vapply(trees, function(tree) tree$work[["budget"]], numeric(1)),
    reached = vapply(
      trees,
      function(tree) isTRUE(tree$budget_reached),
      logical(1)
    )
  )
}

# A scene of `n` nodes scattered over a `width` x `height` mm panel with the
# edges of the dense generator's graph sampled every half millimetre, in the
# millimetres the engine works in.
budget_engine_scene <- function(n, seed, width = 170, height = 120) {
  withr::with_seed(seed, {
    nodes <- data.frame(
      x = stats::runif(n, 8, width - 8),
      y = stats::runif(n, 8, height - 8),
      radius = 4
    )
    labels <- data.frame(
      id = sprintf("v%d", seq_len(n)),
      x = nodes$x,
      y = nodes$y,
      width = stats::runif(n, 14, 34),
      height = 5
    )
    pairs <- which(
      upper.tri(matrix(0, n, n)) & stats::runif(n * n) < 3 / n,
      arr.ind = TRUE
    )
  })
  edges <- do.call(
    rbind,
    lapply(seq_len(nrow(pairs)), function(k) {
      from <- pairs[k, 1]
      to <- pairs[k, 2]
      length <- sqrt(
        (nodes$x[to] - nodes$x[from])^2 + (nodes$y[to] - nodes$y[from])^2
      )
      t <- seq(0, 1, length.out = max(2, ceiling(length / 0.5) + 1))
      data.frame(
        edge_id = sprintf("e%d", k),
        x = nodes$x[from] + t * (nodes$x[to] - nodes$x[from]),
        y = nodes$y[from] + t * (nodes$y[to] - nodes$y[from])
      )
    })
  )
  list(
    labels = labels,
    nodes = nodes,
    edges = edges,
    bounds = c(0, 0, width, height)
  )
}

place_budget_scene <- function(scene, ...) {
  place_dag_labels(
    scene$labels,
    scene$nodes,
    scene$edges,
    bounds = scene$bounds,
    gap = 1.5,
    reach = 6,
    leader = 4,
    ...
  )
}
