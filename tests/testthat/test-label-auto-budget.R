# The work budget of the automatic label placer.
#
# `place_dag_labels()` counts the elementwise pair evaluations of its
# geometric primitives and stops searching once the count reaches its
# budget: every label still gets its candidates and a row, a label not yet
# placed takes its statically best candidate, a sweep finishes its pass, and
# repair builds no further panel grids and tries no further ejections. The
# budget grows with the number of labels and is calibrated so that it never
# binds on the scenes in helper-label-budget.R.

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

test_that("placement stops at its work budget and still places every label", {
  scene <- budget_engine_scene(40, 1)
  stats <- new.env()
  res <- place_budget_scene(scene, budget = 2e5, stats = stats)

  expect_true(stats$budget_reached)
  expect_identical(res$id, scene$labels$id)
  expect_true(all(is.finite(res$x) & is.finite(res$y)))
  expect_false(anyNA(res$anchor))
  # the budget counts work, not time, so stopping at it is deterministic
  expect_identical(res, place_budget_scene(scene, budget = 2e5))
})

test_that("a budget that is never reached leaves the placement as it is", {
  scene <- budget_engine_scene(8, 2)
  stats <- new.env()
  res <- place_budget_scene(scene, stats = stats)

  expect_false(stats$budget_reached)
  expect_lt(stats$work, stats$budget)
  expect_identical(res, place_budget_scene(scene, budget = Inf))
})

test_that("with no budget left each label takes the spot it would take alone", {
  # Three nodes close in a row, in an empty panel: alone, each label has an
  # admissible spot beside its node, and the spots of neighbours collide.
  nodes <- data.frame(x = c(60, 68, 76), y = 50, radius = 4)
  labels <- data.frame(
    id = c("a", "b", "c"),
    x = nodes$x,
    y = nodes$y,
    width = 20,
    height = 5
  )
  edges <- data.frame(edge_id = character(), x = numeric(), y = numeric())
  bounds <- c(0, 0, 140, 100)
  place <- function(labels, ...) {
    place_dag_labels(
      labels,
      nodes,
      edges,
      bounds = bounds,
      gap = 1.5,
      reach = 6,
      leader = 4,
      ...
    )
  }

  alone <- do.call(
    rbind,
    lapply(seq_len(nrow(labels)), function(i) place(labels[i, ]))
  )
  stats <- new.env()
  spent <- place(labels, budget = 0, stats = stats)
  expect_true(stats$budget_reached)
  columns <- c("id", "x", "y", "anchor")
  expect_identical(as.list(spent[columns]), as.list(alone[columns]))

  # with the budget to search, the three labels sit apart
  searched <- place(labels)
  boxes <- data.frame(
    xmin = searched$x - 10,
    ymin = searched$y - 2.5,
    xmax = searched$x + 10,
    ymax = searched$y + 2.5
  )
  expect_identical(
    label_box_overlap_counts(boxes, nodes, edges, bounds),
    integer(3)
  )
  expect_false(identical(spent$x, searched$x) && identical(spent$y, searched$y))
})

test_that("the budget grows with the label count and is capped", {
  budgets <- label_work_budget(c(1, 10, 40, 80, 200, 1000, 1e5))
  expect_true(all(diff(budgets) >= 0))
  expect_true(all(is.finite(budgets) & budgets > 0))
  expect_identical(budgets[[7]], budgets[[6]])
})

test_that("the unresolved warning says when placement stopped at its budget", {
  expect_warning(
    warn_unresolved_labels("Age", character(), budget = TRUE),
    "work budget",
    class = "ggdag_label_unresolved_warning"
  )
  messages <- character()
  withCallingHandlers(
    warn_unresolved_labels("Age", character()),
    ggdag_label_unresolved_warning = function(cnd) {
      # jarl-ignore undesirable_operator: the handler records into the test's local state
      messages <<- c(messages, conditionMessage(cnd))
      rlang::cnd_muffle(cnd)
    }
  )
  expect_length(messages, 1)
  expect_no_match(messages, "work budget")
})

test_that("a draw that stops at its budget says so in its warning", {
  skip_if_not_installed("ragg")
  local_mocked_bindings(label_work_budget = function(n) 0)

  file <- withr::local_tempfile(fileext = ".png")
  open_test_ragg(file, 4, 3, res = 150)
  withr::defer(grDevices::dev.off())
  messages <- character()
  withCallingHandlers(
    print(perf_label_plot(perf_saturated_dag())),
    ggdag_label_unresolved_warning = function(cnd) {
      # jarl-ignore undesirable_operator: the handler records into the test's local state
      messages <<- c(messages, conditionMessage(cnd))
      rlang::cnd_muffle(cnd)
    }
  )
  expect_length(messages, 1)
  expect_match(messages, "work budget")
})

test_that("every calibration scene uses under half its work budget", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  skip_if_not_installed("ggarrow")

  scenes <- label_budget_scenes()
  for (size in list(c(7, 5), c(4, 3))) {
    for (name in names(scenes)) {
      used <- label_budget_work(scenes[[name]](), size)
      key <- sprintf("%s at %g x %g", name, size[[1]], size[[2]])
      expect_false(any(used$reached), label = paste(key, "reached its budget"))
      expect_true(
        all(used$work < used$budget / 2),
        label = sprintf(
          "%s used %s of its budget",
          key,
          paste(round(used$work / used$budget, 3), collapse = ", ")
        )
      )
    }
  }
})

test_that("a 200-node labelled DAG places its labels in bounded time", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  tidy <- withr::with_seed(
    200,
    tidy_dagitty(label_budget_dense_dag(200), layout = "nicely")
  )
  plot <- ggdag(tidy, use_labels = TRUE) + theme_dag()
  file <- withr::local_tempfile(fileext = ".png")
  open_test_ragg(file, 7, 5, res = 150)
  withr::defer(grDevices::dev.off())

  # Unbounded, this draw took 45 s; the budget keeps it to a few seconds,
  # and the limit leaves room for a loaded machine.
  setTimeLimit(elapsed = 20, transient = TRUE)
  withr::defer(setTimeLimit(elapsed = Inf))
  elapsed <- system.time(
    withCallingHandlers(
      print(plot),
      ggdag_label_unresolved_warning = function(cnd) rlang::cnd_muffle(cnd)
    )
  )[["elapsed"]]
  setTimeLimit(elapsed = Inf)
  expect_lt(elapsed, 20)
})
