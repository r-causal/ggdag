# The work budget of the automatic label placer.
#
# `place_dag_labels()` counts the elementwise pair evaluations of its
# geometric primitives and stops searching once the count reaches its
# budget: a label whose candidates are still to be scored is given its first
# anchor alone, a label not yet placed takes its statically best candidate,
# a sweep finishes its pass, repair builds no further panel grids and tries
# no further ejections, and no further label is moved off the nodes. Every
# label still gets a row. The budget grows with the number of labels and is
# calibrated so that it never binds on the scenes in helper-label-budget.R.

test_that("placement stops at its work budget and still places every label", {
  skip_if_slow()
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

test_that("with no budget left each label takes its first anchor", {
  # Three nodes close in a row, in an empty panel: each label has an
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

  # the first anchor of each label, which no box here pushes out of the panel
  first <- do.call(
    rbind,
    lapply(seq_len(nrow(labels)), function(i) {
      cand <- label_candidates(
        labels$x[i],
        labels$y[i],
        4,
        1.5,
        20,
        5,
        8L,
        3L,
        bounds,
        reach = 6,
        leader = 4
      )
      data.frame(
        id = labels$id[i],
        x = cand$x[[1]],
        y = cand$y[[1]],
        anchor = cand$anchor[[1]]
      )
    })
  )
  stats <- new.env()
  spent <- place(labels, budget = 0, stats = stats)
  expect_true(stats$budget_reached)
  expect_identical(as.list(spent), as.list(first))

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

  # the floor is seven times the work of the calibration scenes but one
  expect_identical(budgets[1:4], rep(9.45e7, 4))
  # between the floor and the cap the budget grows at the rate, in whole
  # multiples of 1024 pairs, so it is the same on every platform: at 200
  # labels it is 117,117,952
  expect_identical(label_work_rate, 6e4)
  expect_identical(budgets[[5]], 117117952)
  expect_identical(budgets[[5]] %% 1024, 0)
  # the cap holds the engine on a 1000-node scene to a little over the
  # 30-second time limit geom_dag_label_repel() sets on ggrepel by default
  expect_identical(budgets[[7]], 1.2e8)
})

test_that("crowded plots of up to 50 labels draw without reaching the budget", {
  skip_on_cran()
  # the work a scene needs follows the size of its label boxes, which these
  # scenes were measured in with Helvetica's metrics
  skip_unless_reference_label_font()

  for (n in c(30, 40, 50)) {
    tidy <- withr::with_seed(
      n,
      tidy_dagitty(label_budget_dense_dag(n), layout = "nicely")
    )
    plot <- ggdag(tidy, use_labels = TRUE) + theme_dag()
    used <- label_budget_work(plot, c(7, 5))
    expect_false(
      any(used$reached),
      label = sprintf("%d nodes reached the budget", n)
    )
  }

  # the two random DAGs of short labels, of 48 and 50 nodes, that need the
  # most work for their size among those of 10 to 50 nodes drawn at 7 x 5
  for (n in c(48, 50)) {
    used <- label_budget_work(label_budget_random_plot(n), c(7, 5))
    expect_false(
      any(used$reached),
      label = sprintf("the random DAG of %d nodes reached the budget", n)
    )
  }
})

test_that("a label stopped by the budget can still slide back into the panel", {
  # these boxes are wide for the panel, so many first anchors spill it and
  # the budget, spent from the start, leaves each label its first anchor
  # and the slid variant of it
  skip_if_slow()
  scene <- budget_engine_scene(60, 3, 100, 70)
  stats <- new.env()
  spent <- place_budget_scene(scene, budget = 0, stats = stats)
  expect_true(stats$budget_reached)

  bounds <- scene$bounds
  for (i in seq_len(nrow(scene$labels))) {
    cand <- label_candidates(
      scene$labels$x[i],
      scene$labels$y[i],
      4,
      1.5,
      scene$labels$width[i],
      scene$labels$height[i],
      8L,
      3L,
      bounds,
      reach = 6,
      leader = 4
    )
    first <- cand$rank < 1
    expect_true(
      spent$anchor[i] %in% cand$anchor[first],
      label = paste(spent$id[i], "anchor")
    )
  }
  slid <- grepl("[*]$", spent$anchor)
  expect_gt(sum(slid), 0)
})

test_that("a budget spent by the end of repair moves no label off the nodes", {
  # synthetic problems that the fallback changes when there is budget for it;
  # given exactly the work done up to the end of repair, it changes nothing
  skip_if_slow()
  for (seed in c(4, 10)) {
    scene <- label_fuzz_scene(seed)
    name <- sprintf("fuzz seed %d", seed)
    stats <- new.env()
    kept <- place_fuzz_scene(
      scene,
      budget = Inf,
      fallback = FALSE,
      stats = stats
    )
    expect_false(
      identical(place_fuzz_scene(scene, budget = Inf), kept),
      label = name
    )

    stopped <- new.env()
    expect_identical(
      place_fuzz_scene(scene, budget = stats$work, stats = stopped),
      kept,
      label = name
    )
    expect_true(stopped$budget_reached, label = name)
  }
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
  expect_no_match(messages, "geom_dag_label_repel")
})

test_that("the hint of a draw stopped at its budget does not ask for a larger device", {
  messages <- character()
  withCallingHandlers(
    warn_unresolved_labels("Age", character(), budget = TRUE),
    ggdag_label_unresolved_warning = function(cnd) {
      # jarl-ignore undesirable_operator: the handler records into the test's local state
      messages <<- c(messages, conditionMessage(cnd))
      rlang::cnd_muffle(cnd)
    }
  )
  expect_match(messages, "geom_dag_label_repel")
  expect_match(messages, "fewer")
  expect_no_match(messages, "larger device")
})

test_that("a draw that stops at its budget says so in its warning", {
  skip_if_slow()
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

test_that("every calibration scene leaves much of its work budget spare", {
  skip_on_cran()
  skip_if_not_installed("ggarrow")
  # the work a scene needs follows the size of its label boxes, which the
  # calibration measured in Helvetica's metrics
  skip_unless_reference_label_font()

  scenes <- label_budget_scenes()
  for (size in list(c(7, 5), c(4, 3))) {
    for (name in names(scenes)) {
      used <- label_budget_work(scenes[[name]](), size)
      key <- sprintf("%s at %g x %g", name, size[[1]], size[[2]])
      expect_false(any(used$reached), label = paste(key, "reached its budget"))
      # The floor is seven times the work of every scene but the 30-node
      # spline scene at 4 x 3, which needs twice the work of any other and
      # so still keeps more than half of the floor spare.
      expect_true(
        all(used$work < used$budget * 0.5),
        label = sprintf(
          "%s used %s of its budget",
          key,
          paste(round(used$work / used$budget, 3), collapse = ", ")
        )
      )
    }
  }
})

test_that("the work done past the budget is a few boxes per label", {
  skip_on_cran()

  # Scoring every candidate of 200 labels takes far more work than this
  # budget, so the budget is spent while candidates are still being scored,
  # and the labels left are each scored at their first anchor alone.
  scene <- budget_engine_scene(200, 5)
  stats <- new.env()
  res <- place_budget_scene(scene, budget = 5e6, stats = stats)
  expect_true(stats$budget_reached)
  expect_identical(res$id, scene$labels$id)
  expect_lt(stats$work, 2 * stats$budget)

  # with the default budget, which caps the largest graphs
  stats <- new.env()
  place_budget_scene(scene, stats = stats)
  expect_lt(stats$work, 1.5 * stats$budget)
})

test_that("the budget stops placement at the same point however long it takes", {
  skip_if_slow()
  scene <- budget_engine_scene(40, 1)
  budget <- 2e6
  stats <- new.env()
  res <- place_budget_scene(scene, budget = budget, stats = stats)
  expect_true(stats$budget_reached)
  # some labels were searched and placed before the budget ran out
  expect_false(identical(res, place_budget_scene(scene, budget = 0)))

  # the same placement when every candidate set takes longer to build
  candidates <- label_candidates
  local_mocked_bindings(
    label_candidates = function(...) {
      Sys.sleep(0.01)
      candidates(...)
    }
  )
  slow <- new.env()
  expect_identical(
    place_budget_scene(scene, budget = budget, stats = slow),
    res
  )
  expect_identical(slow$work, stats$work)
})
