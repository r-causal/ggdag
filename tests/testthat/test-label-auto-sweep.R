# The local-improvement sweeps of the automatic label placer.
#
# A sweep moves a label only on strict improvement, which does not rule out
# a cycle: labels whose boxes sit on each other's leaders can improve by
# moving in turn. The passes are capped, and a sweep that ends a pass on a
# placement an earlier pass ended on goes straight to the placement the cap
# would have stopped it on, doing none of the passes in between.

test_that("a sweep caught in a cycle stops where the pass cap would", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  # the sweeps of this plot at 4 x 3 fall into a cycle of two passes, and 70
  # passes end on the same placement of the cycle as 10 do, for any period
  # that divides 60
  draw <- function() {
    plot <- withr::with_options(
      list(ggdag.layout = "time_ordered"),
      ggdag_parents(perf_ten_node_dag(), "y", use_labels = TRUE)
    )
    drawn <- label_property_draw(plot, c(4, 3))
    tree <- label_budget_trees(drawn$forced)[[1]]
    list(placed = drawn$panels[[1]]$placed, work = tree$work[["work"]])
  }
  capped <- draw()
  local_mocked_bindings(label_max_sweeps = 70L)
  longer <- draw()
  expect_identical(longer$placed, capped$placed)
  expect_identical(longer$work, capped$work)
})

test_that("a sweep stopped at a cycle ends where the passes it skips would", {
  # The sweeps of these synthetic scenes fall into cycles: the first under
  # the default cap of passes, the second under a cap of 11, where the cycle
  # stands at another of its placements when the cap is reached. Run without
  # the detection, the sweep goes through every pass up to the cap, and the
  # placement it ends on is the one the detection must jump to.
  cases <- list(
    list(n = 40, seed = 6, cap = label_max_sweeps),
    list(n = 40, seed = 2, cap = 11L)
  )
  for (case in cases) {
    local_mocked_bindings(label_max_sweeps = case$cap)
    scene <- budget_engine_scene(case$n, case$seed)
    name <- sprintf("seed %d at a cap of %d", case$seed, case$cap)
    detected <- new.env()
    stopped <- place_budget_scene(scene, budget = Inf, stats = detected)
    passes <- new.env()
    capped <- place_budget_scene(
      scene,
      budget = Inf,
      stats = passes,
      detect_cycles = FALSE
    )
    expect_identical(stopped, capped, label = name)
    expect_lt(detected$work, passes$work, label = name)
  }
})
