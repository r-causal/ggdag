# Placement invariance and performance pins for the automatic label engine.
#
# `place_dag_labels()` (R/label_auto.R) is the draw-time engine that decides
# where every automatic label goes, and `makeContent.dag_labels_auto()` builds
# its millimetre inputs from the panel. It is by far the most expensive part of
# drawing a labelled DAG: on a 30-node scene with spline edges it is 97% of the
# draw. Making it faster must not move a single label, so the two halves of
# this file are pinned separately.
#
# The invariance test pins the exact placement of the four scenes in
# helper-label-perf.R, at 7 x 5 inches under both edge routes, against
# fixtures/label-placements-7x5.rds. Regenerate that fixture only on purpose,
# with tests/testthat/fixtures/make-label-perf-fixtures.R, and only when the
# pictures are meant to change.
#
# The performance tests are opt-in: they run only when the environment variable
# GGDAG_RUN_PERF_TESTS is set to "1", for example
#   GGDAG_RUN_PERF_TESTS=1 Rscript -e 'devtools::test(filter = "label-auto-perf")'
# following the contract in test-layout-perf.R and test-route-edges-mm.R. They
# pin the work `place_dag_labels()` counts and the memory it allocates rather
# than its time, which on a shared machine moves with the load more than with
# any change to the engine.

# Placement invariance ---------------------------------------------------------

test_that("automatic label placement matches the pinned 7 x 5 fixture", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  # The pinned placements are exact millimetre geometry, so they carry the same
  # platform exposure as the vdiffr baselines: text metrics and the last ulp of
  # the layout arithmetic both differ off macOS. See helper-vdiffr.R.
  skip_on_os(c("windows", "linux", "solaris"))

  fixture <- readRDS(test_path("fixtures", "label-placements-7x5.rds"))
  expect_named(
    fixture,
    as.vector(outer(
      names(perf_label_dags),
      c("straight", "spline"),
      paste,
      sep = "|"
    ))
  )

  for (key in names(fixture)) {
    parts <- strsplit(key, "|", fixed = TRUE)[[1]]
    expected <- fixture[[key]]
    # A scene whose pinned placement leaves a label on the ink warns once
    # when it is drawn, naming that label; a scene placed clear does not.
    warned <- 0L
    placed <- withCallingHandlers(
      perf_scene_placement(parts[[1]], parts[[2]]),
      ggdag_label_unresolved_warning = function(cnd) {
        # jarl-ignore undesirable_operator: the handler records into the test's local state
        warned <<- warned + 1L
        rlang::cnd_muffle(cnd)
      }
    )
    expect_identical(
      warned,
      as.integer(length(expected$unresolved) > 0),
      label = paste(key, "unresolved warnings per draw")
    )

    expect_equal(
      placed$boxes,
      expected$boxes,
      tolerance = 1e-9,
      label = paste(key, "label boxes"),
      expected.label = paste(key, "pinned label boxes")
    )
    expect_equal(
      placed$leaders,
      expected$leaders,
      tolerance = 1e-9,
      label = paste(key, "leader segments"),
      expected.label = paste(key, "pinned leader segments")
    )
    expect_identical(
      placed$unresolved,
      expected$unresolved,
      label = paste(key, "unresolved labels"),
      expected.label = paste(key, "pinned unresolved labels")
    )
  }
})

# Live layout ------------------------------------------------------------------

test_that("the 30-node labelled scene places its labels on the live layout", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  # The pinned scenes above use fixed coordinates, so a layout change cannot
  # reach them. This checks the same scene as the time-ordered layout lays it
  # out now, against the labels the engine reports unresolved there: at most
  # 5 under straight routing and 8 under spline. A label is unresolved when
  # `label_box_overlap_counts()` counts anything against it: a node its box
  # comes too near, a drawn edge its box hits, another box it overlaps, the
  # panel's edge it spills over, and, for a label drawn with a leader, each
  # other node and each other label's box its leader runs through. The bound
  # was one label while the engine counted only the box terms. Counted this
  # way, the placement the engine of commit b8ac0a2c makes of this scene
  # leaves 7 labels unresolved under straight routing and 8 under spline. By
  # the box terms alone the current engine leaves 4 and 5 boxes on the
  # drawing where that engine left 1 and 2: it runs a leader through a node
  # only as a last resort and keeps the box on the drawing instead. The
  # routed edges' chord fallback does not cause this, since with the fallback
  # off the current engine leaves the same 5 and 8. A label more on either
  # route is a regression.
  most_unresolved <- c(straight = 5, spline = 8)
  for (route in c("straight", "spline")) {
    placed <- withCallingHandlers(
      with_perf_options(route, {
        plot <- perf_label_plot(perf_very_big_dag(coords = NULL))
        perf_measure_render(plot, c(7, 5), perf_placement)
      }),
      ggdag_label_unresolved_warning = function(cnd) rlang::cnd_muffle(cnd)
    )
    expect_lte(
      length(placed$unresolved),
      most_unresolved[[route]],
      label = paste(route, "unresolved labels on the live layout")
    )
  }
})

# Performance ------------------------------------------------------------------

# The gate every pin below shares.
skip_unless_perf <- function() {
  skip_on_cran()
  skip_on_ci()
  skip_if(
    Sys.getenv("GGDAG_RUN_PERF_TESTS") != "1",
    "GGDAG_RUN_PERF_TESTS is not set to 1"
  )
  skip_if_not_installed("bench")
  skip_if_not_installed("ragg")
}

test_that("the engine's work on the pinned scenes stays where it was", {
  skip_unless_perf()
  # the work follows the size of the label boxes, measured here in
  # Helvetica's metrics
  skip_unless_reference_label_font()

  # The work the engine counts depends on its inputs alone, so unlike its
  # time it does not move with the load on the machine, and it follows the
  # time at about a twentieth of a microsecond a pair. Thirty labels over 4,823
  # ink points under spline routing is the busiest pinned scene, and ten
  # labels over 751 points the smallest a reader is likely to label; each
  # limit stands about a tenth above the work measured.
  limits <- c(
    "ten_node|spline" = 8e5,
    "very_big|straight" = 9.5e6,
    "very_big|spline" = 1.4e7
  )
  for (key in names(limits)) {
    parts <- strsplit(key, "|", fixed = TRUE)[[1]]
    used <- label_budget_work(
      with_perf_options(
        parts[[2]],
        perf_label_plot(perf_label_dags[[parts[[1]]]]())
      ),
      c(7, 5)
    )
    expect_lt(
      used$work,
      limits[[key]],
      label = sprintf("%s engine work (%.3g pairs)", key, used$work)
    )
  }
})

test_that("place_dag_labels() allocates modestly on a 30-node labelled scene", {
  skip_unless_perf()

  timing <- perf_cached_bench("very_big", "spline")
  # The engine runs at a near-constant 3.4 GB of allocation per second across
  # every problem size measured, so what it allocates is what it costs, and
  # unlike its time the allocation does not move with the load on the
  # machine. It measures 2.4 GB.
  expect_lt(
    timing$mem_alloc,
    4 * 1024^3,
    label = sprintf(
      "very big spline engine allocation (%.1f GB)",
      timing$mem_alloc / 1024^3
    )
  )
})

test_that("a 200-node labelled DAG is drawn with bounded work", {
  skip_unless_perf()

  tidy <- withr::with_seed(
    200,
    tidy_dagitty(label_budget_dense_dag(200), layout = "nicely")
  )
  plot <- ggdag(tidy, use_labels = TRUE) + theme_dag()

  # Before the work budget this draw took 45 s. The budget stops it a few
  # boxes per label past the budget, whatever the fonts measure, and the time
  # limit is a loose check that leaves room for a loaded machine.
  cpu <- system.time(used <- label_budget_work(plot, c(7, 5)))
  expect_true(used$reached)
  expect_lt(used$work, 1.1 * used$budget)
  expect_lt(cpu[["user.self"]] + cpu[["sys.self"]], 60)
})
