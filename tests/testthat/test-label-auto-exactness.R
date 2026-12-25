# fixtures/label-exactness.rds holds 42 placement problems (small DAGs from
# the recorded corpus and two benchmark scenes) with the placements and work
# the engine gave when its kernels were written in R, on arm64 macOS, with
# the budget off and with a budget that stops the search part way. The
# compiled kernels must reproduce both exactly. A platform whose libm rounds
# atan2() or another function the R side of the engine calls differently
# in the last place could break a tie the other way, so a failure here on a
# new platform is worth reading before it is worth fixing.

test_that("the engine places the recorded problems exactly as the R kernels did", {
  cases <- readRDS(test_path("fixtures", "label-exactness.rds"))
  for (case in cases) {
    stats <- new.env()
    placed <- suppressWarnings(do.call(
      place_dag_labels,
      c(case$args, list(budget = case$budget, fallback = FALSE, stats = stats))
    ))
    expect_identical(placed, case$place, label = paste(case$name, case$budget))
    expect_identical(
      stats$work,
      case$work,
      label = paste(case$name, case$budget)
    )
  }
})
