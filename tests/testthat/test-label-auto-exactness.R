# fixtures/label-exactness.rds holds 42 placement problems (small DAGs from
# the recorded corpus and two benchmark scenes) with the placements and work
# the engine gave when its kernels were written in R, on arm64 macOS, with
# the budget off and with a budget that stops the search part way. The
# compiled kernels must reproduce both exactly from the recorded inputs, on
# every platform: the engine takes its directions from tables and
# pseudo-angles rather than from the math library's cos(), sin(), and
# atan2() (test-label-auto-rays.R), and the only math function left on its
# path, sqrt(), is correctly rounded everywhere. The overlap sums are taken
# in long double precision where R has it, as rowSums() takes them, and in
# double precision where it does not (test-label-auto-kernels.R tests both
# accumulators). A failure here on a new platform is worth reading before it is
# worth fixing.

test_that("the engine places the recorded problems exactly as the R kernels did", {
  skip_if_slow()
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
