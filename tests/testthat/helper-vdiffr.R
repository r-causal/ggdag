expect_doppelganger <- function(title, fig, ...) {
  # Announce the baseline before anything below can end the comparison early:
  # testthat deletes a baseline that no test announces, so a run that skips or
  # returns here would otherwise remove it. The file name mirrors
  # `vdiffr:::str_standardise()`, which is unchanged from vdiffr 1.0.2 to 1.0.9.
  name <- gsub("[^a-z0-9]", "-", tolower(title))
  name <- gsub("^-|-$", "", gsub("--+", "-", name))
  testthat::announce_snapshot_file(name = paste0(name, ".svg"))

  testthat::skip_if_not_installed("vdiffr")

  # The baselines are generated on macOS and only reproduce there: platform
  # math libraries differ in the last ulp, which tips collinear-vertex
  # elision in arrow outlines, drifts force-directed layouts and repel
  # positions, and changes the floating-point dust some layouts print as
  # axis labels. Text metrics are not the problem (vdiffr bundles fonts).
  # The macOS CI runner reproduces the baselines exactly, so visual
  # regressions are still caught there.
  testthat::skip_on_os(c("windows", "linux", "solaris"))

  # vdiffr renders the figure before it skips the comparison on CRAN. Return
  # here instead, as testthat::skip_on_cran() decides it, which spares the
  # render and, unlike a skip, lets the rest of the test run, as
  # expect_snapshot_file(cran = FALSE) does. The test below mirrors
  # `testthat:::on_cran()` as of testthat 3.3.2.
  not_cran <- Sys.getenv("NOT_CRAN")
  on_cran <- if (identical(not_cran, "")) {
    !interactive()
  } else {
    !isTRUE(as.logical(not_cran))
  }
  if (on_cran) {
    return(invisible())
  }

  # Repel-based layers consume the RNG stream while the figure is drawn, so the
  # SVG depends on the RNG state at write time. Tests run in parallel and each
  # worker reaches a given expectation having consumed a different amount of the
  # stream, so pin the state here rather than relying on the seed set in
  # helper-load_dag.R. The previous state is restored when this frame exits.
  withr::local_seed(1234)

  vdiffr::expect_doppelganger(title, fig, ...)
}
