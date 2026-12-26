# The wrapper in helper-vdiffr.R stops short of vdiffr on CRAN. It must return
# rather than skip, so that the rest of the test still runs and announces any
# later baselines, which testthat would otherwise delete as unused.
test_that("expect_doppelganger() returns on CRAN without skipping or drawing", {
  # the wrapper skips on these platforms before it checks for CRAN
  skip_on_os(c("windows", "linux", "solaris"))
  skip_if_not_installed("vdiffr")
  withr::local_envvar(NOT_CRAN = "false")

  skipped <- tryCatch(
    {
      expect_doppelganger(
        "a figure that is never drawn",
        stop("the figure was drawn")
      )
      FALSE
    },
    skip = function(cnd) TRUE
  )
  expect_false(skipped)
})
