test_that("dags simulate correctly", {
  # simulateSEM() draws the path coefficients at random, and for this DAG
  # about one draw in twenty implies a covariance that is not positive
  # definite, so the test fixes the draw
  withr::local_seed(1234)
  dag_sim <- simulate_data(test_dag, N = 50)
  expect_s3_class(dag_sim, "tbl")
  expect_length(dag_sim, 7)
  expect_equal(nrow(dag_sim), 50)
})
