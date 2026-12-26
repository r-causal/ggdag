#' Query and Test Conditional Independence in a DAG
#'
#' `query_conditional_independence()` queries conditional independencies implied
#' by a given DAG. These serve as potential robustness checks for your DAG.
#' `test_conditional_independence()` runs the tests of independence implied by
#' the DAG on a given dataset. `ggdag_conditional_independence()` plots the
#' results as a forest plot.
#'
#' @inheritParams dag_params
#' @inheritParams dagitty::impliedConditionalIndependencies
#' @inheritParams dagitty::localTests
#' @param .test_result A data frame containing the results of conditional
#'   independence tests created by `test_conditional_independence()`.
#' @param sort Logical indicating whether to sort the results by estimate value.
#'   Default is `TRUE`.
#' @param vline_linewidth Line width for the vertical line indicating no effect.
#' @param vline_color Color of the vertical line.
#' @param point_size Size of the point in the point range. Default is `NULL`,
#'   which uses the ggplot2 theme default.
#' @param pointrange_fatten `r lifecycle::badge("deprecated")` Use
#'   `point_size` instead.
#'
#' @return Either a tibble summarizing the conditional independencies in the DAG
#'   or test results, or a ggplot of the results.
#'
#' @examples
#' dag <- dagify(y ~ m, m ~ x)
#' query_conditional_independence(dag)
#'
#' set.seed(1)
#' df <- data.frame(x = rnorm(100))
#' df$m <- df$x + rnorm(100)
#' df$y <- df$m + rnorm(100)
#'
#' test_results <- test_conditional_independence(dag, df)
#' test_results
#' ggdag_conditional_independence(test_results)
#'
#' @export
query_conditional_independence <- function(
  .tdy_dag,
  type = "missing.edge",
  max.results = Inf
) {
  assert_dag_type(.tdy_dag, arg = ".tdy_dag")

  ici <- dagitty::impliedConditionalIndependencies(
    pull_dag(.tdy_dag),
    type = type,
    max.results = max.results
  )

  # `dagitty` names the independencies of a `"missing.edge"` query and leaves
  # those of an `"all.pairs"` query unnamed, and `purrr::imap()` indexes by
  # name where there is one. Dropping the names makes `set` the integer
  # position for every query type, so that two results can be row-bound
  ici <- unname(ici)

  purrr::imap(
    ici,
    \(.x, .y) {
      cond_vars <- as.character(.x$Z)

      tibble::tibble(
        set = .y,
        a = .x$X,
        b = .x$Y,
        conditioning_set = create_set_string(cond_vars),
        conditioned_on = list(cond_vars)
      )
    }
  ) |>
    purrr::list_rbind(ptype = empty_conditional_independencies()) |>
    tibble::as_tibble()
}

#' The empty result of a conditional independence query
#'
#' A DAG that implies no conditional independencies still has the documented
#' columns, so that a result can be filtered or row-bound whether or not it
#' has rows. `set` is an integer because it comes from `purrr::imap()`'s
#' position along the list, which is unnamed by the time it gets there.
#'
#' @return A zero-row tibble in the shape
#'   `query_conditional_independence()` returns.
#' @noRd
empty_conditional_independencies <- function() {
  tibble::tibble(
    set = integer(),
    a = character(),
    b = character(),
    conditioning_set = character(),
    conditioned_on = list()
  )
}

#' @rdname query_conditional_independence
#' @export
test_conditional_independence <- function(
  .tdy_dag,
  data = NULL,
  type = c(
    "cis",
    "cis.loess",
    "cis.chisq",
    "cis.pillai",
    "tetrads",
    "tetrads.within",
    "tetrads.between",
    "tetrads.epistemic"
  ),
  tests = NULL,
  sample.cov = NULL,
  sample.nobs = NULL,
  conf.level = 0.95,
  R = NULL,
  max.conditioning.variables = NULL,
  abbreviate.names = FALSE,
  tol = NULL,
  loess.pars = NULL
) {
  assert_dag_type(.tdy_dag, arg = ".tdy_dag")

  # Validate that either data or sample.cov is provided
  if (is.null(data) && is.null(sample.cov)) {
    abort(
      c(
        "Either {.arg data} or {.arg sample.cov} must be provided.",
        "i" = "Use {.arg data} to provide raw data.",
        "i" = "Use {.arg sample.cov} to provide a covariance matrix."
      ),
      error_class = "ggdag_missing_data_error"
    )
  }

  test_results <- dagitty::localTests(
    pull_dag(.tdy_dag),
    data = data,
    type = type,
    tests = tests,
    sample.cov = sample.cov,
    sample.nobs = sample.nobs,
    conf.level = conf.level,
    R = R,
    max.conditioning.variables = max.conditioning.variables,
    abbreviate.names = abbreviate.names,
    tol = tol,
    loess.pars = loess.pars
  ) |>
    tibble::as_tibble(rownames = "independence")

  test_results
}


#' @rdname query_conditional_independence
#' @export
ggdag_conditional_independence <- function(
  .test_result,
  sort = TRUE,
  vline_linewidth = 0.8,
  vline_color = "grey70",
  point_size = NULL,
  pointrange_fatten = deprecated()
) {
  if (is_present(pointrange_fatten)) {
    deprecate_soft(
      "0.3.0",
      "ggdag_conditional_independence(pointrange_fatten)",
      "ggdag_conditional_independence(point_size)"
    )
    point_size <- point_size %||% pointrange_fatten
  }

  if (!is.data.frame(.test_result)) {
    abort(
      c(
        "{.arg .test_result} must be a data frame.",
        "x" = "You provided a {.cls {class(.test_result)}} object."
      ),
      error_class = "ggdag_type_error"
    )
  }
  if (nrow(.test_result) == 0) {
    abort(
      "{.arg .test_result} must contain at least one row of test results.",
      error_class = "ggdag_missing_error"
    )
  }
  # `dagitty::localTests()` keeps the independence statements in the row names,
  # so its raw output arrives here without the column they are read from
  assert_columns_exist(.test_result, "independence")

  estimate <- names(.test_result)[[2]]
  upper_ci <- names(.test_result)[[ncol(.test_result)]]
  lower_ci <- names(.test_result)[[ncol(.test_result) - 1]]

  .test_result$independence <- stringr::str_replace_all(
    .test_result$independence,
    stringr::fixed("_||_"),
    "&"
  )

  if (isTRUE(sort)) {
    .test_result <- .test_result |>
      dplyr::arrange(.data[[estimate]]) |>
      dplyr::mutate(independence = forcats::fct_inorder(.data$independence))
  }

  p <- ggplot2::ggplot(
    .test_result,
    ggplot2::aes(
      x = .data[[estimate]],
      y = .data$independence
    )
  ) +
    ggplot2::geom_vline(
      xintercept = 0,
      linewidth = vline_linewidth,
      color = vline_color
    )

  pointrange_args <- list(
    ggplot2::aes(
      xmax = .data[[upper_ci]],
      xmin = .data[[lower_ci]]
    )
  )
  if (!is.null(point_size)) {
    pointrange_args$size <- point_size
  }

  p + do.call(ggplot2::geom_pointrange, pointrange_args)
}
