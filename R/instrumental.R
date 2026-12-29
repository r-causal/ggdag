#' Find Instrumental Variables
#'
#' `node_instrumental` tags instrumental variables given an exposure and
#' outcome. `ggdag_instrumental` plots all instrumental variables. See
#' [dagitty::instrumentalVariables()] for details.
#'
#' @inheritParams dag_params
#' @param exposure A single exposure variable name. Instrumental variables
#'   need exactly one exposure and one outcome. If `NULL`, the default, the
#'   DAG's exposure is used, which must then be a single variable.
#' @param outcome A single outcome variable name. If `NULL`, the default, the
#'   DAG's outcome is used, which must then be a single variable.
#' @param ... additional arguments passed to `tidy_dagitty()`
#' @inheritParams edge_cap_params
#' @inheritParams geom_dag
#'
#' @return a `tidy_dagitty` with an `instrumental` column for
#'   instrumental variables or a `ggplot`
#' @export
#'
#' @examples
#' library(dagitty)
#'
#' node_instrumental(dagitty("dag{ i->x->y; x<->y }"), "x", "y")
#' ggdag_instrumental(dagitty("dag{ i->x->y; i2->x->y; x<->y }"), "x", "y")
#'
#' @rdname instrumental
#' @name Instrumental Variables
node_instrumental <- function(.dag, exposure = NULL, outcome = NULL, ...) {
  .dag <- if_not_tidy_daggity(.dag, ...)
  endpoints <- resolve_single_endpoints(pull_dag(.dag), exposure, outcome)
  instrumental_vars <- dagitty::instrumentalVariables(
    pull_dag(.dag),
    exposure = endpoints$exposure,
    outcome = endpoints$outcome
  )

  i_vars <- purrr::map(instrumental_vars, "I")
  if (purrr::is_empty(i_vars)) {
    .dag <- dplyr::mutate(
      .dag,
      instrumental = NA
    )
    return(.dag)
  }
  adjust_for_vars <- purrr::map(instrumental_vars, "Z")

  update_dag_data(.dag) <- purrr::map2_df(
    i_vars,
    adjust_for_vars,
    function(.i, .z) {
      conditional_vars <- ifelse(
        is.null(.z),
        "",
        paste("|", paste(.z, collapse = ", "))
      )
      .dag <- .dag |>
        dplyr::mutate(
          instrumental_name = paste(.i, conditional_vars) |>
            stringr::str_trim()
        )
      if (!is.null(.z)) {
        .dag <- .dag |> control_for(.z, activate_colliders = FALSE)
      }
      .dag <- .dag |>
        dplyr::mutate(
          instrumental = ifelse(.data$name == .i, "instrumental", NA)
        )

      pull_dag_data(.dag)
    }
  )

  # only a conditional instrument goes through `control_for()`, so a DAG with
  # both kinds of instrument stacks frames that carry `adjusted` onto frames
  # that do not. The unconditional instruments adjust for nothing
  if ("adjusted" %in% names(pull_dag_data(.dag))) {
    .dag <- dplyr::mutate(
      .dag,
      adjusted = factor(
        dplyr::coalesce(as.character(.data$adjusted), "unadjusted"),
        levels = c("adjusted", "unadjusted")
      )
    )
  }

  .dag
}

#' @rdname instrumental
#' @export
ggdag_instrumental <- function(
  .tdy_dag,
  exposure = NULL,
  outcome = NULL,
  ...,
  size = 1,
  edge_type = c("link_arc", "link", "arc", "diagonal"),
  node_size = ggdag_option("node_size", 16),
  text_size = ggdag_option("text_size", 3.88),
  label_size = ggdag_option("label_size", text_size),
  text_col = ggdag_option("text_col", "white"),
  label_col = ggdag_option("label_col", "black"),
  edge_width = ggdag_option("edge_width", 0.6),
  edge_cap = ggdag_option_proportional("edge_cap", 8, 10, unset = NULL),
  arrow_length = ggdag_option("arrow_length", 5),
  use_edges = ggdag_option("use_edges", TRUE),
  use_nodes = ggdag_option("use_nodes", TRUE),
  use_stylized = ggdag_option("use_stylized", FALSE),
  use_text = ggdag_option("use_text", TRUE),
  use_labels = ggdag_option("use_labels", FALSE),
  label_geom = ggdag_option("label_geom", geom_dag_label_auto),
  label_wrap = ggdag_option("label_wrap", NULL),
  unified_legend = TRUE,
  text = NULL,
  label = NULL,
  node = deprecated(),
  stylized = deprecated()
) {
  if (missing(edge_type)) {
    edge_type <- ggdag_option("edge_type", "link_arc")
  }
  local_layout_edges(edge_type)
  # `node_instrumental()` does the tidying so that `...` reaches
  # `tidy_dagitty()`; tidying here first would leave the dots with nothing to
  # act on
  .tdy_dag <- node_instrumental(
    .tdy_dag,
    exposure = exposure,
    outcome = outcome,
    ...
  )
  has_instrumental <- !all(is.na((pull_dag_data(.tdy_dag)$instrumental)))
  has_adjusted <- "adjusted" %in% names(pull_dag_data(.tdy_dag))
  mapping <- aes_dag()
  if (has_adjusted) {
    mapping$shape <- substitute(adjusted)
  }

  if (has_instrumental) {
    mapping$colour <- substitute(instrumental)
  }

  p <- .tdy_dag |>
    ggplot2::ggplot(mapping)
  if (has_adjusted) {
    p <- p + scale_adjusted()
  }
  if (has_instrumental) {
    p <- p + breaks("instrumental")
  }

  p <- p +
    geom_dag(
      size = size,
      edge_type = edge_type,
      node_size = node_size,
      text_size = text_size,
      label_size = label_size,
      text_col = text_col,
      label_col = label_col,
      edge_width = edge_width,
      edge_cap = edge_cap,
      arrow_length = arrow_length,
      use_edges = use_edges,
      use_nodes = use_nodes,
      use_stylized = use_stylized,
      use_text = use_text,
      use_labels = use_labels,
      label_geom = label_geom,
      label_wrap = label_wrap,
      unified_legend = unified_legend,
      key_glyph = draw_key_dag_point,
      text = !!rlang::enquo(text),
      label = !!rlang::enquo(label),
      node = node,
      stylized = stylized
    )

  if (has_instrumental) {
    p <- p + ggplot2::facet_wrap(~instrumental_name)
  } else {
    p <- p + ggplot2::facet_wrap(~"No instrumental variables")
  }
  p
}
