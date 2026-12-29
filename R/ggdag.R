#' Quickly plot a DAG in ggplot2
#'
#' `ggdag()` is a wrapper to quickly plot DAGs.
#'
#' @details
#' When `ggdag()` lays the DAG out itself, as the other quick plotting
#' functions do, the time-ordered layout tries to keep nodes off the edges
#' as `edge_type` and `edge_engine` draw them. The same holds for a DAG tidied
#' inside the call, as in `ggdag(tidy_dagitty(dag), edge_type = "arc")`,
#' because R evaluates that argument only when `ggdag()` first uses it. A DAG
#' tidied beforehand keeps the layout it was given then, computed for the
#' `edge_type` and `edge_engine` options in force at the time, and a DAG given
#' coordinates in [dagify()] keeps those coordinates; see [tidy_dagitty()].
#'
#' @inheritParams dag_params
#' @param ... additional arguments passed to `tidy_dagitty()`
#' @inheritParams geom_dag
#'
#' @return a `ggplot`
#' @export
#'
#' @examples
#'
#' dag <- dagify(
#'   y ~ x + z2 + w2 + w1,
#'   x ~ z1 + w1,
#'   z1 ~ w1 + v,
#'   z2 ~ w2 + v,
#'   w1 ~ ~w2
#' )
#'
#' ggdag(dag)
#' ggdag(dag) + theme_dag()
#'
#' ggdag(dagitty::randomDAG(5, 0.5))
#'
#' @seealso [ggdag_classic()]
ggdag <- function(
  .tdy_dag,
  ...,
  size = 1,
  edge_type = c("link_arc", "link", "arc", "diagonal"),
  edge_engine = ggdag_option("edge_engine", "ggraph"),
  edge_route = ggdag_option("edge_route", "straight"),
  edge_route_options = ggdag_option("edge_route_options", NULL),
  node_size = ggdag_option("node_size", 16),
  text_size = ggdag_option("text_size", 3.88),
  label_size = ggdag_option("label_size", text_size),
  text_col = ggdag_option("text_col", "white"),
  label_col = ggdag_option("label_col", "black"),
  edge_width = ggdag_option("edge_width", 0.6),
  edge_cap = ggdag_option("edge_cap", NULL),
  arrow_length = ggdag_option("arrow_length", 5),
  use_edges = ggdag_option("use_edges", TRUE),
  use_nodes = ggdag_option("use_nodes", TRUE),
  use_stylized = ggdag_option("use_stylized", FALSE),
  use_text = ggdag_option("use_text", TRUE),
  use_labels = ggdag_option("use_labels", FALSE),
  label_geom = ggdag_option("label_geom", geom_dag_label_auto),
  label_wrap = ggdag_option("label_wrap", NULL),
  n_edge_points = NULL,
  n_node_points = NULL,
  unified_legend = TRUE,
  key_glyph = NULL,
  text = NULL,
  label = NULL,
  node = deprecated(),
  stylized = deprecated()
) {
  # `geom_dag()` is always handed a value here, so the global option has to be
  # resolved before the call rather than inside it
  if (missing(edge_type)) {
    edge_type <- ggdag_option("edge_type", "link_arc")
  }
  local_layout_edges(edge_type, edge_engine)

  # and the routing object is checked here, before `geom_dag()` sees it, so
  # that an object that is not one names the function the user called
  check_edge_route_options(edge_route_options, call = rlang::current_env())

  if_not_tidy_daggity(.tdy_dag, ...) |>
    ggplot2::ggplot(aes_dag()) +
    geom_dag(
      size = size,
      edge_type = edge_type,
      edge_engine = edge_engine,
      edge_route = edge_route,
      edge_route_options = edge_route_options,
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
      n_edge_points = n_edge_points,
      n_node_points = n_node_points,
      unified_legend = unified_legend,
      key_glyph = key_glyph,
      text = !!rlang::enquo(text),
      label = !!rlang::enquo(label),
      node = node,
      stylized = stylized
    )
}

#' Quickly plot a DAG in a classic style
#'
#' `ggdag_classic()` is a wrapper to quickly plot DAGs in a more
#' traditional style.
#'
#' @inheritParams dag_params
#' @param ... additional arguments passed to `tidy_dagitty()`
#' @param size text size, with a default of 8.
#' @param label_rect_size specify the `fontsize` argument in
#'   `ggraph::label_rect`; default is `NULL`, in which case it is
#'   scaled relative to `size`
#' @param text_label text variable, with a default of "name"
#' @param text_col text color, with a default of "black"
#' @param use_edges A logical value. Include edges?
#'
#' @return a `ggplot`
#' @export
#'
#' @examples
#'
#' dag <- dagify(
#'   y ~ x + z2 + w2 + w1,
#'   x ~ z1 + w1,
#'   z1 ~ w1 + v,
#'   z2 ~ w2 + v,
#'   w1 ~ ~w2
#' )
#'
#' ggdag_classic(dag)
#' ggdag_classic(dag) + theme_dag_blank()
#'
#' ggdag_classic(dagitty::randomDAG(5, 0.5))
#'
#' @seealso [ggdag()]
ggdag_classic <- function(
  .tdy_dag,
  ...,
  size = 8,
  label_rect_size = NULL,
  text_label = "name",
  text_col = "black",
  use_edges = TRUE
) {
  # a classic plot draws ggraph links and arcs whatever the options say, so
  # those are the edges a DAG it lays out itself is cleared for
  local_layout_edges("link_arc", "ggraph")
  .tdy_dag <- if_not_tidy_daggity(.tdy_dag, ...)

  fontsize <- ifelse(!is.null(label_rect_size), label_rect_size, size * 3.57)

  p <- .tdy_dag |>
    ggplot2::ggplot(aes_dag()) +
    ggplot2::geom_text(
      ggplot2::aes(label = !!rlang::sym(text_label)),
      size = size,
      col = text_col
    )

  if (use_edges) {
    # a classic plot is drawn with ggraph whatever the engine option says, so
    # it reports the ggarrow-only features it drops once for the whole plot
    # and silences the report the layers make for themselves
    warn_if_ggarrow_only_ignored(pull_dag_data(.tdy_dag))

    if (
      any(
        pull_dag_data(.tdy_dag)$direction == "<->" &
          !is.na(pull_dag_data(.tdy_dag)$direction)
      )
    ) {
      p <- p +
        without_edge_route_warning(geom_dag_edges(
          ggplot2::aes(
            start_cap = ggraph::label_rect(.data$name, fontsize = fontsize),
            end_cap = ggraph::label_rect(.data$to, fontsize = fontsize)
          ),
          edge_engine = "ggraph"
        ))
    } else {
      p <- p +
        without_edge_route_warning(geom_dag_edges_link(ggplot2::aes(
          start_cap = ggraph::label_rect(.data$name, fontsize = fontsize),
          end_cap = ggraph::label_rect(.data$to, fontsize = fontsize)
        )))
    }
  }

  p
}
