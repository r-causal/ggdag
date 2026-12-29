#' Tidy a `dagitty` object
#'
#' @param .dagitty a `dagitty`
#' @param seed a numeric seed for reproducible layout generation
#' @param layout the layout to use. The default, `"time_ordered"`, uses
#'   `time_ordered_coords()` to algorithmically sort the graph by time. The
#'   `layout` option of [ggdag_options_set()] changes that default.
#'   Alternatively, name a layout available in `ggraph`, such as `"nicely"`;
#'   see [ggraph::create_layout()] for details. You can also pass the result of
#'   `time_ordered_coords()` directly: the coordinate tibble it returns when
#'   called with `.vars` and `optimize = FALSE`, or the layout function it
#'   returns otherwise.
#' @param ... optional arguments for the layout. When `layout` names a layout
#'   ggdag computes itself, an argument named after one of that layout's own
#'   arguments is passed to it: `"time_ordered"` takes the arguments of
#'   [time_ordered_coords()], so, for instance,
#'   `layout = "time_ordered", adjust_exposure_outcome = FALSE` leaves a
#'   contemporaneous exposure and outcome in the same time period. Every other
#'   argument is passed to `ggraph::create_layout()`.
#' @param use_existing_coords (Advanced). Logical. Use the coordinates produced
#'   by `dagitty::coordinates(.dagitty)`? If the coordinates are empty,
#'   `tidy_dagitty()` will generate a layout. Setting this to `FALSE` is mainly
#'   useful when the stored coordinates don't match the variables in the DAG,
#'   as can happen after recompiling a DAG.
#'
#' @details
#' The time-ordered layout keeps nodes clear of the edges as they will be
#' drawn, so it uses the `edge_type` and `edge_engine` options of
#' [ggdag_options_set()] in force when it is computed. [ggdag()] and the quick
#' plotting functions use their own `edge_type` and `edge_engine` arguments
#' instead when they lay a DAG out. That includes a DAG tidied inside the
#' call, such as `ggdag(tidy_dagitty(dag), edge_type = "arc")` or
#' `dag_saturate(dag) |> ggdag(edge_type = "arc")`, because R evaluates that
#' argument only when the plotting function first uses it. A DAG tidied
#' beforehand, as in `td <- tidy_dagitty(dag)` followed by
#' `ggdag(td, edge_type = "arc")`, keeps the layout it was given then. To lay
#' such a DAG out for arcs, set `ggdag_options_set(edge_type = "arc")` before
#' tidying it.
#'
#' The layout is kept in the tidy data. The `dagitty` object, which
#' [pull_dag()] returns, keeps the coordinates it came with, updated to the
#' layout. A DAG that came without coordinates is left without them, unless
#' `layout` is a data frame of coordinates, which the `dagitty` object then
#' stores.
#'
#' @return a `tidy_dagitty` object
#' @export
#'
#' @examples
#' library(dagitty)
#' library(ggplot2)
#'
#' dag <- dagitty("dag {
#'   Y <- X <- Z1 <- V -> Z2 -> Y
#'   Z1 <- W1 <-> W2 -> Z2
#'   X <- W1 -> Y
#'   X <- W2 -> Y
#'   X [exposure]
#'   Y [outcome]
#'   }")
#'
#' tidy_dagitty(dag)
#'
#' tidy_dagitty(dag, layout = "fr") |>
#'   ggplot(aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend)) +
#'   geom_dag_node() +
#'   geom_dag_text() +
#'   geom_dag_edges() +
#'   theme_dag()
tidy_dagitty <- function(
  .dagitty,
  seed = NULL,
  layout = ggdag_option("layout", "time_ordered"),
  ...,
  use_existing_coords = TRUE
) {
  if (!is.null(seed)) {
    local_rng_seed(seed)
  }

  .dagitty <- as_dagitty_input(.dagitty)

  if (!dagitty::is.dagitty(.dagitty)) {
    abort(
      c(
        "Input must be a {.cls dagitty} object or a single string of dagitty syntax.",
        "x" = "You provided a {.cls {class(.dagitty)}} object."
      ),
      error_class = "ggdag_type_error"
    )
  }

  check_dag_graph_type(.dagitty)

  check_acyclic(.dagitty)

  # The DAG as given, which is what the tidy object keeps unless it came with
  # coordinates of its own; see the end of this function
  input_dagitty <- .dagitty
  input_coords <- stored_coordinates(.dagitty, TRUE)
  keep_coords <- !is.null(input_coords) || is.data.frame(layout)

  dag_edges <- get_dagitty_edges(.dagitty)
  .labels <- label(.dagitty)

  # Save curved_edges before any dagitty::coordinates<- calls, which strip
  # custom attributes from the dagitty object.
  curved_edges <- attr(.dagitty, "curved_edges")

  # The axis the layers run along belongs to the coordinates: it is kept while
  # they are and replaced whenever a layout computes new ones. A DAG without
  # coordinates has none for it to describe, even one pulled from a tidy DAG,
  # which carries the axis of the layout kept in the tidy data.
  recorded_direction <- if (!is.null(input_coords)) {
    layout_direction(.dagitty)
  }

  # A layout ggdag resolves itself takes its own arguments, so those are split
  # out of `...` here; the rest go on to `ggraph::create_layout()`.
  dots <- split_layout_args(rlang::list2(...), layout)

  # Track whether we just computed coords in this call — if so, always pass

  # them to generate_layout regardless of use_existing_coords.
  computed_coords <- FALSE
  if (is.function(layout)) {
    computed <- compute_layout_coords(
      layout,
      dag_edges,
      names(.dagitty),
      dag = .dagitty
    )
    recorded_direction <- layout_direction(computed)
    dagitty::coordinates(.dagitty) <- computed
    computed_coords <- TRUE
    layout <- "nicely"
  } else if (is.data.frame(layout)) {
    recorded_direction <- layout_direction(layout)
    dagitty::coordinates(.dagitty) <- coords2list(layout)
    computed_coords <- TRUE
    layout <- "nicely"
  } else if (identical(layout, "time_ordered")) {
    existing <- dagitty::coordinates(.dagitty)
    has_coords <- !is.null(existing) &&
      !all(is.na(unlist(existing)))
    if (!isTRUE(use_existing_coords) || !has_coords) {
      # whatever the DAG was laid out with before, these coordinates replace
      # it, and only the layout that computes them names an axis
      recorded_direction <- NULL
      # The layout is built from its arguments before anything can fall
      # back, so an invalid value for one of them is an error like any other
      # rather than a message and a different layout
      time_ordered_layout <- resolve_built_in_layout(
        "time_ordered",
        dots$layout
      )
      time_ordered_coords <- tryCatch(
        compute_layout_coords(
          time_ordered_layout,
          dag_edges,
          names(.dagitty),
          dag = .dagitty
        ),
        error = function(e) {
          # The package's own errors describe a DAG or an argument the user
          # can fix, such as a time pin no ordering can satisfy. Falling back
          # would hide the problem and draw a layout the user did not ask for.
          if (inherits(e, "ggdag_error")) {
            rlang::cnd_signal(e)
          }
          inform(c(
            "!" = "Could not compute the time-ordered layout; using the {.val nicely} layout instead.",
            "i" = "Reason: {conditionMessage(e)}"
          ))
          NULL
        }
      )
      all_nodes <- names(.dagitty)
      covers_all <- !is.null(time_ordered_coords) &&
        all(all_nodes %in% names(time_ordered_coords$x))
      if (covers_all) {
        recorded_direction <- layout_direction(time_ordered_coords)
        dagitty::coordinates(.dagitty) <- time_ordered_coords
        computed_coords <- TRUE
      } else if (!is.null(time_ordered_coords)) {
        inform(c(
          "!" = "The time-ordered layout did not cover every node; using the {.val nicely} layout instead.",
          "i" = "Nodes without layout: {paste(setdiff(all_nodes, names(time_ordered_coords$x)), collapse = ', ')}"
        ))
      }
    } else {
      computed_coords <- TRUE
    }
    layout <- "nicely"
  } else {
    check_verboten_layout(layout)
    if (!isTRUE(use_existing_coords)) {
      recorded_direction <- NULL
    }
  }

  pass_coords <- computed_coords || isTRUE(use_existing_coords)
  coords_df <- rlang::exec(
    generate_layout,
    dplyr::select(dag_edges, "name", "to"),
    layout = layout,
    vertices = names(.dagitty),
    coords = if (pass_coords) dagitty::coordinates(.dagitty),
    !!!dots$rest
  )

  tidy_dag <- dag_edges |>
    tidy_dag_edges_and_coords(coords_df)

  # An edge the user has not curved keeps an `NA` curvature, which the arc
  # geom draws as a chord and the routed geom is free to route around a node.
  # Only an explicit `0` pins an edge straight through whatever sits on it.
  if (!is.null(curved_edges) && nrow(curved_edges) > 0) {
    tidy_dag$edge_curvature <- match_edge_curvature(tidy_dag, curved_edges)
  }

  # Convert dagitty control points to edge_curvature (only when using
  # dagitty's original coordinates, since control points are absolute).
  #
  # An edge whose control point sits at exactly x = 0 arrives here without a
  # control point at all: dagitty's DOT writer guards the edge position with
  # `if (e.layout_pos_x)`, which is false for 0, so it omits the `pos`
  # attribute and the control point is lost on the next round trip through the
  # DAG string. Its vertex writer tests `void 0 !== e.layout_pos_x` and keeps
  # a node at x = 0, so only edges are affected, and only in that one column.
  # A DAG built in ggdag is unaffected: curvature set here travels in the
  # `curved_edges` attribute, not in dagitty control points. The gap shows up
  # for a DAG imported from DAGitty whose curve happens to be centered on
  # x = 0, where the edge comes back straight.
  if (pass_coords && "edge_ctrl_x" %in% names(tidy_dag)) {
    ctrl_curvature <- ctrl_point_to_curvature(tidy_dag)
    if (!all(is.na(ctrl_curvature))) {
      if ("edge_curvature" %in% names(tidy_dag)) {
        na_idx <- is.na(tidy_dag$edge_curvature)
        tidy_dag$edge_curvature[na_idx] <- ctrl_curvature[na_idx]
      } else {
        tidy_dag$edge_curvature <- ctrl_curvature
      }
    }
  }

  tidy_dag$edge_ctrl_x <- NULL
  tidy_dag$edge_ctrl_y <- NULL

  # Coordinates the DAG came with, or were given as the layout, are the
  # user's, and are kept in step with the tidy data. A layout ggdag computed
  # for a DAG without coordinates stays in the tidy data, as in ggdag 0.2.13:
  # the DAG `pull_dag()` returns is the model as it was given, so code that
  # exports it does not send ggdag's layout as positions, and a layout named
  # when it is tidied again is not overridden by the one computed here.
  if (keep_coords) {
    coords <- tidy_dag |>
      dplyr::distinct(.data$name, .data$x, .data$y) |>
      coords2list()

    dagitty::coordinates(.dagitty) <- coords
    label(.dagitty) <- .labels

    # Restore curved_edges attr stripped by dagitty::coordinates<-
    if (!is.null(curved_edges)) {
      attr(.dagitty, "curved_edges") <- curved_edges
    }
  } else {
    .dagitty <- input_dagitty
  }

  # The direction the layers of the tidy data were laid out along
  attr(.dagitty, "layout_direction") <- recorded_direction

  new_tidy_dagitty(tidy_dag, .dagitty)
}


#' Convert objects into `tidy_dagitty` objects
#'
#' An alternative API and specification to [tidy_dagitty()], `as_tidy_dagitty()`
#' allows you to create `tidy_dagitty` objects from data frames and lists. There
#' is also a method for `dagitty` objects, which is a thin wrapper for
#' [tidy_dagitty()]. To create a DAG from a list, each element of the list
#' should be a character vector, and the order of the elements should be the
#' time order in which they appear in the DAG, e.g. element 1 occurs at time
#' point 1. To create a DAG from a data frame, it must contain `name` and `to`
#' columns, representing the nodes and any edges leading from the nodes. If
#' there are `x`, `y`, `xend`, and `yend` columns, they will be used as
#' coordinates. Otherwise, `layout` will be used. See [tidy_dagitty] for more
#' information about layouts. Additionally, you can specify status (one of
#' `exposure`, `outcome`, or `latent`) by including a `status` column. Any other
#' columns in the data set will also be joined to the `tidy_dagitty` data.
#'
#' @param x An object to convert into a `tidy_dagitty`: a `dagitty` object, a
#'   data frame of edges, or a list of character vectors representing
#'   successive time points.
#' @param layout the layout to use. For a `dagitty` object or a data frame,
#'   the default is the `layout` option of [ggdag_options_set()], which is
#'   `"time_ordered"` unless you set it. A list of time points is a time order,
#'   so it is laid out with `"time_ordered"` whatever the option says. See
#'   [tidy_dagitty()] for the other layouts you can name or pass.
#' @inheritParams tidy_dagitty
#' @inheritParams dagify
#' @param saturate Logical. For a data frame, add an edge from each node to
#'   every node later in the time order? A list of time points always gives a
#'   saturated DAG; with a list, `saturate = FALSE` is ignored with a warning.
#'
#' @return a `tidy_dagitty` object
#' @export
#'
#' @examples
#'
#' data.frame(name = c("c", "c", "x"), to = c("x", "y", "y")) |>
#'   as_tidy_dagitty()
#'
#' time_points <- list(c("a", "b", "c"), "d", c("e", "f", "g"), "z")
#'
#' time_points |>
#'   # create a saturated, time-ordered DAG
#'   as_tidy_dagitty() |>
#'   # remove the edge from `c` to `f`
#'   dag_prune(c("c" = "f"))
#'
#' @seealso [tidy_dagitty()], [pull_dag()]
as_tidy_dagitty <- function(x, ...) {
  UseMethod("as_tidy_dagitty")
}

#' @export
#' @rdname as_tidy_dagitty
as_tidy_dagitty.dagitty <- function(
  x,
  seed = NULL,
  layout = ggdag_option("layout", "time_ordered"),
  ...
) {
  tidy_dagitty(x, seed = seed, layout = layout, ...)
}

#' @export
#' @rdname as_tidy_dagitty
as_tidy_dagitty.data.frame <- function(
  x,
  exposure = NULL,
  outcome = NULL,
  latent = NULL,
  labels = NULL,
  coords = NULL,
  seed = NULL,
  layout = ggdag_option("layout", "time_ordered"),
  saturate = FALSE,
  ...
) {
  if (!is.null(seed)) {
    local_rng_seed(seed)
  }

  # the axis the layers run along belongs to the coordinates the data is laid
  # out with, so the layout is resolved here, whether it was handed in or is
  # about to be computed, and the coordinates are passed on rather than
  # computed a second time. Data that arrives with its coordinates is laid
  # out by them, and `prep_dag_data()` never reaches for the ones handed in,
  # so a grid it leaves unused names no axis.
  rebuilding <- incomplete_coordinates(x)

  # A layout ggdag resolves itself takes its own arguments, such as
  # `force_y`, so those are split out of `...` here; the rest go on to
  # `ggraph::create_layout()`.
  dots <- split_layout_args(rlang::list2(...), layout)

  if (rebuilding && is.null(coords)) {
    coords <- rebuilt_coordinates(
      dplyr::ungroup(x),
      layout,
      dag = NULL,
      layout_args = dots$layout
    )$coords
  }

  recorded_direction <- if (rebuilding) layout_direction(coords) else NULL

  tidy_dag <- rlang::exec(
    prep_dag_data,
    x,
    layout = layout,
    coords = coords,
    !!!dots$rest
  )
  .dagitty <- compile_dag_from_df(x)

  if ("status" %in% names(tidy_dag)) {
    dagitty::exposures(.dagitty) <- return_status(tidy_dag, "exposure")
    dagitty::outcomes(.dagitty) <- return_status(tidy_dag, "outcome")
    dagitty::latents(.dagitty) <- return_status(tidy_dag, "latent")
  }

  if (!is.null(exposure)) {
    dagitty::exposures(.dagitty) <- exposure
  }

  if (!is.null(outcome)) {
    dagitty::outcomes(.dagitty) <- outcome
  }

  if (!is.null(latent)) {
    dagitty::latents(.dagitty) <- latent
  }

  if ("adjusted" %in% names(tidy_dag)) {
    .adjusted <- dplyr::filter(tidy_dag, .data$adjusted == "adjusted") |>
      dplyr::pull(.data$name) |>
      empty2list()

    dagitty::adjustedNodes(.dagitty) <- .adjusted
  }

  all_node_coords <- dplyr::bind_rows(
    tidy_dag |> dplyr::select("name", "x", "y"),
    tidy_dag |>
      dplyr::filter(!is.na(.data$to)) |>
      dplyr::transmute(name = .data$to, x = .data$xend, y = .data$yend)
  ) |>
    dplyr::distinct(.data$name, .keep_all = TRUE)

  dagitty::coordinates(.dagitty) <- coords2list(all_node_coords)

  # `dagitty::coordinates<-` rebuilds the object and strips custom attributes,
  # so labels and the axis the layout ran along have to be set afterwards
  if (!is.null(labels)) {
    label(.dagitty) <- labels
  }

  .dagitty <- set_layout_direction(.dagitty, recorded_direction)

  .tdy_dagitty <- new_tidy_dagitty(tidy_dag, .dagitty)

  if (isTRUE(saturate)) {
    .tdy_dagitty <- dag_saturate(.tdy_dagitty, use_existing_coords = TRUE)
  }

  .tdy_dagitty
}

#' @export
#' @rdname as_tidy_dagitty
as_tidy_dagitty.list <- function(
  x,
  exposure = NULL,
  outcome = NULL,
  latent = NULL,
  labels = NULL,
  coords = NULL,
  seed = NULL,
  layout = "time_ordered",
  saturate = TRUE,
  ...
) {
  if (!is.null(seed)) {
    local_rng_seed(seed)
  }

  if (isFALSE(saturate)) {
    warn(
      c(
        "{.arg saturate} is ignored for a list of time points.",
        "i" = "A list of time points always builds a saturated DAG. Use
               {.fn dag_prune} to remove edges from it."
      ),
      warning_class = "ggdag_saturate_ignored_warning"
    )
  }

  if (length(x) == 0) {
    abort(
      c(
        "{.arg x} must contain at least one time point.",
        "x" = "You supplied an empty list.",
        "i" = "Each element of {.arg x} is a time point, and the DAG is
               saturated: each node points at every node of every later time
               point."
      ),
      error_class = "ggdag_type_error"
    )
  }

  # character positions so cli pluralizes on how many are empty, not on the
  # position of the single empty one
  empty_time_points <- as.character(which(lengths(x) == 0))
  if (length(empty_time_points) > 0) {
    abort(
      c(
        "Every time point in {.arg x} must name at least one node.",
        "x" = "Time point{?s} {empty_time_points} {?is/are} empty.",
        "i" = "Each element of {.arg x} is a time point, and the DAG is
               saturated: each node points at every node of every later time
               point."
      ),
      error_class = "ggdag_type_error"
    )
  }

  time_points_to_edges(x) |>
    as_tidy_dagitty(
      exposure = exposure,
      outcome = outcome,
      latent = latent,
      labels = labels,
      coords = coords,
      seed = seed,
      layout = layout,
      ...
    )
}

#' Complete a list of time points into a saturated edge list
#'
#' Each time point's nodes point at every node of every later time point. A
#' single time point has no future to point at, so its nodes stand alone as
#' node-only rows, and no time points at all give an empty edge list.
#'
#' @param time_points A list of character vectors, one per time point.
#' @return A data frame with `name` and `to` columns.
#' @noRd
time_points_to_edges <- function(time_points) {
  if (length(time_points) == 0) {
    return(tibble::tibble(name = character(), to = character()))
  }

  if (length(time_points) == 1) {
    return(tibble::tibble(
      name = as.character(time_points[[1]]),
      to = NA_character_
    ))
  }

  purrr::map(
    seq_len(length(time_points) - 1),
    saturate_edges,
    time_points = time_points
  ) |>
    dplyr::bind_rows()
}

saturate_edges <- function(.x, time_points) {
  current_elements <- time_points[[.x]]
  future_elements <- unlist(time_points[(.x + 1):length(time_points)])
  expand.grid(
    name = current_elements,
    to = future_elements,
    stringsAsFactors = FALSE
  )
}

new_tidy_dagitty <- function(tidy_dag, .dagitty) {
  .tdy_dag <- list(data = tidy_dag, dag = .dagitty)
  class(.tdy_dag) <- "tidy_dagitty"
  if (has_labels(.dagitty)) {
    label(.tdy_dag) <- label(.dagitty)
  }

  .tdy_dag
}

tidy_dag_edges_and_coords <- function(dag_edges, coords_df) {
  if ("direction" %nin% names(dag_edges)) {
    dag_edges$direction <- "->"
  }

  dag_edges |>
    dplyr::mutate(
      name = as.character(.data$name),
      to = as.character(.data$to),
      direction = factor(
        .data$direction,
        levels = c("->", "<->", "--"),
        exclude = NA
      )
    ) |>
    (\(x) ggdag_left_join(coords_df, x, by = "name"))() |>
    ggdag_left_join(
      coords_df |> dplyr::select("name", "x", "y"),
      by = c("to" = "name"),
      suffix = c("", "end")
    ) |>
    dplyr::select(
      "name",
      "x",
      "y",
      "direction",
      "to",
      "xend",
      "yend",
      dplyr::everything()
    )
}

ctrl_point_to_curvature <- function(data) {
  has_ctrl <- !is.na(data$edge_ctrl_x) & !is.na(data$edge_ctrl_y)
  if (!any(has_ctrl)) {
    return(rep(NA_real_, nrow(data)))
  }

  curvature <- rep(NA_real_, nrow(data))
  idx <- which(has_ctrl)

  dx <- data$xend[idx] - data$x[idx]
  dy <- data$yend[idx] - data$y[idx]
  edge_len <- sqrt(dx^2 + dy^2)

  mx <- (data$x[idx] + data$xend[idx]) / 2
  my <- (data$y[idx] + data$yend[idx]) / 2

  # Signed perpendicular distance from edge midpoint to control point.
  # The raw ratio 2*d/L maps directly to grid::curveGrob curvature, but

  # curveGrob uses xsplines which produce extreme artifacts for |curvature| > 1.
  # Compress with atan to keep values in [-1, 1] while preserving direction
  # and approximate linearity for small curvatures.
  d <- ((data$edge_ctrl_x[idx] - mx) * dy - (data$edge_ctrl_y[idx] - my) * dx) /
    edge_len
  raw <- 2 * d / edge_len

  curvature[idx] <- atan(raw) * 2 / pi
  curvature[idx][edge_len == 0] <- NA_real_
  curvature
}

generate_layout <- function(.df, layout, vertices = NULL, coords = NULL, ...) {
  ig <- igraph::graph_from_data_frame(.df, vertices = vertices)

  if (is.null(coords)) {
    no_existing_coords <- TRUE
  } else {
    no_existing_coords <- coords |>
      purrr::map_lgl(\(.x) all(is.na(.x))) |>
      all()
  }

  if (no_existing_coords) {
    ggraph_layout <- ggraph_create_layout(
      ig,
      layout = layout,
      ...
    )
  } else {
    nodes <- names(igraph::V(ig))
    coords$x <- coords$x[nodes]
    coords$y <- coords$y[nodes]
    coords <- complete_coords(coords, ig, nodes, layout, ...)
    # node names live in the `name` column; carrying them on the coordinate
    # vectors as well leaves the columns named, unlike every other layout
    ggraph_layout <- ggraph_create_layout(
      ig,
      layout = "manual",
      x = unname(coords$x),
      y = unname(coords$y),
      ...
    )
  }

  layout_df <- ggraph_layout |>
    dplyr::select("name", "x", "y", "circular") |>
    dplyr::as_tibble()

  # Remove circular column if all values are FALSE (issue #119)
  if (!any(layout_df$circular)) {
    layout_df$circular <- NULL
  }

  layout_df
}

#' Fill in coordinates for nodes the user did not supply
#'
#' Partial coordinates would otherwise reach `dagitty::coordinates<-` as `NA`,
#' which fails in dagitty's JavaScript engine. Instead, run the requested layout
#' for the whole graph and keep the positions the user did supply.
#'
#' @param coords A list with `x` and `y`, both named by node.
#' @param ig The `igraph` object being laid out.
#' @param nodes The node names, in `ig` order.
#' @param layout The requested layout.
#' @return `coords`, with no missing values.
#' @noRd
complete_coords <- function(coords, ig, nodes, layout, ...) {
  missing_coords <- is.na(coords$x) | is.na(coords$y)
  if (!any(missing_coords)) {
    return(coords)
  }

  inform(c(
    "!" = "Coordinates cover only some nodes; generating positions for the rest.",
    "i" = "Nodes without coordinates: {paste(nodes[missing_coords], collapse = ', ')}"
  ))

  # a manual layout can't generate the missing positions, and "time_ordered" is
  # resolved by ggdag rather than ggraph, so fall back for both
  auto_layout <- if (
    is.character(layout) && layout %nin% c("manual", "time_ordered")
  ) {
    layout
  } else {
    "nicely"
  }

  generated <- ggraph_create_layout(ig, layout = auto_layout, ...)
  idx <- match(nodes[missing_coords], generated$name)
  coords$x[missing_coords] <- generated$x[idx]
  coords$y[missing_coords] <- generated$y[idx]

  coords
}

check_verboten_layout <- function(layout) {
  if (!is.character(layout)) {
    return(invisible())
  }
  #  the misspelling stays blocked alongside the real ggraph layout name, which
  #  positions a node once per branch and so duplicates any node with more than
  #  one path into it
  if (layout %in% c("dendogram", "dendrogram")) {
    abort(
      c(
        "Layout type {.val {layout}} is not supported in ggdag.",
        "i" = "See {.help ggraph::create_layout} for available layouts."
      )
    )
  }
}

#' Test for object class for tidy_dagitty
#'
#' @param x object to be tested
#'
#' @return `TRUE` if `x` inherits from `tidy_dagitty`, otherwise `FALSE`.
#' @examples
#' dag <- dagify(y ~ x + z, x ~ z)
#' is.tidy_dagitty(dag)
#' is.tidy_dagitty(tidy_dagitty(dag))
#' @export
is.tidy_dagitty <- function(x) {
  inherits(x, "tidy_dagitty")
}

#' Fortify a `tidy_dagitty` object for `ggplot2`
#'
#' @param model an object of class `tidy_dagitty` or `dagitty`
#' @param data (not used)
#' @param ... (not used)
#'
#' @return A tibble of the DAG's nodes, edges, and coordinates for plotting.
#' @examples
#' library(ggplot2)
#' dag <- dagify(y ~ x + z, x ~ z)
#' fortify(dag)
#' @export
#' @importFrom ggplot2 fortify
#'
#' @rdname fortify
#' @name fortify
fortify.tidy_dagitty <- function(model, data = NULL, ...) {
  pull_dag_data(model)
}

#' @rdname fortify
#' @export
fortify.dagitty <- function(model, data = NULL, ...) {
  model |>
    tidy_dagitty() |>
    pull_dag_data()
}

#' Convert a `tidy_dagitty` object to data.frame
#'
#' @param x an object of class `tidy_dagitty`
#' @param row.names NULL or a character vector giving the row names for the data
#'   frame. Missing values are not allowed.
#' @param optional logical. If TRUE, setting row names and converting column
#'   names (to syntactic names: see make.names) is optional. Note that all of
#'   R's base package `as.data.frame()` methods use optional only for column names
#'   treatment, basically with the meaning of `data.frame(*, check.names =
#'   !optional)`
#' @param ... optional arguments passed to `as.data.frame()`
#'
#' @return A data frame containing the tidy DAG data.
#' @examples
#' dag <- dagify(y ~ x + z, x ~ z)
#' tidy_dag <- tidy_dagitty(dag)
#' as.data.frame(tidy_dag)
#' @export
as.data.frame.tidy_dagitty <- function(
  x,
  row.names = NULL,
  optional = FALSE,
  ...
) {
  as.data.frame(
    pull_dag_data(x),
    row.names = row.names,
    optional = optional,
    ...
  )
}

#' Convert a `tidy_dagitty` object to tbl_df
#'
#' @inheritParams dag_params
#'
#' @return A tibble containing the tidy DAG data.
#' @examples
#' dag <- dagify(y ~ x + z, x ~ z)
#' tidy_dag <- tidy_dagitty(dag)
#' tbl_df.tidy_dagitty(tidy_dag)
#' @export
#' @importFrom dplyr tbl_df
tbl_df.tidy_dagitty <- function(.tdy_dag) {
  pull_dag_data(.tdy_dag)
}

#' Convert a `tidy_dagitty` object to tbl
#'
#' @param x an object of class `tidy_dagitty`
#' @param row.names NULL or a character vector giving the row names for the data
#'   frame. Missing values are not allowed.
#' @param optional logical. If TRUE, setting row names and converting column
#'   names (to syntactic names: see make.names) is optional. Note that all of
#'   R's base package `as.data.frame()` methods use optional only for column names
#'   treatment, basically with the meaning of `data.frame(*, check.names =
#'   !optional)`
#' @param ... optional arguments passed to [`dplyr::as_tibble()`]
#'
#' @return A tibble containing the tidy DAG data.
#' @examples
#' dag <- dagify(y ~ x + z, x ~ z)
#' tidy_dag <- tidy_dagitty(dag)
#' dplyr::as_tibble(tidy_dag)
#' @export
#' @method as.tbl tidy_dagitty
#' @importFrom dplyr as.tbl as_tibble
as.tbl.tidy_dagitty <- function(x, row.names = NULL, optional = FALSE, ...) {
  dplyr::as.tbl(
    pull_dag_data(x),
    row.names = row.names,
    optional = optional,
    ...
  )
}

#' @export
#' @rdname as.tbl.tidy_dagitty
as_tibble.tidy_dagitty <- function(x, row.names = NULL, optional = FALSE, ...) {
  dplyr::as_tibble(
    pull_dag_data(x),
    row.names = row.names,
    optional = optional,
    ...
  )
}

# Helper function to combine pillar subtle styling with cli formatting
subtle_inline <- function(text, .envir = parent.frame()) {
  pillar::style_subtle(cli::format_inline(text, .envir = .envir))
}

#' Provide a succinct summary of a tidy_dagitty object
#'
#' @param x an object of class `tidy_dagitty`
#' @param ... Ignored
#'
#' @return A named character vector
#' @examples
#' dag <- dagify(y ~ x + z, x ~ z)
#' tidy_dag <- tidy_dagitty(dag)
#' pillar::tbl_sum(tidy_dag)
#' @export
#' @keywords internal
#' @importFrom pillar tbl_sum
tbl_sum.tidy_dagitty <- function(x, ...) {
  coll <- function(x, ...) paste(x, collapse = ", ", ...)

  # Get DAG component once
  dag <- pull_dag(x)

  # Get counts from DAG component
  node_count <- length(names(dag))
  edge_count <- nrow(dagitty::edges(dag))

  # Proper pluralization
  node_text <- if (node_count == 1) "node" else "nodes"
  edge_text <- if (edge_count == 1) "edge" else "edges"

  summary_info <- c(
    "A `dagitty` DAG with" = paste0(
      node_count,
      " ",
      node_text,
      " and ",
      edge_count,
      " ",
      edge_text
    )
  )

  if (has_exposure(x)) {
    summary_info <- c(summary_info, "Exposure" = coll(dagitty::exposures(dag)))
  }

  if (has_outcome(x)) {
    summary_info <- c(summary_info, "Outcome" = coll(dagitty::outcomes(dag)))
  }

  if (has_latent(x)) {
    summary_info <- c(
      summary_info,
      "Latent" = coll(dagitty::latents(dag))
    )
  }

  if (has_collider_path(x)) {
    summary_info <- c(
      summary_info,
      "Paths opened by conditioning on a collider" = coll(collider_paths(x))
    )
  }

  # Check for special analysis results
  data <- pull_dag_data(x)

  # Adjustment sets
  if (all(c("adjusted", "set") %in% names(data))) {
    unique_sets <- unique(data$set)
    n_sets <- length(unique_sets)

    # A DAG with no adjustment set carries a label in place of a set
    if (identical(unique_sets, no_adjustment_set_label)) {
      summary_info <- c(
        summary_info,
        "Adjustment sets" = "none (no set closes every backdoor path)"
      )
    } else {
      set_text <- if (n_sets == 1) "set" else "sets"
      summary_info <- c(
        summary_info,
        "Adjustment sets" = paste0(
          n_sets,
          " ",
          set_text,
          ": ",
          paste(unique_sets, collapse = ", ")
        )
      )
    }
  }

  # Paths. `dagitty::paths()` needs both endpoints, which the DAG does not carry
  # when they were given to `dag_paths()` directly, and a summary line is never
  # worth failing a print method over
  if (
    all(c("path", "set") %in% names(data)) && has_exposure(x) && has_outcome(x)
  ) {
    paths_obj <- tryCatch(dagitty::paths(dag), error = function(e) NULL)

    if (!is.null(paths_obj) && length(paths_obj$paths) > 0) {
      # `dagitty` returns an empty description for a path it cannot print
      open_paths <- paths_obj$paths[paths_obj$open & nzchar(paths_obj$paths)]

      if (length(open_paths) > 0) {
        # Format paths with curly braces
        formatted_paths <- paste0("{", open_paths, "}")

        path_text <- if (length(open_paths) == 1) "open path" else "open paths"
        summary_info <- c(
          summary_info,
          "Paths" = paste0(
            length(open_paths),
            " ",
            path_text,
            ": ",
            paste(formatted_paths, collapse = ", ")
          )
        )
      } else {
        # No open paths
        summary_info <- c(summary_info, "Paths" = "0 open paths")
      }
    }
  }

  summary_info
}

#' Format a `tidy_dagitty` object
#'
#' @param x an object of class `tidy_dagitty`
#' @param ... optional arguments passed to format
#' @param n Number of rows to show
#' @param width Width of output
#' @param n_extra Number of extra columns to print
#'
#' @return Character vector of formatted output
#' @examples
#' dag <- dagify(y ~ x + z, x ~ z)
#' tidy_dag <- tidy_dagitty(dag)
#' format(tidy_dag)
#' @export
#' @keywords internal
format.tidy_dagitty <- function(
  x,
  ...,
  n = NULL,
  width = NULL,
  n_extra = NULL
) {
  # Get the header from tbl_sum
  header <- tbl_sum(x)

  # Add DAG section header
  formatted_output <- subtle_inline("# {.strong DAG:}")

  # Format the header
  for (i in seq_along(header)) {
    formatted_output <- c(
      formatted_output,
      subtle_inline("# {names(header)[i]}: {header[i]}")
    )
  }

  # Add separator
  formatted_output <- c(formatted_output, pillar::style_subtle("#"))

  # Add Data section header
  formatted_output <- c(formatted_output, subtle_inline("# {.strong Data:}"))

  # Format the data using pillar's format for the tibble
  data_formatted <- format(
    pull_dag_data(x),
    n = n,
    width = width,
    n_extra = n_extra,
    ...
  )

  # Combine everything
  c(formatted_output, data_formatted, pillar::style_subtle("#"))
}

#' @export
#' @keywords internal
#' @importFrom pillar tbl_format_footer
tbl_format_footer.tidy_dagitty <- function(x, setup, ...) {
  # Add our custom footer
  # `{.help}` adds the topic name in parentheses when the console can't show
  # links, so the plain console gets the bare function names instead.
  info_line <- if (isTRUE(cli::ansi_hyperlink_types()$help)) {
    subtle_inline(
      "# {cli::symbol$info} Use {.help [{.fn pull_dag}](ggdag::pull_dag)} to retrieve the DAG object and {.help [{.fn pull_dag_data}](ggdag::pull_dag_data)} for the data frame"
    )
  } else {
    subtle_inline(
      "# {cli::symbol$info} Use {.fn pull_dag} to retrieve the DAG object and {.fn pull_dag_data} for the data frame"
    )
  }

  info_line
}

#' Print a `tidy_dagitty`
#'
#' @param x an object of class `tidy_dagitty`
#' @param ... optional arguments passed to `format()`
#'
#' @return `x`, invisibly.
#' @examples
#' dag <- dagify(y ~ x + z, x ~ z)
#' tidy_dag <- tidy_dagitty(dag)
#' print(tidy_dag)
#' @export
print.tidy_dagitty <- function(x, ...) {
  # Use pillar's formatting system to include footer
  formatted <- format(x, ...)

  # Add footer
  footer <- tbl_format_footer(x, setup = NULL)

  writeLines(c(formatted, footer))
  invisible(x)
}

#  not available in the current CRAN version of dagitty
# is_acyclic <- function(g) {
#   dagitty::isAcyclic(g)
# }

#' Manipulate DAG coordinates
#'
#' @param coord_list a named list of coordinates
#' @param coord_df a data.frame with columns x, y, and name
#'
#' @return either a list or a data.frame with DAG node coordinates
#' @export
#'
#' @examples
#' library(dagitty)
#' coords <- list(
#'   x = c(A = 1, B = 2, D = 3, C = 3, F = 3, E = 4, G = 5, H = 5, I = 5),
#'   y = c(A = 0, B = 0, D = 1, C = 0, F = -1, E = 0, G = 1, H = 0, I = -1)
#' )
#' coord_df <- coords2df(coords)
#' coords2list(coord_df)
#'
#' x <- dagitty("dag{
#'              G <-> H <-> I <-> G
#'              D <- B -> C -> I <- F <- B <- A
#'              H <- E <- C -> G <- D
#'              }")
#' coordinates(x) <- coords2list(coord_df)
#'
#' @rdname coordinates
#' @name coordinates
coords2df <- function(coord_list) {
  coord_names <- names(coord_list)
  if (!all(c("x", "y") %in% coord_names)) {
    detail <- if (is.null(coord_names)) {
      "The list you provided has no names."
    } else {
      "The list you provided is named {.val {coord_names}}."
    }

    abort(
      c(
        "{.arg coord_list} must be a list with elements named {.val x} and
         {.val y}.",
        "x" = detail
      ),
      error_class = "ggdag_type_error"
    )
  }

  #  select by name: the elements of a named list can come in either order
  coord_df <- purrr::map(coord_list[c("x", "y")], tibble::enframe) |>
    purrr::reduce(ggdag_left_join, by = "name")
  names(coord_df) <- c("name", "x", "y")
  coord_df
}

#' @rdname coordinates
#' @export
coords2list <- function(coord_df) {
  x <- coord_df |>
    dplyr::select("name", "x") |>
    tibble::deframe()
  y <- coord_df |>
    dplyr::select("name", "y") |>
    tibble::deframe()
  list(x = x, y = y)
}
