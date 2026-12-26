#' DAG Nodes
#'
#' `geom_dag_node` and `geom_dag_point` are very similar to
#' [ggplot2::geom_point] but with a few defaults changed. `geom_dag_node` is
#' slightly stylized and includes an internal white circle, while
#' `geom_dag_point` plots a single point.
#'
#' @return A ggplot2 layer that draws DAG nodes.
#' @export
#'
#' @inheritParams ggplot2::geom_point
#' @param key_glyph A function to use for drawing the legend key glyph for nodes.
#'   If `NULL` (the default), the glyph is chosen automatically based on the
#'   `unified_legend` setting. When provided, this overrides the automatic
#'   selection. Common options include `draw_key_dag_point`,
#'   `draw_key_dag_combined`, and `draw_key_dag_collider`.
#'
#' @section Aesthetics: `geom_dag_node` and `geom_dag_point` understand the
#'   following aesthetics (required aesthetics are in bold):
#'
#'   - **x**
#'   - **y**
#'   - alpha
#'   - colour
#'   - fill
#'   - shape
#'   - size
#'   - stroke
#'
#'   `geom_dag_node` also accepts:
#'
#'   - internal_colour
#'
#' @examples
#' library(ggplot2)
#' g <- dagify(m ~ x + y, y ~ x)
#' p <- g |>
#'   tidy_dagitty() |>
#'   ggplot(aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend)) +
#'   geom_dag_edges() +
#'   theme_dag()
#'
#' p +
#'   geom_dag_node() +
#'   geom_dag_text()
#'
#' p +
#'   geom_dag_point() +
#'   geom_dag_text()
#' @rdname node_point
#' @name Nodes
geom_dag_node <- function(
  mapping = NULL,
  data = NULL,
  position = "identity",
  ...,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE,
  key_glyph = NULL
) {
  ggplot2::layer(
    data = data,
    mapping = mapping,
    stat = StatNodes,
    geom = GeomDagNode,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    key_glyph = key_glyph,
    params = list(
      na.rm = na.rm,
      ...
    )
  )
}

#' @export
#' @rdname node_point
geom_dag_point <- function(
  mapping = NULL,
  data = NULL,
  position = "identity",
  ...,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE,
  key_glyph = NULL
) {
  ggplot2::layer(
    data = data,
    mapping = mapping,
    stat = StatNodes,
    geom = GeomDagPoint,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    key_glyph = key_glyph,
    params = list(
      na.rm = na.rm,
      ...
    )
  )
}

#' Node text
#'
#' @inheritParams ggplot2::geom_text
#' @param nudge_x,nudge_y Horizontal and vertical adjustment to nudge labels by.
#'
#' @section Aesthetics:
#' `geom_dag_text()` understands the following aesthetics (required aesthetics
#' are in bold):
#'
#' - **x**
#' - **y**
#' - label (defaults to the node name)
#' - alpha
#' - angle
#' - colour
#' - family
#' - fontface
#' - group
#' - hjust
#' - lineheight
#' - size
#' - vjust
#'
#' @return A layer that draws text at the DAG nodes.
#' @export
#'
#' @examples
#' library(ggplot2)
#' g <- dagify(m ~ x + y, y ~ x)
#' g |>
#'   tidy_dagitty() |>
#'   ggplot(aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend)) +
#'   geom_dag_point() +
#'   geom_dag_edges() +
#'   geom_dag_text() +
#'   theme_dag()
geom_dag_text <- function(
  mapping = NULL,
  data = NULL,
  stat = "identity",
  position = "identity",
  ...,
  parse = FALSE,
  nudge_x = 0,
  nudge_y = 0,
  check_overlap = FALSE,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
) {
  if (!missing(nudge_x) || !missing(nudge_y)) {
    if (!missing(position)) {
      abort(
        "Specify either {.arg position} or {.arg nudge_x}/{.arg nudge_y}, not both."
      )
    }

    position <- ggplot2::position_nudge(nudge_x, nudge_y)
  }

  stat_to_use <- if (identical(stat, "identity")) StatNodes else stat

  layer <- ggplot2::layer(
    data = data,
    mapping = mapping,
    stat = stat_to_use,
    geom = GeomDagText,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list(
      parse = parse,
      check_overlap = check_overlap,
      na.rm = na.rm,
      ...
    )
  )

  dag_layer(layer, default_label = TRUE)
}

#' Node text labels
#'
#' @inheritParams ggplot2::geom_label
#' @param nudge_x,nudge_y Horizontal and vertical adjustment to nudge labels by.
#'
#' @section Aesthetics:
#' `geom_dag_label()` understands the following aesthetics (required aesthetics
#' are in bold):
#'
#' - **x**
#' - **y**
#' - label (defaults to the node name)
#' - alpha
#' - angle
#' - colour
#' - family
#' - fontface
#' - group
#' - hjust
#' - lineheight
#' - size
#' - vjust
#'
#' @return A layer that draws boxed labels at the DAG nodes.
#' @export
#'
#' @examples
#' library(ggplot2)
#' library(ggraph)
#' g <- dagify(m ~ x + y, y ~ x)
#'
#' ggdag(g, use_text = FALSE) + geom_dag_label()
#'
#' g |>
#'   tidy_dagitty() |>
#'   ggplot(aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend)) +
#'   geom_dag_edges(aes(
#'     start_cap = label_rect(name, padding = margin(2.5, 2.5, 2.5, 2.5, "mm")),
#'     end_cap = label_rect(to, padding = margin(2.5, 2.5, 2.5, 2.5, "mm"))
#'   )) +
#'   geom_dag_label(size = 5, fill = "black", color = "white") +
#'   theme_dag()
geom_dag_label <- function(
  mapping = NULL,
  data = NULL,
  stat = "identity",
  position = "identity",
  ...,
  parse = FALSE,
  nudge_x = 0,
  nudge_y = 0,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
) {
  if (!missing(nudge_x) || !missing(nudge_y)) {
    if (!missing(position)) {
      abort(
        "Specify either {.arg position} or {.arg nudge_x}/{.arg nudge_y}, not both."
      )
    }

    position <- ggplot2::position_nudge(nudge_x, nudge_y)
  }

  stat_to_use <- if (identical(stat, "identity")) StatNodes else stat

  layer <- ggplot2::layer(
    data = data,
    mapping = mapping,
    stat = stat_to_use,
    geom = ggplot2::GeomLabel,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list(
      parse = parse,
      na.rm = na.rm,
      ...
    )
  )

  dag_layer(layer, default_label = TRUE)
}

#' Repulsive textual annotations
#'
#' These functions are minor modifications of those in the ggrepel package.
#' `geom_dag_text_repel()` adds text directly to the plot.
#' `geom_dag_label_repel()` draws a rectangle underneath the text, making it
#' easier to read. The text labels repel away from each other and away from the
#' data points. `geom_dag_label_repel2()` is a slightly stylized version of
#' `geom_dag_label_repel()` that often looks better on DAGs.
#' `geom_dag_text_repel2()` is a slightly stylized version of
#' `geom_dag_text_repel()` that often looks better on DAGs.
#'
#' @inheritParams ggrepel::geom_text_repel
#' @inheritParams ggrepel::geom_label_repel
#' @param fontface A character vector. Default is "bold"
#' @param linewidth Width of the label border in `geom_dag_label_repel2()`.
#'   Default is 0 (no border). Set to a positive value to show borders.
#' @param node_size The size of the DAG nodes, used to compute the
#'   `point.size` aesthetic so that labels repel from the node boundary
#'   rather than the node center, and to size the skeleton discs described
#'   under Details. Defaults to `NULL`, which auto-discovers the size from a
#'   node layer (`geom_dag_node()` or `geom_dag_point()`) already added to the
#'   plot. Falls back to 16 if no node layer is found.
#' @param n_edge_points Number of invisible points to interpolate along each
#'   edge. These "fake" points participate in ggrepel's repulsion calculation
#'   so that labels avoid overlapping edges. Defaults to `NULL`, which uses
#'   the `StatNodesRepel` default of 50. Set to 0 to disable edge-aware
#'   repulsion.
#' @param n_node_points Target number of invisible points filling the disc
#'   that covers each node: a center point plus four concentric rings. Each
#'   ring holds at least six points, so every value from 1 to 16 gives the
#'   same 25 points per node and the parameter only starts to take effect
#'   above 16. Defaults to `NULL`, which uses the `StatNodesRepel` default of
#'   12. Set to 0 to disable node skeleton repulsion.
#' @param box.padding Amount of padding around the label's bounding box, as a
#'   unit or number. Defaults to 0.5 lines, and to 0.75 in
#'   `geom_dag_label_repel2()` and `geom_dag_text_repel2()`.
#' @param point.padding Amount of padding around the labeled node, as a unit
#'   or number. Defaults to 0.5 lines.
#' @param min.segment.length Skip drawing segments shorter than this, as a
#'   unit or number. Defaults to 1 line; set to 0 to always draw segments.
#' @param max.overlaps Exclude a label when it overlaps too many other things.
#'   Defaults to `Inf`, so every label is drawn.
#' @param force_pull Force of attraction between a label and its node.
#'   Defaults to 2, which holds labels closer to their nodes than ggrepel's
#'   default of 1.
#' @param max.time Maximum number of seconds to spend resolving overlaps.
#'   Defaults to 30, a safety limit well beyond what `max.iter` needs on DAGs
#'   of a realistic size, so the iteration cap rather than the wall clock ends
#'   the simulation. A simulation cut short by `max.time` stops wherever the
#'   clock runs out, which depends on the speed and load of the machine.
#' @param max.iter Maximum number of iterations to try to resolve overlaps.
#'   Defaults to 3000, which draws a DAG of 40 labeled nodes in about 2 to
#'   4 seconds and one of 60 in about 5 to 9. The drawing time grows in
#'   proportion to `max.iter`, so on a large DAG a lower value draws faster,
#'   with labels that have had less time to settle; a higher one lets them
#'   settle more fully.
#' @param seed Random seed for the repel simulation. Defaults to 1234, so the
#'   same plot drawn at the same size places its labels the same way in every
#'   session, as long as `max.iter` rather than `max.time` ends the
#'   simulation. Set to `NA` for ggrepel's default behavior, a new arrangement
#'   on every draw.
#' @param segment.color,segment.size See [ggrepel::geom_text_repel()]
#' @param segment.alpha Opacity of the line segment, from 0 to 1. The default is
#'   1. Set to `NULL` to use ggrepel's default.
#'
#' @details
#' These geoms are wrappers around [ggrepel::geom_text_repel()] and
#' [ggrepel::geom_label_repel()] that use the custom `StatNodesRepel`
#' for better handling of DAG data. All arguments available in ggrepel
#' functions are supported.
#'
#' The text comes from the `label` aesthetic. When neither the layer nor the
#' plot maps one, these geoms draw the labels the DAG carries, and fall back
#' to the node names when it carries none. Mapping `label` yourself, on the
#' layer or on the plot, overrides both.
#'
#' Labels are kept off nodes and edges by two mechanisms. The `point.size`
#' aesthetic, computed from `node_size`, is converted by ggrepel at draw time
#' and so describes the same circle at every device size. The invisible points
#' along edges and the disc filling each node, on the other hand, are placed in
#' data units: the disc radius is `node_size` times the average spread of the
#' nodes divided by 400 (the same divisor sizes the debug overlay described in
#' [ggdag_options_set()]). Because the panel converts data units to
#' millimeters at drawing time, that disc is congruent with the drawn node only
#' on a panel about 180 mm wide. On a narrower device the disc is smaller than
#' the node it stands for and a label may come to rest on the node; on a wider
#' one it is larger and labels are pushed further away than they need to be.
#' Set `n_node_points = 0` to rely on `point.size` alone.
#'
#' Points along an edge trace the path that edge is drawn along, including the
#' arc of a bidirected edge and of [geom_dag_edges_arc()] and the curves of
#' [geom_dag_edges_diagonal()] and [geom_dag_edges_fan()]. Edges drawn by the
#' ggarrow engine are traced along the straight line between their nodes.
#'
#' Additional segment parameters can be passed through `...`, including:
#' - `segment.linetype`: Line style
#' - `segment.alpha`: Line transparency
#' - `segment.curvature`: Curve amount
#' - `segment.angle`: Curve angle
#' - `segment.ncp`: Number of control points
#' - `segment.shape`: Control point position
#' - `segment.square`: Square formation control points
#' - `segment.squareShape`: Square formation shape
#' - `segment.inflect`: Add inflection point
#' - `segment.debug`: Show debug information
#'
#' You can also pass `point.size` and `point.colour` through `...`.
#'
#' @return A layer that adds repelled text or boxed labels to a ggplot.
#' @importFrom purrr %||%
#' @export
#'
#' @examples
#' library(ggplot2)
#' g <- dagify(
#'   m ~ x + y,
#'   y ~ x,
#'   exposure = "x",
#'   outcome = "y",
#'   latent = "m",
#'   labels = c("x" = "Exposure", "y" = "Outcome", "m" = "Collider")
#' )
#'
#' g |>
#'   tidy_dagitty() |>
#'   ggplot(aes_dag()) +
#'   geom_dag_edges() +
#'   geom_dag_point() +
#'   geom_dag_text_repel(aes(label = name), show.legend = FALSE) +
#'   theme_dag()
#'
#' # Use nudge_x and nudge_y to push labels away from nodes
#' g |>
#'   tidy_dagitty() |>
#'   ggplot(aes_dag()) +
#'   geom_dag_edges() +
#'   geom_dag_point() +
#'   geom_dag_text_repel(
#'     aes(label = name),
#'     nudge_x = 0.1,
#'     nudge_y = 0.1
#'   ) +
#'   theme_dag()
#'
#' # Use position_nudge_repel for the same effect
#' g |>
#'   tidy_dagitty() |>
#'   ggplot(aes_dag()) +
#'   geom_dag_edges() +
#'   geom_dag_point() +
#'   geom_dag_text_repel(
#'     aes(label = name),
#'     position = ggrepel::position_nudge_repel(x = 0.1, y = 0.1)
#'   ) +
#'   theme_dag()
#'
#' g |>
#'   tidy_dagitty() |>
#'   dag_label(labels = c(
#'     "x" = "This is the exposure",
#'     "y" = "Here's the outcome",
#'     "m" = "Here is where they collide"
#'   )) |>
#'   ggplot(aes_dag()) +
#'   geom_dag_edges() +
#'   geom_dag_point() +
#'   geom_dag_text() +
#'   geom_dag_label_repel(
#'     aes(label = label, fill = label),
#'     col = "white",
#'     show.legend = FALSE
#'   ) +
#'   theme_dag()
#'
#' # Use directional repulsion
#' g |>
#'   tidy_dagitty() |>
#'   ggplot(aes_dag()) +
#'   geom_dag_edges() +
#'   geom_dag_point() +
#'   geom_dag_text_repel(
#'     aes(label = name),
#'     direction = "y",
#'     seed = 1234
#'   ) +
#'   theme_dag()
#'
#' # Customize segment appearance
#' g |>
#'   tidy_dagitty() |>
#'   ggplot(aes_dag()) +
#'   geom_dag_edges() +
#'   geom_dag_point() +
#'   geom_dag_text_repel(
#'     aes(label = name),
#'     segment.linetype = 2,
#'     segment.alpha = 0.5,
#'     segment.curvature = -0.3
#'   ) +
#'   theme_dag()
#'
#' @rdname repel
#' @name ggrepel functions
geom_dag_text_repel <- function(
  mapping = NULL,
  data = NULL,
  stat = "identity",
  position = "identity",
  parse = FALSE,
  ...,
  node_size = NULL,
  n_edge_points = NULL,
  n_node_points = NULL,
  box.padding = 0.5,
  point.padding = 0.5,
  min.segment.length = 1,
  segment.color = "#666666",
  segment.alpha = 1,
  fontface = "bold",
  segment.size = 0.5,
  arrow = NULL,
  force = 1,
  force_pull = 2,
  max.time = 30,
  max.iter = 3000,
  max.overlaps = Inf,
  nudge_x = 0,
  nudge_y = 0,
  xlim = c(NA, NA),
  ylim = c(NA, NA),
  na.rm = FALSE,
  show.legend = NA,
  direction = c("both", "y", "x"),
  seed = 1234,
  verbose = getOption("verbose", default = FALSE),
  inherit.aes = TRUE
) {
  dots <- keep_last_named(rlang::list2(...))

  # Use StatNodesRepel if stat is "identity", otherwise use provided stat
  stat_to_use <- if (identical(stat, "identity")) StatNodesRepel else stat
  uses_repel_stat <- inherits(stat_to_use, "StatNodesRepel")

  # If nudge_x or nudge_y are provided and position is "identity",
  # convert to position_nudge_repel for proper behavior
  if (
    identical(position, "identity") && (any(nudge_x != 0) || any(nudge_y != 0))
  ) {
    position <- ggrepel::position_nudge_repel(x = nudge_x, y = nudge_y)
  }

  # Build params list
  params <- list(
    parse = parse,
    na.rm = na.rm,
    node_size = node_size,
    n_edge_points = n_edge_points,
    n_node_points = n_node_points,
    box.padding = box.padding,
    point.padding = point.padding,
    min.segment.length = min.segment.length,
    segment.colour = resolve_segment_colour(
      segment.color,
      dots,
      missing(segment.color)
    ),
    segment.size = segment.size,
    fontface = fontface,
    arrow = arrow,
    force = force,
    force_pull = force_pull,
    max.time = max.time,
    max.iter = max.iter,
    max.overlaps = max.overlaps,
    nudge_x = nudge_x,
    nudge_y = nudge_y,
    xlim = xlim,
    ylim = ylim,
    direction = match.arg(direction),
    seed = seed,
    verbose = verbose
  )

  # Add segment.alpha if provided
  if (!is.null(segment.alpha)) {
    params$segment.alpha <- segment.alpha
  }

  # Add any additional parameters from dots
  params <- c(params, dots[!names(dots) %in% names(params)])

  # The skeleton parameters configure `StatNodesRepel`; another stat would
  # only report them as unknown.
  if (!uses_repel_stat) {
    params[c("node_size", "n_edge_points", "n_node_points")] <- NULL
  }

  layer <- ggplot2::layer(
    data = data,
    mapping = mapping,
    stat = stat_to_use,
    geom = ggrepel::GeomTextRepel,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = params
  )

  dag_layer(
    layer,
    discover = if (uses_repel_stat) {
      c("node_size", "edge_geometry")
    } else {
      character()
    },
    default_label = TRUE,
    debug = uses_repel_stat
  )
}

geom_dag_text_repel <- dag_node_aware(geom_dag_text_repel)

#' @rdname repel
#' @export
#'
#' @importFrom purrr %||%
geom_dag_label_repel <- function(
  mapping = NULL,
  data = NULL,
  stat = "identity",
  position = "identity",
  parse = FALSE,
  ...,
  node_size = NULL,
  n_edge_points = NULL,
  n_node_points = NULL,
  box.padding = grid::unit(0.5, "lines"),
  label.padding = grid::unit(0.25, "lines"),
  point.padding = grid::unit(0.5, "lines"),
  label.r = grid::unit(0.15, "lines"),
  label.size = 0.25,
  min.segment.length = 1,
  segment.color = "grey50",
  segment.alpha = 1,
  segment.size = 0.5,
  arrow = NULL,
  force = 1,
  force_pull = 2,
  max.time = 30,
  max.iter = 3000,
  max.overlaps = Inf,
  nudge_x = 0,
  nudge_y = 0,
  xlim = c(NA, NA),
  ylim = c(NA, NA),
  na.rm = FALSE,
  show.legend = NA,
  direction = c("both", "y", "x"),
  seed = 1234,
  verbose = getOption("verbose", default = FALSE),
  inherit.aes = TRUE
) {
  dots <- keep_last_named(rlang::list2(...))

  # Use StatNodesRepel if stat is "identity", otherwise use provided stat
  stat_to_use <- if (identical(stat, "identity")) StatNodesRepel else stat
  uses_repel_stat <- inherits(stat_to_use, "StatNodesRepel")

  # If nudge_x or nudge_y are provided and position is "identity",
  # convert to position_nudge_repel for proper behavior
  if (
    identical(position, "identity") && (any(nudge_x != 0) || any(nudge_y != 0))
  ) {
    position <- ggrepel::position_nudge_repel(x = nudge_x, y = nudge_y)
  }

  # Build params list
  params <- list(
    parse = parse,
    node_size = node_size,
    n_edge_points = n_edge_points,
    n_node_points = n_node_points,
    box.padding = box.padding,
    label.padding = label.padding,
    point.padding = point.padding,
    label.r = label.r,
    label.size = label.size,
    min.segment.length = min.segment.length,
    segment.colour = resolve_segment_colour(
      segment.color,
      dots,
      missing(segment.color)
    ),
    segment.size = segment.size,
    arrow = arrow,
    na.rm = na.rm,
    force = force,
    force_pull = force_pull,
    max.time = max.time,
    max.iter = max.iter,
    max.overlaps = max.overlaps,
    nudge_x = nudge_x,
    nudge_y = nudge_y,
    xlim = xlim,
    ylim = ylim,
    direction = match.arg(direction),
    seed = seed,
    verbose = verbose
  )

  # Add segment.alpha if provided
  if (!is.null(segment.alpha)) {
    params$segment.alpha <- segment.alpha
  }

  # Add any additional parameters from dots
  params <- c(params, dots[!names(dots) %in% names(params)])

  # The skeleton parameters configure `StatNodesRepel`; another stat would
  # only report them as unknown.
  if (!uses_repel_stat) {
    params[c("node_size", "n_edge_points", "n_node_points")] <- NULL
  }

  layer <- ggplot2::layer(
    data = data,
    mapping = mapping,
    stat = stat_to_use,
    geom = ggrepel::GeomLabelRepel,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = params
  )

  dag_layer(
    layer,
    discover = if (uses_repel_stat) {
      c("node_size", "edge_geometry")
    } else {
      character()
    },
    default_label = TRUE,
    debug = uses_repel_stat
  )
}

geom_dag_label_repel <- dag_node_aware(geom_dag_label_repel)

# How much more box padding the more spaced repel geoms leave than the plain
# ones: `geom_dag_label_repel2()` and `geom_dag_text_repel2()` default to 0.75
# where `geom_dag_label_repel()` and `geom_dag_text_repel()` default to 0.5.
repel2_box_padding_ratio <- 1.5

#' @rdname repel
#' @export
geom_dag_label_repel2 <- function(
  mapping = NULL,
  data = NULL,
  box.padding = 0.75,
  max.overlaps = Inf,
  label.size = NA,
  linewidth = 0,
  ...
) {
  geom_dag_label_repel(
    mapping = mapping,
    data = data,
    box.padding = box.padding,
    max.overlaps = max.overlaps,
    label.size = label.size,
    linewidth = linewidth,
    ...
  )
}

geom_dag_label_repel2 <- dag_node_aware(
  geom_dag_label_repel2,
  box_padding = repel2_box_padding_ratio
)

#' @rdname repel
#' @export
geom_dag_text_repel2 <- function(
  mapping = NULL,
  data = NULL,
  box.padding = 0.75,
  max.overlaps = Inf,
  ...
) {
  geom_dag_text_repel(
    mapping = mapping,
    data = data,
    box.padding = box.padding,
    max.overlaps = max.overlaps,
    ...
  )
}

geom_dag_text_repel2 <- dag_node_aware(
  geom_dag_text_repel2,
  box_padding = repel2_box_padding_ratio
)


# ggrepel accepts either spelling of the segment colour, and so do these
# wrappers. `segment.color` has a documented default here, so it can only give
# way to the British spelling when the caller left it alone.
resolve_segment_colour <- function(segment.color, dots, color_missing) {
  if (color_missing) {
    dots[["segment.colour"]] %||% segment.color
  } else {
    segment.color
  }
}

filter_direction <- function(.direction) {
  function(x) {
    x <- dplyr::filter(x, .data$direction == .direction)
    if ("collider_line" %in% names(x)) {
      x <- dplyr::filter(x, !.data$collider_line)
    }

    x
  }
}

# A plot that greys out the whole DAG and emphasises a subset of it draws both
# from the same rows, and an edge geom draws the rows in the order it receives
# them. Ink drawn later covers ink drawn earlier, so the greyed rows are sorted
# to the front and the emphasis is the ink on top wherever the two share a
# channel. `is_shadow()` says which rows are the greyed ones, and `panel` names
# the column the plot facets by, so that the sort stays inside a panel and
# leaves the panels in the order they arrived in. The sort is stable, so rows
# that are alike keep the order the analysis left them in.
shadow_rows_first <- function(.tdy_dag, is_shadow, panel = NULL) {
  dag_data <- pull_dag_data(.tdy_dag)
  shadow <- is_shadow(dag_data)
  shadow[is.na(shadow)] <- FALSE

  panels <- if (is.null(panel)) {
    rep(1L, nrow(dag_data))
  } else {
    match(dag_data[[panel]], unique(dag_data[[panel]]))
  }

  update_dag_data(.tdy_dag) <- dag_data[order(panels, !shadow), , drop = FALSE]
  .tdy_dag
}

# The fan draws its edges in the order of their groups, and every copy of an
# edge is a group of its own, so the group is where a fan's drawing order is
# set rather than the order of the rows. The greyed copies rank first and the
# emphasised ones last; edges that are alike keep the order they arrived in,
# which is the order the fan spreads them apart in, so ranking them changes
# which of them is the ink on top and nothing else.
shadow_first_rank <- function(shadow) {
  shadow[is.na(shadow)] <- FALSE
  rank <- integer(length(shadow))
  rank[order(!shadow)] <- seq_along(shadow)
  rank
}

# The cap an edge layer leaves at each of its ends, as an aesthetic on the
# mapping the layer is built with, so that the automatic cap discovery in
# `ggplot_add.dag_edge_layer()` leaves the size the caller asked for alone.
with_edge_caps <- function(mapping, cap) {
  if (is.null(mapping)) {
    mapping <- ggplot2::aes()
  }

  cap_quo <- rlang::new_quosure(
    rlang::expr(ggraph::circle(!!cap, "mm")),
    env = rlang::base_env()
  )
  mapping$start_cap <- cap_quo
  mapping$end_cap <- cap_quo

  mapping
}

# The edge types a plotter can draw. A composite plotter that builds its own
# edge layers checks the type it is given here, before it settles which engine
# to draw with: `quick_plot_dag_edges()` checks the type on the ggraph branch,
# but the ggarrow branch never reaches it.
check_edge_type <- function(edge_type) {
  match.arg(edge_type, c("link_arc", "link", "arc", "diagonal"))
}

# The ggraph edge layers a quick plotter builds for itself, sized the way
# `geom_dag()` sizes the ones it builds: every measure scales with `size`, and
# the arrowhead length arrives in points. The edge type is checked here, the one
# place every composite plotter passes it through, because `edge_type_switch()`
# answers an unknown type with `NULL`.
quick_plot_dag_edges <- function(
  mapping = NULL,
  edge_type = "link_arc",
  edge_cap,
  edge_width,
  arrow_length,
  size,
  node_size = ggdag_option("node_size", 16),
  data = NULL,
  data_directed = filter_direction("->"),
  data_bidirected = filter_direction("<->"),
  show.legend = NA,
  ...
) {
  edge_type <- match.arg(
    edge_type,
    c("link_arc", "link", "arc", "diagonal")
  )
  arrow_size <- grid::unit(arrow_length * size, "pt")

  # an unset cap stops each edge end beyond the node drawn there, and maps the
  # cap of a circle node of `node_size` where no node is drawn
  mapping <- with_edge_caps(
    mapping,
    single_edge_cap(edge_cap, node_size) * size
  )

  # every caller reports an ignored routing once for the whole plot, through
  # `warn_if_ggarrow_only_ignored()`, so the layers do not report it again
  layers <- if (identical(edge_type, "link_arc")) {
    without_edge_route_warning(geom_dag_edges(
      mapping,
      data_directed = data_directed,
      data_bidirected = data_bidirected,
      edge_engine = "ggraph",
      edge_width = edge_width * size,
      arrow_directed = grid::arrow(length = arrow_size, type = "closed"),
      arrow_bidirected = grid::arrow(
        length = arrow_size,
        ends = "both",
        type = "closed"
      ),
      show.legend = show.legend,
      ...
    ))
  } else {
    without_edge_route_warning(ggraph_edges_by_direction(
      edge_type,
      mapping,
      data_directed = compose_edge_data(data, data_directed),
      data_bidirected = compose_edge_data(data, data_bidirected),
      edge_width = edge_width * size,
      arrow_length = arrow_size,
      show.legend = show.legend,
      ...
    ))
  }

  follow_nodes_when_unset(layers, edge_cap, node_size, size)
}

# The ggraph layers for the link, arc, and diagonal edge types: one for the
# directed edges, with a head at the end, and one for the bidirected edges, with
# a head at both ends, as the link_arc type draws them.
ggraph_edges_by_direction <- function(
  edge_type,
  mapping,
  data_directed,
  data_bidirected,
  arrow_length,
  ...
) {
  edge_function <- edge_type_switch(edge_type)
  edge_layer <- function(data, ends) {
    do.call(
      edge_function,
      c(
        list(
          mapping,
          data = data,
          arrow = grid::arrow(
            length = arrow_length,
            ends = ends,
            type = "closed"
          ),
          ...
        ),
        arc_curvature_args(edge_type)
      )
    )
  }

  list(edge_layer(data_directed, "last"), edge_layer(data_bidirected, "both"))
}

# The ggraph arc layers a packaged plot builds bend by the amount `curvature`
# resolves to, so that a user who moves the option moves the ggraph pictures
# as well as the ggarrow ones. Each engine draws that amount with its own
# depth and to its own side; `engine_trace_curvature()` holds the pair. Only
# the arc type takes it here: the diagonal type's curvature is ggraph's
# S-curve strength, a different quantity, and the link types have no bend at
# all.
arc_curvature_args <- function(edge_type) {
  if (!identical(edge_type, "arc")) {
    return(list())
  }

  list(curvature = ggdag_option("curvature"))
}

# `geom_dag_edges()` builds a layer for directed edges and one for bidirected
# edges, and most DAGs have edges of only one kind. A ggraph edge layer with no
# rows builds to a data frame with no columns at all, which loses the caps,
# widths, and arrowheads the layer was handed, so keep only the layers that
# have an edge to draw.
drop_empty_edge_layers <- function(layers, dag_data) {
  if (inherits(layers, "dag_edge_layer")) {
    layers <- list(layers)
  }

  purrr::keep(layers, \(layer) nrow(edge_layer_data(layer, dag_data)) > 0)
}

# The rows a layer draws, whether it was handed them outright, handed a
# function to pick them with, or left to inherit them from the plot.
edge_layer_data <- function(layer, dag_data) {
  layer_data <- layer$data

  if (is.function(layer_data)) {
    return(layer_data(dag_data))
  }

  if (is.null(layer_data) || inherits(layer_data, "waiver")) {
    return(dag_data)
  }

  layer_data
}

# Helper function to expand edge aesthetics
# Maps colour/color to edge_colour/edge_color if not already set
expand_edge_aes <- function(mapping) {
  if (is.null(mapping)) {
    return(mapping)
  }

  # Get the aesthetic names
  aes_names <- names(mapping)

  # Check if colour is mapped but edge_colour is not
  if ("colour" %in% aes_names && !"edge_colour" %in% aes_names) {
    mapping$edge_colour <- mapping$colour
  }

  # Check if color is mapped but edge_color is not
  if ("color" %in% aes_names && !"edge_color" %in% aes_names) {
    mapping$edge_color <- mapping$color
  }

  mapping
}

#' Directed and bidirected DAG edges
#'
#' @param mapping Set of aesthetic mappings created by aes() or aes_(). If
#'   specified and inherit.aes = TRUE (the default), it is combined with the
#'   default mapping at the top level of the plot. You must supply mapping if
#'   there is no plot mapping.
#' @param data_directed,data_bidirected Data for the directed and bidirected
#'   edge layers, respectively. By default, each layer filters the plot data to
#'   its own edge direction. Supply a data frame, or a function that takes the
#'   plot data and returns a data frame, to replace that filter.
#' @param curvature The bend of the bidirected arc. 1 approximates a half
#'   circle while 0 will give a straight line. A negative value reverses the
#'   direction of the curve. Only used if layout circular = FALSE. Defaults to
#'   the `curvature` option, which both edge engines read, though each engine
#'   draws that value with its own depth and to its own side.
#' @param arrow_directed,arrow_bidirected specification for arrow heads, as
#'   created by arrow()
#' @param position Position adjustment, either as a string, or the result of a
#'   call to a position adjustment function.
#' @param na.rm If `TRUE`, the default, missing values are removed silently. A
#'   node with no outgoing edge has a missing edge end, so the edge layers drop
#'   those rows rather than warning about them. If `FALSE`, missing values are
#'   removed with a warning.
#' @param show.legend logical. Should this layer be included in the legends? NA,
#'   the default, includes if any aesthetics are mapped. FALSE never includes,
#'   and TRUE always includes. It can also be a named logical vector to finely
#'   select the aesthetics to display.
#' @param inherit.aes If FALSE, overrides the default aesthetics, rather than
#'   combining with them. This is most useful for helper functions that define
#'   both data and aesthetics and shouldn't inherit behavior from the default
#'   plot specification, e.g. borders().
#' @param fold Logical. Should arcs appear on the same side of the nodes
#'   regardless of edge direction? The default is `FALSE`.
#' @param ... Other arguments passed to ggraph::geom_edge_*()
#'
#' @section Aesthetics:
#' `geom_dag_edges()` understands the following aesthetics. Bold aesthetics are
#' required.
#'
#' - **x**
#' - **y**
#' - **xend**
#' - **yend**
#' - edge_colour
#' - edge_width
#' - edge_linetype
#' - edge_alpha
#' - start_cap
#' - end_cap
#' - label
#' - label_pos
#' - label_size
#' - angle
#' - hjust
#' - vjust
#' - family
#' - fontface
#' - lineheight
#'
#' `geom_dag_edges` also uses `geom_dag_edges_arc`, which requires the
#' **circular** aesthetic, but this is automatically set.
#'
#' @section Edge engines:
#' `geom_dag_edges()` draws with the engine `edge_engine` names, so a plot you
#' assemble yourself gets the same edges the packaged plots draw. Under the
#' `"ggraph"` engine it builds [geom_dag_edges_link()] and
#' [geom_dag_edges_arc()]. Under the `"ggarrow"` engine it builds the ggarrow
#' edge layers instead, routed when `edge_route` names a routing mode, and
#' takes its ornaments from the `arrow_head` and `arrow_fins` options rather
#' than from `arrow_directed` and `arrow_bidirected`, which are
#' [grid::arrow()] specifications no ggarrow layer can draw. The ggarrow
#' layers take `resect`, `resect_head`, and `resect_fins` in millimeters, as
#' [geom_dag_arrow()] does, and read a `start_cap` or `end_cap` given as a
#' [ggraph::circle()] in absolute units, such as `ggraph::circle(5, "mm")`,
#' as the resection of that end, whether it is set for the layer or mapped to
#' the data. ggarrow stops an edge a distance from its end, so any other cap,
#' an ellipse from [ggraph::ellipsis()] included, is an error under that
#' engine. At each end, `resect_head` or `resect_fins` wins, then the cap
#' given for that end, `end_cap` at the head and `start_cap` at the fins,
#' then `resect`; an end given none of them stops 2 mm outside its node.
#'
#' @inheritParams geom_dag
#'
#' @return A list of two layers, one for directed and one for bidirected edges.
#' @export
#'
#' @examples
#' library(ggplot2)
#' dagify(
#'   y ~ x + z2 + w2 + w1,
#'   x ~ z1 + w1,
#'   z1 ~ w1 + v,
#'   z2 ~ w2 + v,
#'   w1 ~ ~w2
#' ) |>
#'   ggplot(aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend)) +
#'   geom_dag_edges() +
#'   geom_dag_point() +
#'   geom_dag_text() +
#'   theme_dag()
#'
geom_dag_edges <- function(
  mapping = NULL,
  data_directed = filter_direction("->"),
  data_bidirected = filter_direction("<->"),
  curvature = ggdag_option("curvature"),
  arrow_directed = grid::arrow(length = grid::unit(5, "pt"), type = "closed"),
  arrow_bidirected = grid::arrow(
    length = grid::unit(5, "pt"),
    ends = "both",
    type = "closed"
  ),
  position = "identity",
  na.rm = TRUE,
  show.legend = NA,
  inherit.aes = TRUE,
  fold = FALSE,
  edge_engine = ggdag_option("edge_engine", "ggraph"),
  edge_route = ggdag_option("edge_route", "straight"),
  edge_route_options = ggdag_option("edge_route_options", NULL),
  ...
) {
  edge_engine <- match.arg(edge_engine, c("ggraph", "ggarrow"))
  check_edge_route_options(edge_route_options, call = rlang::current_env())

  if (identical(edge_engine, "ggarrow")) {
    # `arrow_directed` and `arrow_bidirected` are `grid::arrow()`
    # specifications, and a ggarrow layer takes an ornament object instead, so
    # there is nothing to translate a supplied one into. Say so rather than
    # dropping it silently; the formal defaults are nobody's request.
    if (!missing(arrow_directed) || !missing(arrow_bidirected)) {
      warn_ignored_edge_arrows()
    }

    return(ggarrow_dag_edges(
      mapping = mapping,
      data_directed = data_directed,
      data_bidirected = data_bidirected,
      curvature = curvature,
      edge_route = edge_route,
      edge_route_options = edge_route_options,
      show.legend = show.legend,
      inherit.aes = inherit.aes,
      call = rlang::current_env(),
      ...
    ))
  }

  mapping <- expand_edge_aes(mapping)

  # Each of the two layers would report the ignored routing for itself, and a
  # user who asked for one routing hears about it once.
  layers <- without_edge_route_warning(list(
    geom_dag_edges_link(
      mapping,
      data = data_directed,
      arrow = arrow_directed,
      position = position,
      na.rm = na.rm,
      show.legend = show.legend,
      inherit.aes = inherit.aes,
      ...
    ),
    geom_dag_edges_arc(
      mapping,
      data = data_bidirected,
      arrow = arrow_bidirected,
      curvature = curvature,
      position = position,
      na.rm = na.rm,
      show.legend = show.legend,
      inherit.aes = inherit.aes,
      fold = fold,
      ...
    )
  ))

  if (!identical(edge_route, "straight")) {
    warn_ignored_edge_route(edge_route)
  }

  layers
}

# The ggarrow edge layers `geom_dag_edges()` builds when `edge_engine` names
# that engine: the same pair the packaged ggarrow plots draw, so a plot
# assembled by hand out of `geom_dag_edges()` routes exactly as `geom_dag()`
# does. An end the user leaves unset is resected by the value discovered from
# the node layer, the way the ggraph caps are. An end the user sets takes its
# `resect_head` or `resect_fins`, then the ggraph cap written for that end,
# `end_cap` at the head and `start_cap` at the fins, then `resect`.
ggarrow_dag_edges <- function(
  mapping,
  data_directed,
  data_bidirected,
  curvature,
  edge_route,
  edge_route_options,
  show.legend,
  inherit.aes,
  resect = NULL,
  resect_head = NULL,
  resect_fins = NULL,
  start_cap = NULL,
  end_cap = NULL,
  call = rlang::caller_env(),
  ...
) {
  mapping <- mapped_caps_as_resects(mapping, resect_head, resect_fins)
  resect_head <- resect_head %||%
    cap_as_resect(end_cap, "end_cap", "resect_head", call) %||%
    resect
  resect_fins <- resect_fins %||%
    cap_as_resect(start_cap, "start_cap", "resect_fins", call) %||%
    resect

  layers <- quick_plot_arrow_edges(
    mapping = mapping,
    data_directed = data_directed,
    data_bidirected = data_bidirected,
    curvature = curvature,
    edge_route = edge_route,
    edge_route_options = edge_route_options,
    arrow_head = ggdag_option("arrow_head", NULL) %||%
      ggarrow::arrow_head_wings(),
    arrow_fins = ggdag_option("arrow_fins", NULL),
    resect = NULL,
    resect_head = resect_head,
    resect_fins = resect_fins,
    linewidth = ggdag_option("edge_width", 0.6),
    length = arrow_length_unit(ggdag_option("arrow_length", 5)),
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    call = call,
    ...
  )
  # a cap the plot maps, which the layers inherit, is drawn as the resection
  # of its end too, once the plot is in view (`inherited_caps_as_resects()`)
  caps_as_resects(layers)
}

# `layers`, ggarrow edge layers or a list of them, marked to draw the caps
# the plot maps as resections.
caps_as_resects <- function(layers) {
  if (inherits(layers, "dag_arrow_layer")) {
    layer <- .subset2(layers, "layer")
    layer$caps_as_resects <- TRUE
    return(layers)
  }
  if (is.list(layers) && !inherits(layers, "ggproto")) {
    return(lapply(layers, caps_as_resects))
  }
  layers
}

# The resection, in millimetres, a ggarrow layer draws for the ggraph cap
# `cap` given as the argument `arg`. ggarrow stops an end a straight-line
# distance from the end of the path, which is the radius of a circle cap, so
# a single `ggraph::circle()` measured in units that are the same on every
# device is read as its radius. Any other cap is refused, pointing at the
# resection argument `instead`, rather than drawn at a distance it does not
# describe.
cap_as_resect <- function(cap, arg, instead, call) {
  if (is.null(cap)) {
    return(NULL)
  }
  radius <- circle_cap_radius_mm(cap)
  if (length(radius) != 1) {
    abort(
      c(
        "{.arg {arg}} must be a single {.fn ggraph::circle} in absolute units, such as {.code ggraph::circle(5, \"mm\")}, under the ggarrow edge engine.",
        "i" = "ggarrow stops an edge a distance from its end. Set {.arg {instead}} in millimetres for any other cap."
      ),
      error_class = "ggdag_type_error",
      call = call
    )
  }
  radius
}

# The radius, in millimetres, of each circle in the ggraph cap `cap`, or
# `NULL` when `cap` is not a ggraph cap, holds a geometry other than a
# circle, is measured in units that depend on the device, or is an ellipse:
# ggraph builds `ggraph::ellipsis()` as a circle geometry whose width and
# height differ, and an ellipse lies no single distance from its centre.
circle_cap_radius_mm <- function(cap) {
  if (!inherits(cap, "ggraph_geometry")) {
    return(NULL)
  }
  fields <- unclass(cap)
  width <- fields$width * absolute_unit_mm[fields$width_unit]
  height <- fields$height * absolute_unit_mm[fields$height_unit]
  circle <- all(fields$geometry == "circle") &&
    !anyNA(width) &&
    !anyNA(height) &&
    isTRUE(all.equal(unname(width), unname(height)))
  if (!circle || length(width) == 0) {
    return(NULL)
  }
  unname(width) / 2
}

# `mapping` with each `start_cap` or `end_cap` it maps translated into the
# resection of that end, `resect_fins` or `resect_head`, which the ggarrow
# layers read for each edge: the radius of the circle cap the mapping gives
# each row. A resection the user set for that end, as a parameter or as an
# aesthetic, wins over the cap, which is then dropped.
mapped_caps_as_resects <- function(mapping, resect_head, resect_fins) {
  ends <- list(
    end_cap = list(resect = "resect_head", set = resect_head),
    start_cap = list(resect = "resect_fins", set = resect_fins)
  )
  for (cap in names(ends)) {
    mapped <- mapping[[cap]]
    if (is.null(mapped)) {
      next
    }
    mapping[[cap]] <- NULL
    resect <- ends[[cap]]$resect
    if (!is.null(ends[[cap]]$set) || !is.null(mapping[[resect]])) {
      next
    }
    # the translation is named in an environment of its own above the one
    # the cap was mapped in, since ggplot2 reads a mapping as an expression
    # and a function written into one is not an expression it can read
    mapping[[resect]] <- rlang::new_quosure(
      rlang::call2(
        ".ggdag_cap_resect",
        rlang::quo_get_expr(mapped),
        cap,
        resect
      ),
      rlang::new_environment(
        list(.ggdag_cap_resect = mapped_cap_resect),
        parent = rlang::quo_get_env(mapped)
      )
    )
  }
  mapping
}

# The resection of each edge whose cap a mapping gives as `cap`, as
# `mapped_caps_as_resects()` evaluates it: the radius of each circle, or an
# error naming the aesthetic `arg` and the resection `instead` for a cap
# ggarrow cannot draw.
mapped_cap_resect <- function(cap, arg, instead) {
  radius <- circle_cap_radius_mm(cap)
  if (is.null(radius)) {
    abort(
      c(
        "The {.field {arg}} aesthetic must map to {.fn ggraph::circle} caps in absolute units, such as {.code ggraph::circle(5, \"mm\")}, under the ggarrow edge engine.",
        "i" = "ggarrow stops an edge a distance from its end. Map {.field {instead}} in millimetres for any other cap."
      ),
      error_class = "ggdag_type_error",
      call = NULL
    )
  }
  radius
}

#' Directed DAG edges
#'
#' @param mapping Set of aesthetic mappings created by aes() or aes_(). If
#'   specified and inherit.aes = TRUE (the default), it is combined with the
#'   default mapping at the top level of the plot. You must supply mapping if
#'   there is no plot mapping.
#' @param data The data to be displayed in this layer.
#'   There are three options: If NULL, the default, the data is inherited from
#'   the plot data as specified in the call to ggplot(). A data.frame, or other
#'   object, will override the plot data. All objects will be fortified to
#'   produce a data frame. See fortify() for which variables will be created. A
#'   function will be called with a single argument, the plot data. The return
#'   value must be a data frame and will be used as the layer data.
#' @param curvature The bend of the curve. 1 approximates a half circle while 0
#'   will give a straight line. A negative value reverses the direction of the
#'   curve. Only used if layout circular = FALSE. `geom_dag_edges_arc()` keeps
#'   its own default rather than reading the `curvature` option: the option
#'   sets the bend of the arcs the packaged plots draw, and a layer you build
#'   yourself takes the value you give it.
#' @param arrow specification for arrow heads, as created by arrow()
#' @param position Position adjustment, either as a string, or the result of a
#'   call to a position adjustment function.
#' @param na.rm If `TRUE`, the default, missing values are removed silently. A
#'   node with no outgoing edge has a missing edge end, so the edge layers drop
#'   those rows rather than warning about them. If `FALSE`, missing values are
#'   removed with a warning.
#' @param show.legend logical. Should this layer be included in the legends? NA,
#'   the default, includes if any aesthetics are mapped. FALSE never includes,
#'   and TRUE always includes. It can also be a named logical vector to finely
#'   select the aesthetics to display.
#' @param inherit.aes If FALSE, overrides the default aesthetics, rather than
#'   combining with them. This is most useful for helper functions that define
#'   both data and aesthetics and shouldn't inherit behavior from the default
#'   plot specification, e.g. borders().
#' @param fold Logical. Should arcs appear on the same side of the nodes
#'   regardless of edge direction? The default is `FALSE`.
#' @param ... Other arguments passed to ggraph::geom_edge_*()
#'
#' @section Aesthetics:
#' `geom_dag_edges_link`, `geom_dag_edges_arc`, `geom_dag_edges_diagonal`, and
#' `geom_dag_edges_fan` understand the following aesthetics. Bold aesthetics are
#' required.
#'
#' - **x**
#' - **y**
#' - **xend**
#' - **yend**
#' - edge_colour
#' - edge_width
#' - edge_linetype
#' - edge_alpha
#' - start_cap
#' - end_cap
#' - label
#' - label_pos
#' - label_size
#' - angle
#' - hjust
#' - vjust
#' - family
#' - fontface
#' - lineheight
#'
#' `geom_dag_edges_arc` and `geom_dag_edges_diagonal` also require
#' **circular**, but this is automatically set.
#'
#' `geom_dag_edges_fan` requires **to** and **from**, but these are also
#' automatically set.
#'
#' @return A layer that draws DAG edges on a ggplot.
#' @export
#'
#' @examples
#' library(ggplot2)
#' p <- dagify(
#'   y ~ x + z2 + w2 + w1,
#'   x ~ z1 + w1,
#'   z1 ~ w1 + v,
#'   z2 ~ w2 + v,
#'   L ~ w1 + w2
#' ) |>
#'   ggplot(aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend)) +
#'   geom_dag_point() +
#'   geom_dag_text() +
#'   theme_dag()
#'
#' p + geom_dag_edges_link()
#' p + geom_dag_edges_arc()
#' p + geom_dag_edges_diagonal()
#' p + geom_dag_edges_fan()
#'
#' @rdname geom_dag_edge_functions
#' @name DAG Edges
geom_dag_edges_link <- function(
  mapping = NULL,
  data = NULL,
  arrow = grid::arrow(length = grid::unit(5, "pt"), type = "closed"),
  position = "identity",
  na.rm = TRUE,
  show.legend = NA,
  inherit.aes = TRUE,
  ...
) {
  warn_layer_ignored_edge_route()
  mapping <- expand_edge_aes(mapping)

  layer <- ggplot2::layer(
    mapping = mapping,
    geom = GeomDAGEdgePath,
    data = data,
    stat = StatEdgeLink,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    check.aes = FALSE,
    params = list(arrow = arrow, interpolate = FALSE, na.rm = na.rm, ...)
  )

  dag_edge_layer(layer)
}

#' @rdname geom_dag_edge_functions
#' @export
geom_dag_edges_arc <- function(
  mapping = NULL,
  data = NULL,
  curvature = 0.5,
  arrow = grid::arrow(length = grid::unit(5, "pt"), type = "closed"),
  position = "identity",
  na.rm = TRUE,
  show.legend = NA,
  inherit.aes = TRUE,
  fold = FALSE,
  n = 100,
  lineend = "butt",
  linejoin = "round",
  linemitre = 1,
  label_colour = "black",
  label_alpha = 1,
  label_parse = FALSE,
  check_overlap = FALSE,
  angle_calc = "rot",
  force_flip = TRUE,
  label_dodge = NULL,
  label_push = NULL,
  ...
) {
  warn_layer_ignored_edge_route()
  if (is.null(mapping)) {
    mapping <- ggplot2::aes()
  }

  mapping <- expand_edge_aes(mapping)

  layer <- ggplot2::layer(
    mapping = mapping,
    geom = GeomDAGEdgePath,
    data = data,
    stat = StatEdgeArc,
    check.aes = FALSE,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list(
      arrow = arrow,
      strength = curvature,
      interpolate = FALSE,
      fold = fold,
      na.rm = na.rm,
      n = n,
      lineend = lineend,
      linejoin = linejoin,
      linemitre = linemitre,
      label_colour = label_colour,
      label_alpha = label_alpha,
      label_parse = label_parse,
      check_overlap = check_overlap,
      angle_calc = angle_calc,
      force_flip = force_flip,
      label_dodge = label_dodge,
      label_push = label_push,
      ...
    )
  )

  dag_edge_layer(layer)
}

#' @inheritParams ggraph::geom_edge_diagonal
#'
#' @rdname geom_dag_edge_functions
#' @export
geom_dag_edges_diagonal <- function(
  mapping = NULL,
  data = NULL,
  position = "identity",
  arrow = grid::arrow(length = grid::unit(5, "pt"), type = "closed"),
  na.rm = TRUE,
  show.legend = NA,
  inherit.aes = TRUE,
  curvature = 1,
  n = 100,
  lineend = "butt",
  linejoin = "round",
  linemitre = 1,
  label_colour = "black",
  label_alpha = 1,
  label_parse = FALSE,
  check_overlap = FALSE,
  angle_calc = "rot",
  force_flip = TRUE,
  label_dodge = NULL,
  label_push = NULL,
  ...
) {
  warn_layer_ignored_edge_route()
  if (is.null(mapping)) {
    mapping <- ggplot2::aes()
  }

  mapping <- expand_edge_aes(mapping)

  layer <- ggplot2::layer(
    data = data,
    mapping = mapping,
    stat = StatEdgeDiagonal,
    geom = GeomDAGEdgePath,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list(
      arrow = arrow,
      na.rm = na.rm,
      interpolate = FALSE,
      n = n,
      lineend = lineend,
      flipped = FALSE,
      strength = curvature,
      linejoin = linejoin,
      linemitre = linemitre,
      label_colour = label_colour,
      label_alpha = label_alpha,
      label_parse = label_parse,
      check_overlap = check_overlap,
      angle_calc = angle_calc,
      force_flip = force_flip,
      label_dodge = label_dodge,
      label_push = label_push,
      ...
    )
  )

  dag_edge_layer(layer)
}

#' @inheritParams ggraph::geom_edge_fan
#'
#' @rdname geom_dag_edge_functions
#' @export
geom_dag_edges_fan <- function(
  mapping = NULL,
  data = NULL,
  position = "identity",
  arrow = grid::arrow(length = grid::unit(5, "pt"), type = "closed"),
  na.rm = TRUE,
  show.legend = NA,
  inherit.aes = TRUE,
  spread = 0.7,
  n = 100,
  lineend = "butt",
  linejoin = "round",
  linemitre = 1,
  label_colour = "black",
  label_alpha = 1,
  label_parse = FALSE,
  check_overlap = FALSE,
  angle_calc = "rot",
  force_flip = TRUE,
  label_dodge = NULL,
  label_push = NULL,
  ...
) {
  warn_layer_ignored_edge_route()
  if (is.null(mapping)) {
    mapping <- ggplot2::aes(from = .data$name, to = .data$to)
  } else if (is.null(mapping$from)) {
    mapping$from <- rlang::expr(.data$name)
    mapping$to <- rlang::expr(.data$to)
  }

  mapping <- expand_edge_aes(mapping)

  layer <- ggplot2::layer(
    data = data,
    mapping = mapping,
    stat = StatEdgeFan,
    geom = GeomDAGEdgePath,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list(
      arrow = arrow,
      na.rm = na.rm,
      interpolate = FALSE,
      n = n,
      lineend = lineend,
      strength = spread,
      linejoin = linejoin,
      linemitre = linemitre,
      label_colour = label_colour,
      label_alpha = label_alpha,
      label_parse = label_parse,
      check_overlap = check_overlap,
      angle_calc = angle_calc,
      force_flip = force_flip,
      label_dodge = label_dodge,
      label_push = label_push,
      ...
    )
  )

  dag_edge_layer(layer)
}


#' Edges for paths activated by stratification on colliders
#'
#' Adjusting for a collider, or a descendant of one, activates pathways between
#' variables upstream of the collider. This geom adds a curved edge between the
#' variables of each such pathway, using the rows [activate_collider_paths()]
#' adds.
#'
#' @inheritParams ggplot2::geom_curve
#' @param linewidth a numeric vector of length 1. Edge width
#' @param size deprecated. Please use `linewidth`.
#'
#' @return A layer that draws curves for the paths that conditioning on
#'   colliders or their descendants activates.
#' @export
#'
#' @examples
#' library(dagitty)
#' library(ggplot2)
#' dagify(m ~ a + b, x ~ a, y ~ b) |>
#'   tidy_dagitty() |>
#'   control_for("m") |>
#'   ggplot(aes(x = x, y = y, xend = xend, yend = yend, shape = adjusted)) +
#'   geom_dag_edges() +
#'   geom_dag_collider_edges() +
#'   geom_dag_point() +
#'   geom_dag_text() +
#'   theme_dag() +
#'   scale_adjusted()
geom_dag_collider_edges <- function(
  mapping = NULL,
  data = NULL,
  stat = "identity",
  position = "identity",
  ...,
  linewidth = 0.6,
  size = NULL,
  curvature = 0.5,
  angle = 90,
  ncp = 5,
  arrow = NULL,
  lineend = "butt",
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
) {
  if (is.null(data)) {
    data <- function(x) {
      dplyr::filter(x, .data$direction == "<->", .data$collider_line)
    }
  }
  if (is.null(mapping)) {
    mapping <- ggplot2::aes(
      linetype = factor(
        .data$collider_line,
        levels = TRUE,
        "activated by \nadjustment \nfor collider"
      )
    )
  }
  if (is.null(mapping$linetype)) {
    mapping$linetype <- substitute(factor(
      .data$collider_line,
      levels = TRUE,
      "activated by \nadjustment \nfor collider"
    ))
  }
  if (!is.null(size)) {
    warn(
      c(
        "{.arg size} is deprecated for lines.",
        "i" = "Please use {.arg linewidth} instead."
      ),
      warning_class = "ggdag_deprecated"
    )
    linewidth <- size
  }

  params <- list(
    arrow = arrow,
    curvature = curvature,
    angle = angle,
    ncp = ncp,
    lineend = lineend,
    na.rm = na.rm,
    linewidth = linewidth,
    ...
  )

  layer <- ggplot2::layer(
    data = data,
    mapping = mapping,
    stat = stat,
    geom = ggplot2::GeomCurve,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = params
  )

  drop_inherited_colour(layer)
}

# The colour of an activated collider path is an annotation about the path
# itself, not a statement about the adjustment status of the nodes it joins. A
# plot that maps `colour` to `adjusted`, as the quick plotters do, would
# otherwise hand these curves whichever palette colour the row they were drawn
# from carries, so an inherited colour is dropped and the geom's own neutral
# default stands. A colour the caller maps or sets on the layer itself is
# their own and is kept: the layer's mapping is consulted before the plot's,
# and a colour passed as a parameter is applied after the mapped one either
# way.
drop_inherited_colour <- function(layer) {
  own <- names(layer$mapping)

  plot_aware_layer(layer, function(self, plot) {
    inherited <- setdiff(c("colour", "color"), own)
    mapping <- self$computed_mapping
    self$computed_mapping <- mapping[setdiff(names(mapping), inherited)]
  })
}

#' Define Aesthetics for Directed Acyclic Graphs (DAGs)
#'
#' `aes_dag()` is a wrapper around `aes()` that specifies `x`, `y`, `xend`, and
#' `yend`, which are required for most DAG visualizations. It merges any
#' additional aesthetics, e.g. `color` or `shape`, with the default aesthetic
#' mappings.
#'
#' @param ... Additional aesthetic mappings passed as arguments. These can
#'   include any aesthetic supported by ggplot2 (e.g., color, size, shape).
#'
#' @return A `ggplot2` aesthetic mapping object that includes both the default
#'   DAG aesthetics and any user-specified aesthetics.
#'
#' @examples
#' library(ggplot2)
#' confounder_triangle() |>
#'   dag_adjustment_sets() |>
#'   ggplot(aes_dag(color = .data$adjusted)) +
#'   geom_dag() +
#'   facet_wrap(~set)
#'
#' @export
aes_dag <- function(...) {
  addtl_aes <- ggplot2::aes(...)
  default_aes <- ggplot2::aes(
    x = .data$x,
    y = .data$y,
    xend = .data$xend,
    yend = .data$yend
  )

  default_aes[names(addtl_aes)] <- addtl_aes

  default_aes
}

# Layer data for an edge layer that also filters by edge direction. The user's
# data, whether a function or a data frame, is applied first and the direction
# filter narrows what it returns.
compose_edge_data <- function(user_data, dir_filter) {
  if (is.null(user_data)) {
    return(dir_filter)
  }
  # data named for one direction rather than a filter of it is that
  # direction's data as it stands, and there is nothing to compose onto
  if (!is.function(dir_filter)) {
    return(dir_filter)
  }
  if (is.function(user_data)) {
    return(function(x) dir_filter(user_data(x)))
  }
  dir_filter(user_data)
}

# `geom_dag()` gives its ggarrow edge layers the per-edge curvature aesthetic
# through `ggplot_add.geom_dag_layers()`. The quick plotters that build edge
# layers of their own, to colour or fade them by an analysis column, add it
# here instead.
with_edge_curvature <- function(mapping, dag_data) {
  if ("edge_curvature" %nin% names(dag_data)) {
    return(mapping)
  }

  if (is.null(mapping)) {
    mapping <- ggplot2::aes()
  }
  mapping$edge_curvature <- rlang::quo(.data$edge_curvature)
  mapping
}

# The ggarrow edge layers a quick plotter builds for itself. Directed edges go
# through the arc geom at zero curvature, which draws them straight but leaves
# room for a per-edge curvature value to bend them.
quick_plot_arrow_edges <- function(
  mapping = NULL,
  data_directed,
  data_bidirected,
  arrow_head,
  arrow_fins,
  resect,
  linewidth,
  length,
  curvature = ggdag_option("curvature"),
  edge_route = ggdag_option("edge_route", "straight"),
  edge_route_options = ggdag_option("edge_route_options", NULL),
  show.legend = NA,
  resect_head = resect,
  resect_fins = resect,
  call = rlang::caller_env(),
  ...
) {
  directed <- if (identical(edge_route, "straight")) {
    geom_dag_arrow_arc(
      mapping = mapping,
      data = data_directed,
      curvature = 0,
      arrow_head = arrow_head,
      arrow_fins = arrow_fins,
      resect_head = resect_head,
      resect_fins = resect_fins,
      linewidth = linewidth,
      length = length,
      show.legend = show.legend,
      ...
    )
  } else {
    routed_directed_layer(
      mapping = mapping,
      data_directed = data_directed,
      edge_route = edge_route,
      edge_route_options = edge_route_options,
      arrow_head = arrow_head,
      arrow_fins = arrow_fins,
      arrow_mid = NULL,
      arrow_length = length,
      resect = resect,
      resect_head = resect_head,
      resect_fins = resect_fins,
      linewidth = linewidth,
      node_size = NULL,
      show.legend = show.legend,
      call = call,
      ...
    )
  }

  list(
    directed,
    geom_dag_arrow_arc(
      mapping = mapping,
      data = data_bidirected,
      curvature = curvature,
      unset = "curvature",
      arrow_head = arrow_head,
      arrow_fins = arrow_fins %||% ggarrow::arrow_head_wings(),
      resect_head = resect_head,
      resect_fins = resect_fins,
      linewidth = linewidth,
      length = length,
      show.legend = show.legend,
      ...
    )
  )
}

# ggarrow reads a bare arrow length as a multiple of the shaft width, so the
# length ggdag documents in points has to travel as an absolute unit.
arrow_length_unit <- function(arrow_length) {
  grid::unit(arrow_length, "pt")
}

# The routed directed edge layer the packaged edge rendering swaps in when
# `edge_route` names a routing mode. It draws the same edges the straight
# layer would, with the same ornaments, resection, and width, and decides its
# geometry in millimetres at draw time.
routed_directed_layer <- function(
  mapping,
  data_directed,
  edge_route,
  edge_route_options,
  arrow_head,
  arrow_fins,
  arrow_mid,
  arrow_length,
  resect,
  linewidth,
  node_size,
  show.legend,
  resect_head = resect,
  resect_fins = resect,
  call = rlang::caller_env(),
  ...
) {
  dag_routed_arrow_layer(
    mapping = mapping,
    data_directed = data_directed,
    route = edge_route,
    edge_route_options = edge_route_options,
    call = call,
    node_size = node_size,
    arrow_head = arrow_head,
    arrow_fins = arrow_fins,
    arrow_mid = arrow_mid,
    length = list(
      head = arrow_length,
      fins = arrow_length,
      mid = arrow_length
    ),
    justify = 0,
    force_arrow = FALSE,
    mid_place = 0.5,
    resect_head = resect_head,
    resect_fins = resect_fins,
    lineend = "butt",
    linejoin = "round",
    linemitre = 10,
    position = "identity",
    na.rm = TRUE,
    show.legend = show.legend,
    linewidth = linewidth,
    ...
  )
}

# Build ggarrow edge layers for geom_dag()
geom_dag_ggarrow_edges <- function(
  edge_type,
  sizes,
  show.legend = NA,
  data = NULL,
  edge_route = ggdag_option("edge_route", "straight"),
  edge_route_options = ggdag_option("edge_route_options", NULL),
  call = rlang::caller_env()
) {
  arrow_head <- ggdag_option("arrow_head", NULL) %||%
    ggarrow::arrow_head_wings()
  arrow_fins <- ggdag_option("arrow_fins", NULL)
  arrow_mid <- ggdag_option("arrow_mid", NULL)
  curvature <- ggdag_option("curvature")
  resect <- sizes[["cap"]]
  linewidth <- sizes[["edge"]]
  arrow_length <- arrow_length_unit(sizes[["arrow"]])

  dag_mapping <- aes_dag()

  # Under `edge_route`, the straight directed layer is swapped for the routed
  # layer, which detours a blocked edge around the node on its path; the
  # bidirected edges stay on their arc layer.
  routed <- !identical(edge_route, "straight")
  directed_layer <- function(data_fn) {
    if (routed) {
      routed_directed_layer(
        mapping = dag_mapping,
        data_directed = data_fn,
        edge_route = edge_route,
        edge_route_options = edge_route_options,
        arrow_head = arrow_head,
        arrow_fins = arrow_fins,
        arrow_mid = arrow_mid,
        arrow_length = arrow_length,
        resect = resect,
        linewidth = linewidth,
        node_size = sizes[["node"]],
        show.legend = show.legend,
        call = call
      )
    } else {
      geom_dag_arrow_arc(
        mapping = dag_mapping,
        data = data_fn,
        arrow_head = arrow_head,
        arrow_fins = arrow_fins,
        arrow_mid = arrow_mid,
        curvature = 0,
        resect = resect,
        linewidth = linewidth,
        length = arrow_length,
        show.legend = show.legend
      )
    }
  }

  # a bidirected edge has a head at both ends, and is drawn as an arc beside a
  # routed layer, as `geom_dag_routed_arrows()` draws it
  bidirected_arc_layer <- geom_dag_arrow_arc(
    mapping = dag_mapping,
    data = compose_edge_data(data, filter_direction("<->")),
    arrow_head = arrow_head,
    arrow_fins = arrow_fins %||% ggarrow::arrow_head_wings(),
    arrow_mid = arrow_mid,
    curvature = curvature,
    unset = "curvature",
    resect = resect,
    linewidth = linewidth,
    length = arrow_length,
    show.legend = show.legend
  )

  switch(
    edge_type,
    "link_arc" = list(
      directed_layer(compose_edge_data(data, filter_direction("->"))),
      bidirected_arc_layer
    ),
    "link" = if (routed) {
      list(
        directed_layer(compose_edge_data(data, filter_direction("->"))),
        bidirected_arc_layer
      )
    } else {
      list(
        geom_dag_arrow(
          mapping = dag_mapping,
          data = compose_edge_data(data, filter_direction("->")),
          arrow_head = arrow_head,
          arrow_fins = arrow_fins,
          arrow_mid = arrow_mid,
          resect = resect,
          linewidth = linewidth,
          length = arrow_length,
          show.legend = show.legend
        ),
        geom_dag_arrow(
          mapping = dag_mapping,
          data = compose_edge_data(data, filter_direction("<->")),
          arrow_head = arrow_head,
          arrow_fins = arrow_fins %||% ggarrow::arrow_head_wings(),
          arrow_mid = arrow_mid,
          resect = resect,
          linewidth = linewidth,
          length = arrow_length,
          show.legend = show.legend
        )
      )
    },
    "arc" = list(
      geom_dag_arrow_arc(
        mapping = dag_mapping,
        data = compose_edge_data(data, filter_direction("->")),
        arrow_head = arrow_head,
        arrow_fins = arrow_fins,
        arrow_mid = arrow_mid,
        curvature = curvature,
        resect = resect,
        linewidth = linewidth,
        length = arrow_length,
        show.legend = show.legend
      ),
      geom_dag_arrow_arc(
        mapping = dag_mapping,
        data = compose_edge_data(data, filter_direction("<->")),
        arrow_head = arrow_head,
        arrow_fins = arrow_fins %||% ggarrow::arrow_head_wings(),
        arrow_mid = arrow_mid,
        curvature = curvature,
        unset = "curvature",
        resect = resect,
        linewidth = linewidth,
        length = arrow_length,
        show.legend = show.legend
      )
    ),
    "diagonal" = list(
      geom_dag_arrow_arc(
        mapping = dag_mapping,
        data = compose_edge_data(data, filter_direction("->")),
        arrow_head = arrow_head,
        arrow_fins = arrow_fins,
        arrow_mid = arrow_mid,
        curvature = curvature,
        resect = resect,
        linewidth = linewidth,
        length = arrow_length,
        show.legend = show.legend
      ),
      geom_dag_arrow_arc(
        mapping = dag_mapping,
        data = compose_edge_data(data, filter_direction("<->")),
        arrow_head = arrow_head,
        arrow_fins = arrow_fins %||% ggarrow::arrow_head_wings(),
        arrow_mid = arrow_mid,
        curvature = curvature,
        unset = "curvature",
        resect = resect,
        linewidth = linewidth,
        length = arrow_length,
        show.legend = show.legend
      )
    )
  )
}

#' Add common DAG layers to a ggplot
#'
#' `geom_dag()` is a helper function that adds common DAG layers to a ggplot.
#' The purpose of `geom_dag()` is to simplify making custom DAGs. Most custom
#' DAGs need the same basic layers, and so this function greatly reduces typing.
#' It is not a true geom in that it adds many types of geoms to the plot (by
#' default, edges, nodes, and text). While the underlying layers, all available
#' in ggdag, are true geoms, we usually need a consistent set of layers to make
#' a DAG. `geom_dag()` provides this. Because `geom_dag()` is not a true geom,
#' you'll find that it is awkward for sophisticated customization. When you hit
#' that point, you should use the underlying geoms directly.
#'
#' @inheritParams ggplot2::geom_point
#' @param size A numeric value scaling the size of all elements in the DAG. This
#'   allows you to change the scale of the DAG without changing the proportions.
#' @param edge_type The type of edge, one of "link_arc", "link", "arc",
#'   "diagonal". `edge_route` applies to `"link_arc"` and `"link"` only:
#'   `"arc"` and `"diagonal"` bend every edge already, so they ignore it.
#' @param edge_engine The engine used to draw edges. Either `"ggraph"`
#'   (default) or `"ggarrow"`. When `"ggarrow"`, edges are drawn using
#'   [ggarrow][ggarrow::ggarrow-package] geoms, which support additional
#'   customization via the `arrow_head`, `arrow_fins`, and `arrow_mid` global
#'   options (see [ggdag_options_set()]). The `curvature` option is read by
#'   both engines, but each engine draws that value with its own depth and to
#'   its own side.
#' @param edge_route How the ggarrow engine draws directed edges, one of
#'   `"straight"` (the default), `"spline"`, or `"orthogonal"`. `"spline"`
#'   detours an edge whose path a node blocks around that node with a smooth
#'   curve; `"orthogonal"` draws every edge as axis-aligned runs with rounded
#'   corners. Both decide the geometry in the units of the device when the
#'   plot is drawn. The ggraph engine cannot route and warns when asked to.
#' @param edge_route_options An object from [edge_route_options()] carrying
#'   the constants the router draws with, or `NULL` (the default) for the
#'   router's own. It is read only when `edge_route` names a routing mode.
#' @param node_size The size of the nodes.
#' @param text_size The size of the text.
#' @param label_size The size of the labels.
#' @param text_col The color of the text.
#' @param label_col The color of the labels.
#' @param edge_width The width of the edges.
#' @param edge_cap The distance, in millimeters, that each edge stops short of
#'   the center of the node at either end, scaled by `size`. When neither this
#'   argument nor the `ggdag.edge_cap` option is set, either edge engine
#'   stops each end of an edge 2 mm outside the outline of the node drawn
#'   there, a gap also scaled by `size`, following that node's size and
#'   shape, so an arrowhead keeps the same distance from a large node as from
#'   a small one, and from the side of a square node as from a circle. A
#'   number fixes the cap at every end.
#' @param arrow_length The length of arrows on edges.
#' @param use_edges A logical value. Include a `geom_dag_edges*()` function? If
#'   `TRUE`, which is determined by `edge_type`.
#' @param use_nodes A logical value. Include `geom_dag_point()`?
#' @param use_stylized A logical value. Include `geom_dag_node()`?
#' @param use_text A logical value. Include `geom_dag_text()`?
#' @param use_labels A logical value. Include a label geom? The specific geom
#'   used is controlled by `label_geom`. A DAG that carries no labels has
#'   nothing for the geom to draw, and the layer is left out rather than
#'   drawn empty, so the plot is the one you would get without the argument.
#' @param label_geom A geom function to use for drawing labels when
#'   `use_labels = TRUE`. Default is `geom_dag_label_auto`. Other options
#'   include `geom_dag_label_auto2`, `geom_dag_text_auto`, `geom_dag_label`,
#'   `geom_dag_label_repel`, `geom_dag_text_repel`, `geom_dag_label_repel2`,
#'   and `geom_dag_text_repel2`. To change a parameter that `geom_dag()` sets
#'   on the label layer itself, such as `size` or `col`, wrap the label geom
#'   and write your value after the dots:
#'   `label_geom = function(...) geom_dag_label_auto(..., size = 4.6)`. The
#'   value written last is the one the layer uses, so yours takes effect. The
#'   mirror shape, `function(...) geom_dag_label_auto(size = 4.6, ...)`, writes
#'   your value first and therefore loses to the value `geom_dag()` writes.
#' @param label_wrap Width in characters to wrap the label text to. Only the
#'   automatic label geoms, [geom_dag_label_auto()] and
#'   [geom_dag_text_auto()], wrap their text; the repel label geoms are not
#'   given it. `NULL`, the default, wraps nothing, and the `ggdag.label_wrap`
#'   option sets it for every plot.
#' @param n_edge_points Number of points traced along each edge for label
#'   placement, passed to the label geom. `NULL`, the default, uses the geom's
#'   own default: 50 points per edge for the repel geoms, and 20 per curved
#'   edge for the automatic geoms. For the repel geoms, 0 turns edge repulsion
#'   off.
#' @param n_node_points Target number of invisible skeleton points filling the
#'   disc that covers each node for label repulsion: a center point plus four
#'   concentric rings, each holding at least six points, so every value from 1
#'   to 16 gives the same 25 points per node. Passed to repel label geoms.
#'   Defaults to `NULL` (uses `StatNodesRepel` default of 12). Set to 0 to
#'   disable. The disc is measured in data units, so it matches the drawn node
#'   only on a panel about 180 mm wide; see [geom_dag_label_repel()].
#' @param unified_legend A logical value. When `TRUE` and both `use_edges` and
#'   `use_nodes` are `TRUE`, creates a unified legend entry showing both nodes
#'   and edges in a single key, and hides the separate edge legend. This creates
#'   a single, more compact legend. Default is `TRUE`.
#' @param key_glyph A function to use for drawing the legend key glyph for nodes.
#'   If `NULL` (the default), the glyph is chosen automatically based on the
#'   `unified_legend` setting. When provided, this overrides the automatic
#'   selection. Common options include `draw_key_dag_point`,
#'   `draw_key_dag_combined`, and `draw_key_dag_collider`.
#' @param label The bare name of a column to use for labels.
#'   If `use_labels = TRUE`, the default is to use `label`.
#' @param text The bare name of a column to use for `geom_dag_text()`. If
#'   `use_text = TRUE`, the default is to use `name`.
#' @param node Deprecated.
#' @param stylized Deprecated.
#'
#' @return A list of ggplot2 layer elements
#'
#' @examples
#' # Basic usage with ggdag
#' library(ggplot2)
#' dag <- dagify(y ~ x, z ~ y)
#' ggplot(dag, aes_dag()) +
#'   geom_dag()
#' ggplot(dag, aes_dag()) +
#'   geom_dag(size = 1.5)
#' ggplot(dag, aes_dag()) +
#'   geom_dag(size = 1.5, text_size = 8)
#'
#' # Using different label geoms
#' dag_labeled <- dagify(
#'   y ~ x,
#'   z ~ y,
#'   labels = c(x = "Exposure", y = "Mediator", z = "Outcome")
#' )
#'
#' # Default: automatically placed labels
#' ggplot(dag_labeled, aes_dag()) +
#'   geom_dag(use_labels = TRUE)
#'
#' # Static labels
#' ggplot(dag_labeled, aes_dag()) +
#'   geom_dag(use_labels = TRUE, label_geom = geom_dag_label)
#'
#' # Repelling text instead of labels
#' ggplot(dag_labeled, aes_dag()) +
#'   geom_dag(use_labels = TRUE, label_geom = geom_dag_text_repel)
#'
#' @export
geom_dag <- function(
  data = NULL,
  size = 1,
  edge_type = c("link_arc", "link", "arc", "diagonal"),
  edge_engine = ggdag_option("edge_engine", "ggraph"),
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
  n_edge_points = NULL,
  n_node_points = NULL,
  unified_legend = TRUE,
  key_glyph = NULL,
  label = NULL,
  text = NULL,
  node = deprecated(),
  stylized = deprecated(),
  edge_route = ggdag_option("edge_route", "straight"),
  edge_route_options = ggdag_option("edge_route_options", NULL),
  label_wrap = ggdag_option("label_wrap", NULL)
) {
  use_nodes <- check_arg_node(node, use_nodes)
  use_stylized <- check_arg_stylized(stylized, use_stylized)
  edge_engine <- match.arg(edge_engine, c("ggraph", "ggarrow"))
  check_edge_route_options(edge_route_options, call = rlang::current_env())

  # An unset cap stops each edge end beyond the node drawn there, under
  # either engine, and the automatic label geoms cut the edges they trace at
  # the same ends. The edges take the cap of a circle node of this size for
  # an end with no node drawn at it.
  node_aware_caps <- is.null(edge_cap)
  edge_cap <- single_edge_cap(edge_cap, node_size)

  sizes <- c(
    cap = edge_cap,
    node = node_size,
    text = text_size,
    label = label_size,
    edge = edge_width,
    arrow = arrow_length,
    box_padding = 0.5
  ) *
    size

  if (isTRUE(use_edges)) {
    # Hide edge legend when using unified legend with both edges and nodes
    edge_show_legend <- !(isTRUE(unified_legend) && isTRUE(use_nodes))

    if (missing(edge_type)) {
      edge_type <- ggdag_option("edge_type", "link_arc")
    }
    edge_type <- match.arg(edge_type)

    if (identical(edge_engine, "ggarrow")) {
      edge_geom <- geom_dag_ggarrow_edges(
        edge_type = edge_type,
        sizes = sizes,
        show.legend = edge_show_legend,
        data = data,
        edge_route = edge_route,
        edge_route_options = edge_route_options
      )
    } else {
      # the layers report an ignored routing for themselves, for the sake of
      # the plots a user assembles from them; here the whole plot reports it
      # once, through the `ignored_edge_route` attribute below
      if (edge_type == "link_arc") {
        edge_geom <- without_edge_route_warning(geom_dag_edges(
          ggplot2::aes(
            start_cap = ggraph::circle(sizes[["cap"]], "mm"),
            end_cap = ggraph::circle(sizes[["cap"]], "mm")
          ),
          data_directed = compose_edge_data(data, filter_direction("->")),
          data_bidirected = compose_edge_data(data, filter_direction("<->")),
          edge_engine = "ggraph",
          edge_width = sizes[["edge"]],
          arrow_directed = grid::arrow(
            length = grid::unit(sizes[["arrow"]], "pt"),
            type = "closed"
          ),
          arrow_bidirected = grid::arrow(
            length = grid::unit(sizes[["arrow"]], "pt"),
            ends = "both",
            type = "closed"
          ),
          show.legend = edge_show_legend
        ))
      } else {
        edge_geom <- without_edge_route_warning(ggraph_edges_by_direction(
          edge_type,
          ggplot2::aes(
            start_cap = ggraph::circle(sizes[["cap"]], "mm"),
            end_cap = ggraph::circle(sizes[["cap"]], "mm")
          ),
          data_directed = compose_edge_data(data, filter_direction("->")),
          data_bidirected = compose_edge_data(data, filter_direction("<->")),
          edge_width = sizes[["edge"]],
          arrow_length = grid::unit(sizes[["arrow"]], "pt"),
          show.legend = edge_show_legend
        ))
      }
    }

    if (node_aware_caps) {
      edge_geom <- with_node_aware_caps(
        edge_geom,
        gap = node_edge_gap_mm * size,
        fallback_extent = node_radius_mm(sizes[["node"]])
      )
    }
  } else {
    edge_geom <- NULL
  }

  if (isTRUE(use_nodes)) {
    # Determine key glyph: use provided glyph or select based on unified_legend
    node_key_glyph <- if (!is.null(key_glyph)) {
      key_glyph
    } else if (isTRUE(unified_legend) && isTRUE(use_edges)) {
      draw_key_dag_combined
    } else {
      draw_key_dag_point
    }

    # the key draws the ornament this plot's edges are drawn with, which the
    # argument settles even when the global option says otherwise
    node_key_glyph <- dag_key_glyph(node_key_glyph, edge_engine)

    if (isTRUE(use_stylized)) {
      node_geom <- geom_dag_node(
        size = sizes[["node"]],
        data = data,
        key_glyph = node_key_glyph
      )
    } else {
      node_geom <- geom_dag_point(
        size = sizes[["node"]],
        data = data,
        key_glyph = node_key_glyph
      )
    }
  } else {
    node_geom <- NULL
  }

  text <- rlang::enquo(text)

  if (is_quo_logical(text)) {
    # `ggdag()` and the quick plotters pass `text` on to here, so the warning
    # names the argument rather than this function
    deprecate_warn(
      "0.3.0",
      I("Passing a logical to `text`"),
      details = paste0(
        "Set `use_text = ",
        rlang::quo_text(text),
        "`. ",
        "To use a variable other than node names, set `text = variable_name`"
      ),
      user_env = user_call_env()
    )

    use_text <- as.logical(rlang::quo_text(text))
    text <- NULL
  }

  if (isTRUE(use_text)) {
    text <- rlang::enquo(text)
    if (!rlang::quo_is_null(text)) {
      mapping <- ggplot2::aes(label = !!text)
    } else {
      mapping <- NULL
    }

    text_geom <- geom_dag_text(
      mapping = mapping,
      data = data,
      col = text_col,
      size = sizes[["text"]]
    )
  } else {
    text_geom <- NULL
  }

  if (is.character(use_labels)) {
    deprecate_warn(
      "0.3.0",
      I("Passing a column name to `use_labels`"),
      details = paste0(
        "Set `use_labels = TRUE` ",
        "and `label = ",
        use_labels,
        "`"
      ),
      user_env = user_call_env()
    )

    label <- rlang::sym(use_labels)
    use_labels <- TRUE
  }

  if (isTRUE(use_labels)) {
    label <- rlang::enquo(label)

    # A caller who names no column asks for the DAG's labels, and the mapping
    # to the `label` column is written here rather than by the caller. A DAG
    # that carries no labels has no such column, and the layer is dropped when
    # the plot it joins turns out to be one of those.
    generated_label <- rlang::quo_is_null(label)
    if (generated_label) {
      label <- rlang::quo(label)
    }

    if (rlang::quo_is_symbol(label)) {
      label <- rlang::get_expr(label)
    }

    # Build common parameters
    common_params <- list(
      mapping = ggplot2::aes(label = !!label),
      data = data,
      size = sizes[["label"]] * 1.1,
      col = label_col,
      show.legend = FALSE
    )

    # A label geom tagged with dag_node_aware() places its labels around the
    # drawn nodes and edges, so it is handed the node geometry parameters; a
    # geom without the tag gets only the common parameters. The tag's extra
    # names add the parameters only some of the tagged geoms take.
    if (isTRUE(attr(label_geom, "dag_node_aware"))) {
      common_params$node_size <- sizes[["node"]]
      common_params$n_edge_points <- n_edge_points
      common_params$n_node_points <- n_node_points
      common_params$box.padding <- sizes[["box_padding"]] *
        (attr(label_geom, "dag_node_aware_box_padding") %||% 1)
      common_params$max.overlaps <- Inf
      extra <- attr(label_geom, "dag_node_aware_extra")
      # the edges that follow the nodes hand the label stat their caps at
      # each end instead of a single cap
      if ("edge_cap" %in% extra && !node_aware_caps) {
        common_params$edge_cap <- sizes[["cap"]]
      }
      if ("wrap" %in% extra && !is.null(label_wrap)) {
        common_params$wrap <- label_wrap
      }
    }

    # The label layer stays wrapped so that it can read the edge layers of the
    # plot it is added to; `node_size` is already threaded here, so the wrapper
    # leaves it alone.
    label_geom_result <- do.call(label_geom, common_params)
    label_geom_result <- fill_auto_label_params(
      label_geom_result,
      edge_cap = if (!node_aware_caps) sizes[["cap"]],
      wrap = label_wrap
    )
    if (generated_label && !is.null(label_geom_result)) {
      attr(label_geom_result, "dag_generated_label") <- TRUE
    }
  } else {
    label_geom_result <- NULL
  }

  result <- list(
    node_geom,
    edge_geom,
    text_geom,
    label_geom_result
  )

  # `edge_route` is a ggarrow feature; the ggraph engine has nowhere to put a
  # detour, so the layers carry the value they could not draw and
  # `ggplot_add()` says so once for the whole plot.
  ignored_route <- if (
    isTRUE(use_edges) &&
      identical(edge_engine, "ggraph") &&
      !identical(edge_route, "straight")
  ) {
    edge_route
  } else {
    NULL
  }

  structure(
    result,
    class = "geom_dag_layers",
    ignored_edge_route = ignored_route
  )
}

# `geom_dag()` takes no mapping of its own and every layer it builds inherits
# from the plot, so the plot mapping is the only place the DAG aesthetics can
# come from. Without them the edge stats reach a layer with no positions and
# fail on the empty subscript, so say what is missing instead. A layer needs
# only the aesthetics it reads, and the mapping it reads them from is settled
# when the plot is built rather than when the layer is added, because
# `aes_dag()` can follow `geom_dag()`.
check_dag_mapping <- function(layer, plot, needed) {
  plot_data <- plot$data
  if (inherits(plot_data, "tidy_dagitty")) {
    plot_data <- pull_dag_data(plot_data)
  }
  missing_aes <- setdiff(needed, resolved_layer_aes(layer, plot))

  # data without the DAG columns is not a tidy DAG at all, and `aes_dag()`
  # would not fix it, so leave that plot to ggplot2 to report
  dag_columns <- c("x", "y", "xend", "yend")
  is_dag_data <- is.data.frame(plot_data) &&
    all(dag_columns %in% names(plot_data))
  if (length(missing_aes) == 0 || !is_dag_data) {
    return(invisible(NULL))
  }

  abort(
    c(
      "{.fun geom_dag} needs the DAG aesthetics on the plot.",
      "x" = "The plot mapping does not set {.field {missing_aes}}.",
      "i" = "Build the plot with {.code ggplot(dag, aes_dag()) + geom_dag()}."
    ),
    error_class = "ggdag_missing_error",
    call = quote(geom_dag())
  )
}

# The aesthetics a layer has once it inherits the plot's, which is where
# `aes_dag()` puts the DAG aesthetics. Only the names are asked for, so a
# mapping is never evaluated here.
resolved_layer_aes <- function(layer, plot) {
  mapped <- names(layer$mapping)
  if (!identical(layer$inherit.aes, FALSE)) {
    mapped <- union(mapped, names(plot$mapping))
  }
  mapped
}

# The DAG aesthetics a layer reads: an edge runs from one node to another, and
# everything else `geom_dag()` draws sits on a single node.
dag_layer_needs <- function(item) {
  if (inherits(item, c("dag_edge_layer", "dag_arrow_layer"))) {
    c("x", "y", "xend", "yend")
  } else {
    c("x", "y")
  }
}

# A layer already holding the aesthetics it needs can only keep them, since a
# plot mapping grows as more of it is added, so it is left as it is. A layer
# still missing one waits for the finished plot to say whether the mapping
# ever arrived, and the wrapper is what carries the question there.
defer_dag_mapping_check <- function(item, plot) {
  needed <- dag_layer_needs(item)
  wrapped <- inherits(
    item,
    c("dag_layer", "dag_edge_layer", "dag_arrow_layer")
  )
  layer <- if (wrapped) .subset2(item, "layer") else item

  if (all(needed %in% resolved_layer_aes(layer, plot))) {
    return(item)
  }

  layer <- plot_aware_layer(layer, function(self, plot) {
    check_dag_mapping(self, plot, needed)
  })

  if (!wrapped) {
    return(layer)
  }

  item[["layer"]] <- layer
  item
}

#' @exportS3Method ggplot2::ggplot_add
ggplot_add.geom_dag_layers <- function(object, plot, ...) {
  plot_data <- plot$data
  if (inherits(plot_data, "tidy_dagitty")) {
    plot_data <- pull_dag_data(plot_data)
  }
  has_curvature <- "edge_curvature" %in% names(plot_data)
  wants_curve <- wants_edge_curvature(plot_data)
  curvature_ignored <- FALSE

  object <- drop_empty_label_layer(object, plot)

  for (item in flatten_dag_layers(object)) {
    if (has_curvature && inherits(item, "dag_arrow_layer")) {
      item <- inject_edge_curvature(item)
    }
    if (wants_curve && inherits(item, "dag_edge_layer")) {
      curvature_ignored <- TRUE
    }
    item <- defer_dag_mapping_check(item, plot)
    plot <- ggplot2::ggplot_add(item, plot, ...)
  }

  if (curvature_ignored) {
    warn_ignored_edge_curvature()
  }

  ignored_route <- attr(object, "ignored_edge_route")
  if (!is.null(ignored_route)) {
    warn_ignored_edge_route(ignored_route)
  }

  plot
}

# `geom_dag(use_labels = TRUE)` maps the `label` column whether or not the
# DAG carries labels, and a DAG without them has no such column for the label
# layer to draw. `use_labels` on that DAG asks for labels the DAG does not
# have, so the layer is dropped and the plot draws as it would without the
# argument, rather than failing on a column that is not in the data. The
# layer is dropped whichever geom draws it, because the mapping that names
# the column is written by `geom_dag()` rather than by the geom.
drop_empty_label_layer <- function(object, plot) {
  for (i in seq_along(object)) {
    item <- object[[i]]
    if (!isTRUE(attr(item, "dag_generated_label"))) {
      next
    }

    data <- layer_source_data(item, plot)
    if (!is.null(data) && !"label" %in% names(data)) {
      object[i] <- list(NULL)
    }
  }

  object
}

# `geom_dag()` hands back a list that can hold further lists, because an edge
# type such as `link_arc` needs a layer per edge direction. The wrapped layer
# classes are lists too, so they are the leaves of the walk rather than
# something to iterate into: routing them through `ggplot_add()` themselves is
# what gives them their caps and their discovered node size.
flatten_dag_layers <- function(object) {
  leaves <- list()
  for (item in object) {
    if (is.null(item)) {
      next
    }
    is_branch <- is.list(item) &&
      !inherits(item, "ggproto") &&
      !inherits(item, "dag_arrow_layer") &&
      !inherits(item, "dag_edge_layer") &&
      !inherits(item, "dag_layer")
    if (is_branch) {
      leaves <- c(leaves, flatten_dag_layers(item))
    } else {
      leaves <- c(leaves, list(item))
    }
  }
  leaves
}

# A layer is an environment, so the mapping goes onto a copy: the caller may be
# holding the layer this one was built from.
inject_edge_curvature <- function(item) {
  layer <- clone_layer(.subset2(item, "layer"))
  layer$mapping$edge_curvature <- rlang::quo(.data$edge_curvature)
  dag_arrow_layer(layer)
}

# Whether the data behind a plot asks for a curvature on some individual edge.
# A column of zeros is the shape `tidy_dagitty()` leaves behind once any edge
# has been curved and then uncurved, and asks for nothing.
wants_edge_curvature <- function(dag_data) {
  "edge_curvature" %in%
    names(dag_data) &&
    any(dag_data$edge_curvature != 0, na.rm = TRUE)
}

# Report the per-edge curvature and the edge routing that the ggraph edge
# layers about to be added cannot draw. Called by each function that builds
# ggraph edge layers of its own, so that the plotters which pass
# `use_edges = FALSE` to `geom_dag()` are as loud about the two ggarrow-only
# features as `geom_dag()` itself.
warn_if_ggarrow_only_ignored <- function(dag_data) {
  if (wants_edge_curvature(dag_data)) {
    warn_ignored_edge_curvature()
  }
  edge_route <- ggdag_option("edge_route", "straight")
  if (!identical(edge_route, "straight")) {
    warn_ignored_edge_route(edge_route)
  }
  invisible(NULL)
}

# The four layers named after a ggraph edge geom draw every edge along the path
# of that geom, so none of them can route one. A plot built by hand out of them
# has nowhere else to hear that, so each of them says it for itself. The
# package's own ggraph plots report the routing once for the whole plot and
# silence this with `without_edge_route_warning()`.
warn_layer_ignored_edge_route <- function() {
  edge_route <- ggdag_option("edge_route", "straight")
  if (!identical(edge_route, "straight")) {
    warn_ignored_edge_route(edge_route)
  }
  invisible(NULL)
}

# Build ggraph edge layers without letting each of them report the ignored
# routing, for a caller that reports it once for the whole plot instead.
without_edge_route_warning <- function(expr) {
  withCallingHandlers(
    expr,
    ggdag_edge_route_warning = function(cnd) rlang::cnd_muffle(cnd)
  )
}

# The ggarrow edge layers take an ornament object, from `arrow_head_wings()`
# and its siblings, rather than a `grid::arrow()` specification, and no
# faithful translation between the two exists. A specification the caller
# wrote would otherwise be dropped without a word.
warn_ignored_edge_arrows <- function() {
  warn(
    c(
      "Arrow specifications from {.fun grid::arrow} are drawn by the ggraph edge engine only.",
      "x" = "The {.val ggarrow} engine is drawing these edges, so {.arg arrow_directed} and {.arg arrow_bidirected} are ignored.",
      "i" = "Set the ornaments with {.code ggdag_options_set(arrow_head = , arrow_fins = )}, or draw with {.code edge_engine = \"ggraph\"}."
    ),
    warning_class = "ggdag_edge_arrow_warning"
  )
}

# The ggraph edge geoms draw each edge along the path of their own edge type
# and have no draw-time hook to route one, so a routing the plot asked for
# would otherwise disappear without a word.
warn_ignored_edge_route <- function(edge_route) {
  warn(
    c(
      "Edge routing is drawn by the ggarrow edge engine only.",
      "x" = "The {.val ggraph} engine is drawing these edges, so the {.field edge_route} value {.val {edge_route}} is ignored.",
      "i" = 'Set {.code edge_engine = "ggarrow"}, or {.code ggdag_options_set(edge_engine = "ggarrow")}, to draw them.'
    ),
    warning_class = "ggdag_edge_route_warning"
  )
}

# The fan spreads one copy of each edge per open path by giving each copy a
# curvature, and a routed edge is drawn along the path the router chooses
# rather than along a curvature, so the two cannot both be drawn. The fan is
# the picture `ggdag_paths_fan()` exists to draw, so the routing gives way,
# and it says so with the class every dropped routing is reported under.
warn_dropped_fan_edge_route <- function() {
  edge_route <- ggdag_option("edge_route", "straight")
  if (identical(edge_route, "straight")) {
    return(invisible(FALSE))
  }

  warn(
    c(
      "The fan is drawn rather than the edge routing.",
      "x" = "{.fun ggdag_paths_fan} spreads one copy of each edge per open path by curvature, which a routed edge cannot carry, so the {.field edge_route} value {.val {edge_route}} is dropped.",
      "i" = "Use {.fun ggdag_paths} to draw the same paths with routed edges."
    ),
    warning_class = "ggdag_edge_route_warning"
  )
  invisible(TRUE)
}

# The ggraph edge geoms draw each edge with the curvature of their own edge
# type and have nowhere to put a per-edge value, so a curvature the plot asked
# for would otherwise disappear without a word.
warn_ignored_edge_curvature <- function() {
  warn(
    c(
      "Per-edge curvature is drawn by the ggarrow edge engine only.",
      "x" = "The {.val ggraph} engine is drawing these edges, so the {.field edge_curvature} values are ignored.",
      "i" = 'Set {.code edge_engine = "ggarrow"}, or {.code ggdag_options_set(edge_engine = "ggarrow")}, to draw them.'
    ),
    warning_class = "ggdag_edge_curvature_warning"
  )
}

is_quo_logical <- function(x) {
  rlang::quo_text(x) == "TRUE" || rlang::quo_text(x) == "FALSE"
}

#' Create a new ggplot
#'
#' @inheritParams ggplot2::ggplot
#'
#' @return A ggplot initialized with the DAG's tidy data and with its position
#'   scales expanded to fit the nodes.
#' @examples
#' library(ggplot2)
#' dag <- dagify(y ~ x + z, x ~ z)
#'
#' ggplot(tidy_dagitty(dag), aes_dag()) +
#'   geom_dag() +
#'   theme_dag()
#' @export
#' @rdname ggplot.tidy_dagitty
#' @importFrom ggplot2 ggplot aes
ggplot.tidy_dagitty <- function(data = NULL, mapping = aes(), ...) {
  dag_data <- fortify(data)

  # A layer that routes around the nodes needs the axis the layers run along,
  # which the layout that placed them recorded; the plot's own data is where
  # every layer can see it.
  direction <- layout_direction(data)
  if (!is.null(direction)) {
    attr(dag_data, "layout_direction") <- direction
  }

  p <- ggplot2::ggplot(dag_data, mapping = mapping, ...)

  p <- silence_scales(p)

  p +
    expand_dag_plot(
      dag_data,
      expand_x = expansion(c(0.10, 0.10)),
      expand_y = expansion(c(0.10, 0.10))
    )
}

#' @rdname ggplot.tidy_dagitty
#' @export
ggplot.dagitty <- ggplot.tidy_dagitty
