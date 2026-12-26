# Custom Legend Key Functions for ggdag
# Focused implementation of essential glyph functions for better legend appearance

#' @importFrom grid pointsGrob segmentsGrob gpar arrow unit grobTree
#' @importFrom ggplot2 .pt .stroke alpha

# Helper function to calculate appropriate legend box size
# Mimics ggplot2's default calculation but with a scale factor
calculate_key_box_size <- function(size, linewidth = 0, scale_factor = 1) {
  # Handle NA values by replacing with defaults
  if (is.na(size)) {
    size <- 16
  }
  if (is.na(linewidth)) {
    linewidth <- 0
  }
  if (is.na(scale_factor)) {
    scale_factor <- 1
  }

  # ggplot2's default: (size + linewidth) / 10 converts mm to cm
  # We apply our scale factor to get proportional box size
  ((size * scale_factor) + linewidth) / 10
}

# The engine a legend key should draw with. A plot built with an explicit
# `edge_engine` carries it here in the key's parameters, since the option alone
# would describe a different plot.
key_edge_engine <- function(params) {
  params$edge_engine %||% ggdag_option("edge_engine", "ggraph")
}

key_draws_arrows <- function(params) {
  identical(key_edge_engine(params), "ggarrow")
}

# Wrap a key glyph so that it draws for a known engine rather than for whichever
# one the option names at drawing time.
dag_key_glyph <- function(key_fn, edge_engine) {
  force(key_fn)
  force(edge_engine)
  function(data, params, size) {
    params$edge_engine <- edge_engine
    key_fn(data, params, size)
  }
}

# Build an arrow grob for legend keys, engine-aware.
# When edge_engine is "ggarrow", uses ggarrow::grob_arrow()
# to match the actual plot edge rendering. Otherwise uses grid::segmentsGrob().
build_key_arrow_grob <- function(
  x0,
  y0,
  x1,
  y1,
  colour,
  alpha = 1,
  lwd = 0.5 * .pt,
  arrow_length = unit(2, "mm"),
  params = list()
) {
  col <- ggplot2::alpha(colour, alpha)

  if (key_draws_arrows(params)) {
    arrow_head <- ggdag_option("arrow_head", NULL) %||%
      ggarrow::arrow_head_wings()
    ggarrow::grob_arrow(
      x = unit(c(x0, x1), "npc"),
      y = unit(c(y0, y1), "npc"),
      arrow_head = arrow_head,
      arrow_fins = NULL,
      length_head = arrow_length,
      shaft_width = unit(lwd / .pt, "mm"),
      force_arrow = TRUE,
      gp = gpar(
        col = NA,
        fill = col,
        lwd = 0.5 * .pt,
        linejoin = "round"
      )
    )
  } else {
    segmentsGrob(
      x0,
      y0,
      x1,
      y1,
      gp = gpar(
        fill = col,
        col = col,
        lwd = lwd
      ),
      arrow = arrow(length = arrow_length, type = "closed")
    )
  }
}

# The plotting symbol a legend key, or a layer that hands `shape` to grid
# itself, draws for `shape`. ggplot2 takes a shape by name, such as "circle
# filled", and translates it to its number when it draws a layer, so these
# translate it too: grid draws a character `pch` as its first letter.
key_point_shape <- function(shape) {
  shape <- shape %||% 19
  if (is.character(shape)) {
    shape <- ggplot2::translate_shape_string(shape)
  }
  shape
}

#' DAG point legend key (25% size)
#'
#' A custom legend key function that draws points at 25% of their normal size
#' with proportionally sized legend boxes. This creates much more compact
#' legends while maintaining visual clarity.
#'
#' @param data A data frame containing aesthetic information for the legend key
#' @param params Additional parameters (not currently used)
#' @param size Legend key size (not currently used)
#'
#' @return A grob object for the legend key
#' @examples
#' library(ggplot2)
#' dag <- dagify(y ~ x + z, x ~ z)
#'
#' ggplot(node_status(dag), aes_dag(color = status)) +
#'   geom_dag(key_glyph = draw_key_dag_point) +
#'   theme_dag()
#' @export
draw_key_dag_point <- function(data, params, size) {
  scale_factor <- 0.25
  point_size <- (data$size %||% 16) * scale_factor

  grob <- pointsGrob(
    0.5,
    0.5,
    pch = key_point_shape(data$shape),
    gp = gpar(
      col = alpha(data$colour %||% "black", data$alpha %||% 1),
      fill = alpha(data$fill %||% data$colour %||% "black", data$alpha %||% 1),
      fontsize = point_size * .pt,
      lwd = (data$stroke %||% 0.5) * .stroke / 3
    )
  )

  box_size <- calculate_key_box_size(
    data$size %||% 16,
    data$linewidth %||% 0,
    scale_factor
  )

  attr(grob, "width") <- box_size
  attr(grob, "height") <- box_size

  grob
}

#' Combined DAG legend key (horizontal node-edge-node)
#'
#' A custom legend key function that displays a complete DAG representation
#' showing two nodes connected by an arrow. This provides a unified legend
#' entry for plots that show both nodes and edges.
#'
#' @param data A data frame containing aesthetic information for the legend key
#' @param params Layer parameters. Their `edge_engine` decides how the key
#'   draws the arrow.
#' @param size Legend key size (not currently used)
#'
#' @return A grob object for the legend key
#' @examples
#' library(ggplot2)
#' dag <- dagify(y ~ x + z, x ~ z)
#'
#' ggplot(node_status(dag), aes_dag(color = status)) +
#'   geom_dag(key_glyph = draw_key_dag_combined) +
#'   theme_dag()
#' @export
draw_key_dag_combined <- function(data, params, size) {
  grob <- grobTree(
    # First point
    pointsGrob(
      0.2,
      0.5,
      pch = key_point_shape(data$shape),
      gp = gpar(
        col = alpha(data$colour %||% "black", data$alpha %||% 1),
        fill = alpha(
          data$fill %||% data$colour %||% "black",
          data$alpha %||% 1
        ),
        fontsize = 3 * .pt
      )
    ),
    # Arrow -- engine-aware rendering
    if (key_draws_arrows(params)) {
      build_key_arrow_grob(
        0.35,
        0.5,
        0.65,
        0.5,
        colour = data$colour %||% "black",
        alpha = data$alpha %||% 1,
        params = params
      )
    } else {
      segmentsGrob(
        0.35,
        0.5,
        0.65,
        0.5,
        gp = gpar(
          fill = alpha(data$colour %||% "black", data$alpha %||% 1),
          col = alpha(data$colour %||% "black", data$alpha %||% 1),
          lwd = 0.5 * .pt
        ),
        arrow = arrow(length = unit(2, "mm"), type = "closed")
      )
    },
    # Second point
    pointsGrob(
      0.8,
      0.5,
      pch = key_point_shape(data$shape),
      gp = gpar(
        col = alpha(data$colour %||% "black", data$alpha %||% 1),
        fill = alpha(
          data$fill %||% data$colour %||% "black",
          data$alpha %||% 1
        ),
        fontsize = 3 * .pt
      )
    )
  )

  # Wider box for horizontal arrangement, but still proportional
  box_height <- calculate_key_box_size(data$size %||% 16, 0, 0.4)
  box_width <- box_height * 2 # Twice as wide for horizontal layout

  attr(grob, "width") <- box_width
  attr(grob, "height") <- box_height

  grob
}

#' Collider pattern legend key (many-to-one)
#'
#' A custom legend key function that displays a collider pattern with two
#' nodes pointing to one central node. This is particularly useful for
#' visualizing collider relationships in DAGs.
#'
#' @param data A data frame containing aesthetic information for the legend key
#' @param params Layer parameters. Their `edge_engine` decides how the key
#'   draws the arrow.
#' @param size Legend key size (not currently used)
#'
#' @return A grob object for the legend key
#' @examples
#' dag <- dagify(m ~ x + y, y ~ z, x ~ z)
#'
#' ggdag_adjust(dag, "m", key_glyph = draw_key_dag_collider)
#' @export
draw_key_dag_collider <- function(data, params, size) {
  grob <- grobTree(
    # Upper input point
    pointsGrob(
      0.2,
      0.75,
      pch = key_point_shape(data$shape),
      gp = gpar(
        col = alpha(data$colour %||% "black", data$alpha %||% 1),
        fill = alpha(
          data$fill %||% data$colour %||% "black",
          data$alpha %||% 1
        ),
        fontsize = 3 * .pt
      )
    ),
    # Lower input point
    pointsGrob(
      0.2,
      0.25,
      pch = key_point_shape(data$shape),
      gp = gpar(
        col = alpha(data$colour %||% "black", data$alpha %||% 1),
        fill = alpha(
          data$fill %||% data$colour %||% "black",
          data$alpha %||% 1
        ),
        fontsize = 3 * .pt
      )
    ),
    # Output point
    pointsGrob(
      0.8,
      0.5,
      pch = key_point_shape(data$shape),
      gp = gpar(
        col = alpha(data$colour %||% "black", data$alpha %||% 1),
        fill = alpha(
          data$fill %||% data$colour %||% "black",
          data$alpha %||% 1
        ),
        fontsize = 3 * .pt
      )
    ),
    # Upper arrow -- engine-aware rendering
    if (key_draws_arrows(params)) {
      build_key_arrow_grob(
        0.35,
        0.7,
        0.65,
        0.55,
        colour = data$colour %||% "black",
        alpha = data$alpha %||% 1,
        lwd = 0.4 * .pt,
        arrow_length = unit(1.5, "mm"),
        params = params
      )
    } else {
      segmentsGrob(
        0.35,
        0.7,
        0.65,
        0.55,
        gp = gpar(
          fill = alpha(data$colour %||% "black", data$alpha %||% 1),
          col = alpha(data$colour %||% "black", data$alpha %||% 1),
          lwd = 0.4 * .pt
        ),
        arrow = arrow(length = unit(1.5, "mm"), type = "closed")
      )
    },
    # Lower arrow -- engine-aware rendering
    if (key_draws_arrows(params)) {
      build_key_arrow_grob(
        0.35,
        0.3,
        0.65,
        0.45,
        colour = data$colour %||% "black",
        alpha = data$alpha %||% 1,
        lwd = 0.4 * .pt,
        arrow_length = unit(1.5, "mm"),
        params = params
      )
    } else {
      segmentsGrob(
        0.35,
        0.3,
        0.65,
        0.45,
        gp = gpar(
          fill = alpha(data$colour %||% "black", data$alpha %||% 1),
          col = alpha(data$colour %||% "black", data$alpha %||% 1),
          lwd = 0.4 * .pt
        ),
        arrow = arrow(length = unit(1.5, "mm"), type = "closed")
      )
    }
  )

  # Square box for collider pattern
  box_size <- calculate_key_box_size(data$size %||% 16, 0, 0.5)

  attr(grob, "width") <- box_size
  attr(grob, "height") <- box_size

  grob
}

#' DAG edge legend key (arrow only)
#'
#' A custom legend key function that displays only an arrow (edge) without nodes.
#' This is appropriate for edge-specific legends where nodes are not relevant.
#'
#' @param data A data frame containing aesthetic information for the legend key
#' @param params Layer parameters. Their `edge_engine` decides how the key
#'   draws the arrow.
#' @param size Legend key size (not currently used)
#'
#' @return A grob object for the legend key
#' @examples
#' library(ggplot2)
#' library(ggraph)
#' dag <- dagify(y ~ x + z, x ~ z)
#'
#' ggplot(tidy_dagitty(dag), aes_dag()) +
#'   geom_dag_edges(aes(edge_colour = to), key_glyph = draw_key_dag_edge) +
#'   geom_dag_point() +
#'   theme_dag()
#' @export
draw_key_dag_edge <- function(data, params, size) {
  # always use a single arrow head
  arrow <- params[["arrow"]]
  if (!is.null(arrow)) {
    arrow$ends <- 2L
  }

  # Draw a horizontal line with an arrow
  edge_col <- data$edge_colour %||% data$colour %||% "black"
  edge_alpha <- data$edge_alpha %||% data$alpha %||% 1
  edge_lwd <- (data$edge_width %||% 0.6) * .stroke * 0.7

  if (key_draws_arrows(params)) {
    grob <- build_key_arrow_grob(
      0.2,
      0.5,
      0.8,
      0.5,
      colour = edge_col,
      alpha = edge_alpha,
      lwd = edge_lwd,
      params = params
    )
  } else {
    grob <- segmentsGrob(
      0.2,
      0.5,
      0.8,
      0.5,
      gp = gpar(
        col = alpha(edge_col, edge_alpha),
        fill = alpha(edge_col, edge_alpha),
        lwd = edge_lwd,
        lty = data$edge_linetype %||% data$linetype %||% 1
      ),
      arrow = arrow
    )
  }

  # Use standard box size for consistency
  # Handle both NULL and NA values for linewidth
  linewidth <- data$linewidth
  if (is.null(linewidth) || is.na(linewidth)) {
    linewidth <- 0.5
  }
  box_size <- calculate_key_box_size(16, linewidth, 0.4)

  attr(grob, "width") <- box_size
  attr(grob, "height") <- box_size

  grob
}

#' @importFrom stats setNames
# Helper function to handle missing circular column (issue #119)
handle_missing_circular_column <- function(data) {
  if (!"circular" %in% names(data)) {
    data$circular <- rep(FALSE, nrow(data))
  }
  data$circular[is.na(data$circular)] <- FALSE
  data
}

convert_group_to_integer <- function(data) {
  if (!is.null(data) && "group" %in% names(data) && is.character(data$group)) {
    unique_groups <- unique(data$group)
    group_mapping <- setNames(seq_along(unique_groups), unique_groups)
    data$group <- as.integer(group_mapping[data$group])
  }
  data
}

StatNodes <- ggplot2::ggproto(
  "StatNodes",
  ggplot2::Stat,
  compute_layer = function(data, scales, params) {
    if (all(c("xend", "yend") %in% names(data))) {
      data <- dplyr::select(data, -"xend", -"yend")
    }

    one_row_per_node(data)
  }
)

#' Keep one row per node per panel
#'
#' The tidy data holds a row per edge, so a node with several edges arrives
#' several times over and would be drawn once per row. The copies are drawn on
#' top of one another, and when an analysis column such as `path` is mapped to
#' an aesthetic they are not the same point: an unmarked copy drawn last hides
#' the marked one underneath it. The row carrying the most values is the one
#' that describes the node, so it is the one kept.
#'
#' A position alone does not identify a node: two nodes given the same
#' coordinates sit on top of one another, and collapsing them would draw one
#' node where the DAG has two, hiding the mistake rather than showing it. The
#' rows of one node share a label, so the label tells them apart wherever a
#' layer carries one.
#'
#' @param data A layer's data, with no edge columns.
#' @return `data`, with one row per node per panel.
#' @noRd
one_row_per_node <- function(data) {
  data <- unique(data)

  if (nrow(data) == 0 || any(c("x", "y") %nin% names(data))) {
    return(data)
  }

  panel <- if ("PANEL" %in% names(data)) data$PANEL else 1L
  node <- paste(data$x, data$y, panel, sep = "\r")
  if ("label" %in% names(data)) {
    node <- paste(node, data$label, sep = "\r")
  }

  # `group` follows the aesthetics rather than describing the node, and the
  # position columns are the key itself
  described <- setdiff(names(data), c("x", "y", "PANEL", "group"))
  described <- described[!vapply(data[described], is.list, logical(1))]
  n_missing <- rowSums(is.na(data[described]))

  # `order()` is stable, so among rows describing the node equally well the
  # first one still wins
  marked_first <- order(n_missing)
  keep <- marked_first[!duplicated(node[marked_first])]

  data[sort(keep), , drop = FALSE]
}

generate_disc_points <- function(node_radius, n_node_points) {
  # Dense filled disc: center + 4 concentric rings with staggered angles.
  # Each ring is offset by half a step so points cover diagonals, not just axes.
  n_rings <- 4
  disc_points <- data.frame(dx = 0, dy = 0) # center point
  for (ring in seq_len(n_rings)) {
    r <- node_radius * ring / n_rings
    # Scale points per ring with circumference; generous minimum
    n_ring <- max(6, round(n_node_points * ring / sum(seq_len(n_rings))))
    # Stagger each ring by half a step to avoid cross pattern
    offset <- if (ring %% 2 == 0) pi / n_ring else 0
    ring_angles <- seq(0, 2 * pi, length.out = n_ring + 1)[-1] + offset
    disc_points <- rbind(
      disc_points,
      data.frame(dx = r * cos(ring_angles), dy = r * sin(ring_angles))
    )
  }
  disc_points
}

# The radius of a drawn pch-19 node in millimetres: a node of size `s` covers
# a disc of radius `0.375 * s` mm on the page, at every device size.
node_radius_mm <- function(node_size) {
  0.375 * node_size
}

# The radius ggrepel gives a node when it places a label's segment endpoint.
# ggrepel converts `point.size` to centimetres as `point.size * .pt / .stroke /
# 20`, so this is the `point.size` whose segment radius matches the circle
# actually on the page.
node_point_size <- function(node_size) {
  node_radius_mm(node_size) * 2 * .stroke / .pt
}

# Positions along a straight edge, endpoints excluded unless asked for. Each
# row of the result carries the `edge_id` of the edge it sits on.
straight_edge_points <- function(
  edges,
  n_edge_points,
  include_endpoints = FALSE
) {
  t_vals <- seq(0, 1, length.out = n_edge_points + 2)
  if (!include_endpoints) {
    t_vals <- t_vals[-c(1, n_edge_points + 2)]
  }
  do.call(
    rbind,
    lapply(seq_len(nrow(edges)), function(i) {
      data.frame(
        edge_id = edge_key(
          edges$x[i],
          edges$y[i],
          edges$xend[i],
          edges$yend[i]
        ),
        x = edges$x[i] + t_vals * (edges$xend[i] - edges$x[i]),
        y = edges$y[i] + t_vals * (edges$yend[i] - edges$y[i]),
        PANEL = edges$PANEL[i],
        stringsAsFactors = FALSE
      )
    })
  )
}

# The stat that draws each bent edge geometry ggdag offers.
edge_geometry_stat <- function(type) {
  switch(
    type,
    arc = ggraph::StatEdgeArc,
    diagonal = ggraph::StatEdgeDiagonal,
    fan = ggraph::StatEdgeFan
  )
}

# Positions along the path the edge layer draws for these edges. The layer's own
# stat produces them, so the points sit on the curve the reader sees rather than
# on the chord between the two nodes. Each row of the result carries the
# `edge_id` of the edge it traces. One of the types carries its own tracer: a
# "curve" row is the quadratic Bezier arc drawn at that row's strength.
drawn_edge_points <- function(
  geometry,
  panel,
  n_edge_points,
  include_endpoints = FALSE
) {
  if (identical(geometry$type[[1]], "curve")) {
    return(curve_edge_points(
      geometry,
      panel,
      n_edge_points,
      include_endpoints
    ))
  }
  stat <- edge_geometry_stat(geometry$type[[1]])
  n_drawn <- geometry$n[[1]]
  params <- list(
    strength = geometry$strength[[1]],
    fold = geometry$fold[[1]],
    flipped = geometry$flipped[[1]]
  )

  # the bezier code behind the diagonal and fan geometries reads coordinates as
  # doubles, and a DAG laid out on a grid arrives with integer ones
  control_points <- stat$setup_data(
    data.frame(
      x = as.double(geometry$x),
      y = as.double(geometry$y),
      xend = as.double(geometry$xend),
      yend = as.double(geometry$yend),
      PANEL = panel,
      group = seq_len(nrow(geometry)),
      circular = geometry$circular,
      filter = TRUE,
      from = geometry$from,
      to = geometry$to,
      stringsAsFactors = FALSE
    ),
    params
  )

  if (nrow(control_points) == 0) {
    return(NULL)
  }

  # The path is traced at the resolution the layer draws it at and thinned from
  # there, so every obstacle sits on a corner of the polyline the reader sees
  # rather than between two of them.
  path <- stat$compute_panel(control_points, NULL, n = n_drawn)
  keep <- thin_path_index(path$index, n_edge_points, include_endpoints)
  path <- path[path$index %in% keep, ]

  # The key alone does not identify an edge: a fan draws two edges between the
  # same pair of nodes, so the row index tells them apart. Each point names
  # the layer that draws its edge, whose caps the edge is cut back by.
  key <- edge_key(geometry$x, geometry$y, geometry$xend, geometry$yend)
  data.frame(
    edge_id = paste(key[path$group], path$group, sep = "\r"),
    x = path$x,
    y = path$y,
    PANEL = path$PANEL,
    route_layer = spec_column(geometry, "route_layer", NA_integer_)[path$group],
    stringsAsFactors = FALSE
  )
}

# The positions along a drawn path, endpoints excluded unless asked for,
# closest to `n` evenly spaced ones.
thin_path_index <- function(index, n, include_endpoints = FALSE) {
  available <- sort(unique(index))
  if (!include_endpoints) {
    available <- available[available > 0 & available < 1]
  }
  if (length(available) == 0) {
    return(numeric())
  }

  wanted <- seq(0, 1, length.out = n + 2)
  if (!include_endpoints) {
    wanted <- wanted[-c(1, n + 2)]
  }
  unique(available[vapply(
    wanted,
    function(target) which.min(abs(available - target)),
    integer(1)
  )])
}

edge_key <- function(x, y, xend, yend) {
  paste(x, y, xend, yend, sep = "\r")
}

node_key <- function(x, y, panel) {
  paste(x, y, panel, sep = "\r")
}

# The two chord endpoints of each edge a scalar-curvature ggarrow curve layer
# draws, tagged with the curvature it is drawn at. `grid::curveGrob()` bends
# the arc in device units, so how far it bows from its chord is a property of
# the drawn page rather than of the data; the label grob traces it in
# millimetres at draw time from the curvature carried here. A curvature of 0,
# and a layer that never set one, leaves the chord.
arrow_chord_points <- function(geometry, panel) {
  key <- edge_key(geometry$x, geometry$y, geometry$xend, geometry$yend)
  curvature <- geometry$curvature
  curvature[is.na(curvature)] <- 0
  rows <- seq_len(nrow(geometry))
  data.frame(
    edge_id = rep(paste(key, "arrow", rows, sep = "\r"), each = 2),
    x = as.vector(rbind(geometry$x, geometry$xend)),
    y = as.vector(rbind(geometry$y, geometry$yend)),
    PANEL = panel,
    route_layer = rep(
      spec_column(geometry, "route_layer", NA_integer_),
      each = 2
    ),
    curvature = rep(curvature, each = 2),
    stringsAsFactors = FALSE
  )
}

# Positions along the arcs a per-edge-curvature layer draws. Each row of
# `geometry` is one edge whose `strength` is the curvature it is drawn at, so
# every row is traced at its own value; a strength of 0, or a strength the
# user never set, traces the straight chord, leaving the same obstacles a
# chord trace would.
curve_edge_points <- function(
  geometry,
  panel,
  n_edge_points,
  include_endpoints = FALSE
) {
  key <- edge_key(geometry$x, geometry$y, geometry$xend, geometry$yend)
  strength <- geometry$strength
  strength[is.na(strength)] <- 0
  do.call(
    rbind,
    lapply(seq_len(nrow(geometry)), function(i) {
      curve <- sample_curved_edge(
        geometry$x[i],
        geometry$y[i],
        geometry$xend[i],
        geometry$yend[i],
        curvature = strength[i],
        n = n_edge_points + 2
      )
      if (!include_endpoints) {
        curve <- curve[-c(1, nrow(curve)), , drop = FALSE]
      }
      # The key alone does not identify an edge: a mirrored pair runs between
      # the same nodes at opposite strengths, so the row index tells them
      # apart. All of a panel's curve rows are traced in one call, so the
      # index is distinct across every curve the panel draws.
      data.frame(
        edge_id = paste(key[[i]], "curve", i, sep = "\r"),
        x = curve$x,
        y = curve$y,
        PANEL = panel,
        route_layer = spec_column(geometry, "route_layer", NA_integer_)[[i]],
        stringsAsFactors = FALSE
      )
    })
  )
}

# Every node centre of one panel, once each, in the order the drawn scene
# builds them. An edge row names the node it starts at and the node it ends
# at, so the starts come first and each centre is taken where it first
# appears. The routed edge grob and the automatic label stat both collect
# their obstacle nodes here, which is what makes the node set the router is
# given identical for the two layers. Centres are compared on the same
# rounded key the routed grob names its nodes with, so a position that
# reaches the two layers through different arithmetic still counts once.
panel_node_centers <- function(data) {
  centers <- data.frame(x = data$x, y = data$y)
  if (all(c("xend", "yend") %in% names(data))) {
    has_end <- !is.na(data$xend) & !is.na(data$yend)
    centers <- rbind(
      centers,
      data.frame(x = data$xend[has_end], y = data$yend[has_end])
    )
  }
  keys <- routed_position_keys(centers$x, centers$y)
  centers <- centers[!duplicated(keys), , drop = FALSE]
  rownames(centers) <- NULL
  centers
}

# `n` positions along the polyline through (`x`, `y`) in order, evenly spaced
# by arc length, with the polyline's own vertices kept as well when
# `keep_vertices` is `TRUE`. The first and last rows are exactly the
# polyline's endpoints. A path a corner belongs to is sampled with its
# corners, so an obstacle sits on every turn the reader sees; a path already
# sampled finely enough, as the router's output is, is thinned to exactly `n`
# points instead.
sample_polyline <- function(x, y, n, keep_vertices = TRUE) {
  seg_len <- sqrt(diff(x)^2 + diff(y)^2)
  cum_len <- cumsum(c(0, seg_len))
  total <- cum_len[[length(cum_len)]]
  if (total == 0) {
    return(data.frame(x = rep(x[[1]], n), y = rep(y[[1]], n)))
  }

  positions <- seq(0, total, length.out = n)
  if (keep_vertices) {
    positions <- sort(unique(c(positions, cum_len)))
  }
  segment <- findInterval(positions, cum_len, rightmost.closed = TRUE)
  # A zero-length segment, from two vertices stacked at one position, has no
  # interior to interpolate over.
  t_vals <- ifelse(
    seg_len[segment] == 0,
    0,
    (positions - cum_len[segment]) / seg_len[segment]
  )
  sampled <- data.frame(
    x = x[segment] + t_vals * (x[segment + 1] - x[segment]),
    y = y[segment] + t_vals * (y[segment + 1] - y[segment])
  )
  last <- nrow(sampled)
  sampled$x[[1]] <- x[[1]]
  sampled$y[[1]] <- y[[1]]
  sampled$x[[last]] <- x[[length(x)]]
  sampled$y[[last]] <- y[[length(y)]]
  sampled
}

# Invisible points tracing each edge, used as obstacles in ggrepel's repulsion
# and by the automatic label stat. The rows of `edge_geometry` are the edges the
# plot's bent edge layers draw, one row each; an edge no such layer claims is
# traced as a straight chord, and so is an edge a straight layer draws beside
# the bent edge between the same two nodes, a "straight" row. `trace_arrows`
# also follows the edges a ggarrow curve layer draws, which reach the automatic
# label stat as the two ends of their chord and the curvature they are drawn at,
# because that arc is bent in millimetres when the plot is drawn. Without it a
# scalar-curvature layer's edges are traced as chords and a "curve" spec, from a
# layer that maps `edge_curvature`, as the arc its `strength` models in data
# space, which is what ggrepel's repulsion has always been given.
repel_edge_points <- function(
  edges,
  n_edge_points,
  edge_geometry = NULL,
  layout = NULL,
  include_endpoints = FALSE,
  trace_arrows = FALSE
) {
  if (n_edge_points <= 0 || nrow(edges) == 0) {
    return(NULL)
  }

  edge_geometry <- rescale_edge_geometry(edge_geometry, layout)

  # Geometry placed in panels, as the automatic label stat places it, holds
  # the rows each layer draws in each panel, so every panel is traced from
  # the rows drawn there alone, deduplicated within the panel.
  if (!is.null(edge_geometry) && "PANEL" %in% names(edge_geometry)) {
    panels <- unique(edges$PANEL)
    points <- lapply(seq_along(panels), function(panel_index) {
      panel <- panels[panel_index]
      in_panel <- as.character(edge_geometry$PANEL) == as.character(panel)
      geometry <- edge_geometry[in_panel %in% TRUE, , drop = FALSE]
      geometry$PANEL <- NULL
      repel_edge_points(
        edges[edges$PANEL == panel, , drop = FALSE],
        n_edge_points,
        if (nrow(geometry) > 0) dedupe_edge_geometry(geometry),
        include_endpoints = include_endpoints,
        trace_arrows = trace_arrows
      )
    })
    points <- points[!vapply(points, is.null, logical(1))]
    if (length(points) == 0) {
      return(NULL)
    }
    return(bind_edge_points(points))
  }

  geometry_type <- if (is.null(edge_geometry)) {
    character()
  } else {
    edge_geometry$type
  }
  is_routed <- geometry_type == "routed"
  is_straight_row <- geometry_type == "straight"

  # Which edges are bent on the page. `grid::curveGrob()` settles the bow of a
  # ggarrow arc in device units, so every edge such a layer draws carries the
  # curvature it is drawn at, whether the layer bends the whole of itself by
  # one curvature or maps `edge_curvature` for each edge; the ggraph arcs are
  # real data rows and carry none. Under `trace_arrows` both kinds reach the
  # automatic label stat as the two ends of their chord and that curvature,
  # for the label grob to trace in the millimetres the arc is bent in. The
  # engine is what decides this, not whether the aesthetic was mapped: the
  # same grob draws both, in the same units.
  spec_curvature <- if (is.null(edge_geometry)) {
    numeric()
  } else {
    spec_column(edge_geometry, "curvature", NA_real_)
  }
  is_device_curve <- geometry_type == "curve" & !is.na(spec_curvature)
  is_arrow <- geometry_type == "ggarrow_curve" |
    (trace_arrows & is_device_curve)
  arrow_geometry <- if (trace_arrows && any(is_arrow)) {
    edge_geometry[is_arrow, , drop = FALSE]
  } else {
    NULL
  }

  # A routed edge whose curvature the user never set is drawn along a path
  # the router decides in millimetres at draw time. The automatic label
  # engine calls that same router, so it is handed the chord endpoints and
  # the spec the edge is routed with and rebuilds the path itself; every
  # other consumer repels in data space with no draw-time hook, so it is
  # handed the plain chord, which is what repulsion was given before routing
  # existed. A curvature the user did set is never rerouted, so the edge is
  # traced as that arc, and an explicit zero as its chord, but the router is
  # still shown where those edges go, because it prices every other edge's
  # detour against them.
  routed_geometry <- NULL
  fixed_geometry <- NULL
  if (trace_arrows && any(is_routed)) {
    routed <- dedupe_routed_geometry(edge_geometry[is_routed, , drop = FALSE])
    curvature <- spec_column(routed, "curvature", NA_real_)
    routed_geometry <- routed[is.na(curvature), , drop = FALSE]
    fixed_geometry <- routed[!is.na(curvature), , drop = FALSE]
  }
  geometry_keys <- function(geometry) {
    if (is.null(geometry) || nrow(geometry) == 0) {
      return(character())
    }
    edge_key(geometry$x, geometry$y, geometry$xend, geometry$yend)
  }
  # an edge a straight layer draws is traced as its chord once, whatever
  # bent edges share its two nodes
  straight_keys <- character()
  if (any(is_straight_row)) {
    straight_keys <- geometry_keys(edge_geometry[
      is_straight_row,
      ,
      drop = FALSE
    ])
  }
  if (any(is_arrow | is_routed | is_straight_row)) {
    edge_geometry <- edge_geometry[
      !(is_arrow | is_routed | is_straight_row),
      ,
      drop = FALSE
    ]
  }
  drawn_keys <- geometry_keys(edge_geometry)
  arrow_keys <- geometry_keys(arrow_geometry)
  routed_keys <- geometry_keys(routed_geometry)
  fixed_keys <- geometry_keys(fixed_geometry)

  points <- list()
  panels <- unique(edges$PANEL)
  for (panel_index in seq_along(panels)) {
    # Subsetting rather than iterating keeps a factor PANEL a factor: a `for`
    # over a factor walks its labels as strings, and a string PANEL breaks
    # the by-position panel lookup at draw time.
    panel <- panels[panel_index]
    panel_edges <- edges[edges$PANEL == panel, , drop = FALSE]
    keys <- edge_key(
      panel_edges$x,
      panel_edges$y,
      panel_edges$xend,
      panel_edges$yend
    )

    is_straight <- !(keys %in%
      c(drawn_keys, arrow_keys, routed_keys, fixed_keys)) |
      keys %in% straight_keys
    if (any(is_straight)) {
      points[[length(points) + 1]] <- straight_edge_points(
        panel_edges[is_straight, , drop = FALSE],
        n_edge_points,
        include_endpoints
      )
    }

    if (any(keys %in% drawn_keys)) {
      # Edges drawn by one layer are traced together: a fan places each edge
      # according to how many others share its pair of nodes. Curve rows are
      # grouped by type alone: each traces independently at its own
      # `strength`, and splitting them by it would hand a mirrored pair to
      # separate calls as row 1 of each, colliding their edge ids.
      drawn <- edge_geometry[drawn_keys %in% keys, , drop = FALSE]
      group <- ifelse(
        drawn$type == "curve",
        drawn$type,
        paste(
          drawn$type,
          drawn$strength,
          drawn$n,
          drawn$fold,
          drawn$flipped,
          sep = "\r"
        )
      )
      for (rows in split(seq_len(nrow(drawn)), group)) {
        points[[length(points) + 1]] <- drawn_edge_points(
          drawn[rows, , drop = FALSE],
          panel,
          n_edge_points,
          include_endpoints
        )
      }
    }

    if (!is.null(arrow_geometry) && any(keys %in% arrow_keys)) {
      points[[length(points) + 1]] <- arrow_chord_points(
        arrow_geometry[arrow_keys %in% keys, , drop = FALSE],
        panel
      )
    }

    if (!is.null(routed_geometry) && any(keys %in% routed_keys)) {
      points[[length(points) + 1]] <- routed_chord_points(
        routed_geometry[routed_keys %in% keys, , drop = FALSE],
        panel
      )
    }

    if (!is.null(fixed_geometry) && any(keys %in% fixed_keys)) {
      points[[length(points) + 1]] <- routed_fixed_points(
        fixed_geometry[fixed_keys %in% keys, , drop = FALSE],
        panel,
        n_edge_points,
        include_endpoints
      )
    }
  }

  points <- points[!vapply(points, is.null, logical(1))]
  if (length(points) == 0) {
    return(NULL)
  }

  bind_edge_points(points)
}

# The routing spec a routed edge carries to the automatic label engine, which
# rebuilds the drawn path from it at draw time, with the value each column
# holds for an edge no routed layer draws. `route_follow_head` says whether
# the heads of the routed layer drawing the edge follow the nodes, which is
# when that layer hands the router each node's own cap, and
# `route_follow_fins` whether its fins do. `route_ornaments`
# carries the ornaments the layer draws, `route_layer` the index of the layer
# among the plot's layers, `route_scene` the index of the first layer of the
# scene the layer is routed in, and `route_node_size` the node size the layer
# routes with, which sets the router's constants and the disc of a node the
# layer does not know the shape of.
route_spec_blanks <- list(
  route_style = NA_character_,
  route_options = list(NULL),
  route_layer_axis = NA_character_,
  route_node_size = NA_real_,
  route_cap = NA_real_,
  route_follow_head = NA,
  route_follow_fins = NA,
  route_ornaments = list(NULL),
  route_layer = NA_integer_,
  route_scene = NA_integer_,
  route_fixed = NA,
  curvature = NA_real_
)

route_spec_columns <- names(route_spec_blanks)

# The routing object of each row of a spec, as one string per row: the
# identity of the object, not of the fields anything downstream remembers to
# read.
route_options_keys <- function(spec) {
  objects <- spec_column(spec, "route_options", list(NULL))
  vapply(objects, rlang::hash, character(1))
}

# The ornaments of each row of a spec, as one string per row, the same way.
route_ornaments_keys <- function(spec) {
  objects <- spec_column(spec, "route_ornaments", list(NULL))
  vapply(objects, rlang::hash, character(1))
}

# A column of a discovered spec, or the default repeated to its height when
# the spec does not carry that column.
spec_column <- function(spec, name, default) {
  if (name %in% names(spec)) {
    return(spec[[name]])
  }
  rep(default, nrow(spec))
}

# One spec row per edge a routed layer draws in a panel. The spec is built
# from the layer's data before it is split into panels, so a chord several
# panels share is matched by each of those panels once for every panel that
# draws it. A routed layer draws at most one directed edge between an ordered
# pair of nodes, so rows alike in every field are copies of one edge rather
# than parallel edges, and the router spreads a bundle of copies apart if it
# is handed them.
dedupe_routed_geometry <- function(geometry) {
  if (nrow(geometry) == 0) {
    return(geometry)
  }
  fields <- c(
    "from",
    "to",
    "route_style",
    "route_layer_axis",
    "route_cap",
    "route_follow_head",
    "route_follow_fins",
    "route_scene",
    "curvature"
  )
  key <- edge_key(geometry$x, geometry$y, geometry$xend, geometry$yend)
  for (field in fields) {
    key <- paste(key, spec_column(geometry, field, NA), sep = "\r")
  }
  # the whole options object identifies the routing, so it is hashed rather
  # than pasted: a field added to the constructor cannot fall out of the key
  key <- paste(
    key,
    route_options_keys(geometry),
    route_ornaments_keys(geometry),
    sep = "\r"
  )
  geometry[!duplicated(key), , drop = FALSE]
}

# The two chord endpoints of each routed edge, tagged with how the edge is
# routed. Where the edge goes is decided in millimetres at draw time, so the
# label stat carries the spec instead of a path.
routed_chord_points <- function(geometry, panel) {
  key <- edge_key(geometry$x, geometry$y, geometry$xend, geometry$yend)
  rows <- seq_len(nrow(geometry))
  points <- data.frame(
    edge_id = rep(paste(key, "routed", rows, sep = "\r"), each = 2),
    x = as.vector(rbind(geometry$x, geometry$xend)),
    y = as.vector(rbind(geometry$y, geometry$yend)),
    PANEL = panel,
    route_style = rep(
      spec_column(geometry, "route_style", NA_character_),
      each = 2
    ),
    route_layer_axis = rep(
      spec_column(geometry, "route_layer_axis", NA_character_),
      each = 2
    ),
    route_node_size = rep(
      spec_column(geometry, "route_node_size", NA_real_),
      each = 2
    ),
    route_cap = rep(spec_column(geometry, "route_cap", NA_real_), each = 2),
    route_follow_head = rep(
      spec_column(geometry, "route_follow_head", NA),
      each = 2
    ),
    route_follow_fins = rep(
      spec_column(geometry, "route_follow_fins", NA),
      each = 2
    ),
    route_layer = rep(
      spec_column(geometry, "route_layer", NA_integer_),
      each = 2
    ),
    route_scene = rep(
      spec_column(geometry, "route_scene", NA_integer_),
      each = 2
    ),
    route_fixed = FALSE,
    curvature = NA_real_,
    stringsAsFactors = FALSE
  )
  # a list column cannot be built by `data.frame()`, so the objects travel
  # into the frame after it is made
  points$route_options <- rep(
    spec_column(geometry, "route_options", list(NULL)),
    each = 2
  )
  points$route_ornaments <- rep(
    spec_column(geometry, "route_ornaments", list(NULL)),
    each = 2
  )
  points
}

# Positions along the arcs a routed layer draws for the edges whose curvature
# the user set, and along the chords of the edges pinned straight by an
# explicit zero. Neither is ever rerouted, so each is traced exactly as a
# curve layer's edges are; the rows carry the curvature they are drawn at so
# that the label grob can show the router where they go, which is what the
# drawn grob does.
routed_fixed_points <- function(
  geometry,
  panel,
  n_edge_points,
  include_endpoints
) {
  key <- edge_key(geometry$x, geometry$y, geometry$xend, geometry$yend)
  do.call(
    rbind,
    lapply(seq_len(nrow(geometry)), function(i) {
      curve <- sample_curved_edge(
        geometry$x[i],
        geometry$y[i],
        geometry$xend[i],
        geometry$yend[i],
        curvature = geometry$curvature[i],
        n = n_edge_points + 2
      )
      if (!include_endpoints) {
        curve <- curve[-c(1, nrow(curve)), , drop = FALSE]
      }
      points <- data.frame(
        edge_id = paste(key[[i]], "fixed", i, sep = "\r"),
        x = curve$x,
        y = curve$y,
        PANEL = panel,
        route_cap = spec_column(geometry, "route_cap", NA_real_)[[i]],
        route_follow_head = spec_column(geometry, "route_follow_head", NA)[[i]],
        route_follow_fins = spec_column(geometry, "route_follow_fins", NA)[[i]],
        route_layer = spec_column(geometry, "route_layer", NA_integer_)[[i]],
        route_scene = spec_column(geometry, "route_scene", NA_integer_)[[i]],
        route_fixed = TRUE,
        curvature = geometry$curvature[[i]],
        stringsAsFactors = FALSE
      )
      # the layer drawing the edge is one of its scene's layers, whose cap
      # and ornaments the scene is routed with
      points$route_ornaments <- rep(
        spec_column(geometry, "route_ornaments", list(NULL))[i],
        nrow(points)
      )
      points
    })
  )
}

# One data frame of traced points from the pieces each tracer returned. Only
# the routed pieces carry a routing spec, so the others are filled with NA
# and the columns line up.
bind_edge_points <- function(points) {
  tagged <- vapply(
    points,
    function(piece) any(route_spec_columns %in% names(piece)),
    logical(1)
  )
  if (!any(tagged)) {
    return(do.call(rbind, points))
  }

  points <- lapply(points, function(piece) {
    for (name in route_spec_columns) {
      if (!name %in% names(piece)) {
        piece[[name]] <- rep(route_spec_blanks[[name]], nrow(piece))
      }
    }
    piece[, c("edge_id", "x", "y", "PANEL", route_spec_columns), drop = FALSE]
  })
  do.call(rbind, points)
}

# A transforming position scale, `scale_x_log10()` say, moves the data before
# any stat sees it, so edge endpoints read from the plot data have to make the
# same trip before they can be matched against the rows this stat is given.
rescale_edge_geometry <- function(edge_geometry, layout) {
  if (is.null(edge_geometry) || is.null(layout)) {
    return(edge_geometry)
  }

  x_scale <- layout$panel_scales_x[[1]]
  y_scale <- layout$panel_scales_y[[1]]
  edge_geometry$x <- transform_positions(x_scale, edge_geometry$x)
  edge_geometry$y <- transform_positions(y_scale, edge_geometry$y)
  if ("xend" %in% names(edge_geometry)) {
    edge_geometry$xend <- transform_positions(x_scale, edge_geometry$xend)
  }
  if ("yend" %in% names(edge_geometry)) {
    edge_geometry$yend <- transform_positions(y_scale, edge_geometry$yend)
  }
  edge_geometry
}

transform_positions <- function(scale, values) {
  if (is.null(scale) || isTRUE(scale$is_discrete())) {
    return(values)
  }

  transformed <- tryCatch(scale$transform(values), error = function(e) NULL)
  if (!is.numeric(transformed) || length(transformed) != length(values)) {
    return(values)
  }
  transformed
}

# Invisible points filling the disc each node covers.
repel_node_points <- function(nodes, node_size, n_node_points) {
  if (n_node_points <= 0 || nrow(nodes) == 0) {
    return(NULL)
  }

  # The disc lives in data units, so its radius is scaled from the spread of
  # the nodes. A single node, or nodes stacked at one position, leaves nothing
  # to scale from.
  avg_range <- mean(c(diff(range(nodes$x)), diff(range(nodes$y))))
  if (!is.finite(avg_range) || avg_range == 0) {
    return(NULL)
  }

  disc_points <- generate_disc_points(
    node_size * avg_range / 400,
    n_node_points
  )

  do.call(
    rbind,
    lapply(seq_len(nrow(nodes)), function(i) {
      data.frame(
        x = nodes$x[i] + disc_points$dx,
        y = nodes$y[i] + disc_points$dy,
        PANEL = nodes$PANEL[i],
        stringsAsFactors = FALSE
      )
    })
  )
}

# Both label stats override `compute_layer()` whole, and the check ggplot2
# makes for a stat's required aesthetics lives in the method that is replaced.
# A layer missing one of them would otherwise reach the placement code with no
# column to read, and fail on a subscript or on a bare `label` that resolves
# to the base function, so ask for the whole set here, before any of it is
# used.
check_label_stat_aes <- function(data, required, subject) {
  missing_aes <- setdiff(required, names(data))
  if (length(missing_aes) == 0) {
    return(invisible(NULL))
  }

  abort(
    c(
      "{subject} need the DAG aesthetics on the plot.",
      "x" = "The layer does not set {.field {missing_aes}}.",
      "i" = "Build the plot with {.code ggplot(dag, aes_dag())}."
    ),
    error_class = "ggdag_missing_error",
    call = NULL
  )
}

# The `label` aesthetic as text. The label stats add rows of their own that
# carry character labels, so a mapped number, logical, date, or factor is
# turned into the text it is drawn as before those rows are combined with it.
# A missing value stays missing, so its node still draws no label.
label_as_text <- function(label) {
  if (is.character(label) || !is.atomic(label)) {
    return(label)
  }
  as.character(label)
}

StatNodesRepel <- ggplot2::ggproto(
  "StatNodesRepel",
  ggplot2::Stat,
  required_aes = c("x", "y", "label"),
  optional_aes = c("xend", "yend"),
  extra_params = c(
    "na.rm",
    "node_size",
    "n_edge_points",
    "n_node_points",
    "edge_geometry"
  ),
  compute_layer = function(self, data, params, layout) {
    check_label_stat_aes(data, self$required_aes, "The repel label geoms")
    data$label <- label_as_text(data$label)
    # Falls back to the point geom's default size when no node layer is present
    node_size <- params$node_size %||% 16
    n_edge_points <- params$n_edge_points %||% 50
    n_node_points <- params$n_node_points %||% 12
    has_edges <- all(c("xend", "yend") %in% names(data))

    # Every node in the layer is drawn, whether or not it carries a label, so
    # the repulsion geometry is taken from all of them before the rows ggrepel
    # will draw are filtered down to the labelled ones.
    all_nodes <- unique(data[, c("x", "y", "PANEL")])

    # Generate fake points along edges before removing xend/yend
    fake_points <- NULL
    if (has_edges) {
      edges <- unique(data[
        !is.na(data$xend),
        c("x", "y", "xend", "yend", "PANEL")
      ])
      edge_points <- repel_edge_points(
        edges,
        n_edge_points,
        params$edge_geometry,
        layout
      )
      if (!is.null(edge_points)) {
        edge_points$label <- ""
        edge_points[["point.size"]] <- 0
        fake_points <- edge_points[, c(
          "x",
          "y",
          "label",
          "point.size",
          "PANEL"
        )]
      }
    }

    if (has_edges) {
      data <- unique(dplyr::select(data, -"xend", -"yend"))
      if ("alpha" %in% names(data)) {
        # rows of one node can differ in an edge-level aesthetic and so survive
        # `unique()`; each would otherwise repel a label of its own
        data <- data |>
          dplyr::filter(!is.na(alpha), !is.na(label)) |>
          one_row_per_node()
      } else {
        data <- data |>
          dplyr::filter(!is.na(label)) |>
          group_by(PANEL) |>
          dplyr::distinct(x, y, label, .keep_all = TRUE) |>
          ungroup()
      }
    } else {
      data <- unique(data)
    }

    if (!"point.size" %in% names(data)) {
      data[["point.size"]] <- node_point_size(node_size)
    }

    # A node whose label is missing is still drawn, so it keeps a row carrying
    # its point size; only the visible label is absent.
    unlabelled <- all_nodes[
      !node_key(all_nodes$x, all_nodes$y, all_nodes$PANEL) %in%
        node_key(data$x, data$y, data$PANEL),
      ,
      drop = FALSE
    ]
    if (nrow(unlabelled) > 0) {
      fake_points <- rbind(
        fake_points,
        data.frame(
          x = unlabelled$x,
          y = unlabelled$y,
          label = "",
          point.size = node_point_size(node_size),
          PANEL = unlabelled$PANEL,
          stringsAsFactors = FALSE
        )
      )
    }

    node_skeleton <- repel_node_points(all_nodes, node_size, n_node_points)
    if (!is.null(node_skeleton)) {
      node_skeleton$label <- ""
      node_skeleton[["point.size"]] <- 0
      fake_points <- rbind(
        fake_points,
        node_skeleton[, c("x", "y", "label", "point.size", "PANEL")]
      )
    }

    if (!is.null(fake_points)) {
      data <- dplyr::bind_rows(data, fake_points)
    }

    data
  }
)

StatDebugRepelPoints <- ggplot2::ggproto(
  "StatDebugRepelPoints",
  ggplot2::Stat,
  optional_aes = c("xend", "yend"),
  extra_params = c(
    "na.rm",
    "node_size",
    "n_edge_points",
    "n_node_points",
    "edge_geometry"
  ),
  compute_layer = function(data, params, layout) {
    # Falls back to the point geom's default size when no node layer is present
    node_size <- params$node_size %||% 16
    n_edge_points <- params$n_edge_points %||% 50
    n_node_points <- params$n_node_points %||% 12
    has_edges <- all(c("xend", "yend") %in% names(data))

    fake_points <- NULL

    if (has_edges) {
      edges <- unique(data[
        !is.na(data$xend),
        c("x", "y", "xend", "yend", "PANEL")
      ])
      fake_points <- repel_edge_points(
        edges,
        n_edge_points,
        params$edge_geometry,
        layout
      )
      # The traced points carry the edge they sit on and the layer that draws
      # it, which the drawn overlay has no use for; the node points below
      # carry no such columns.
      if (!is.null(fake_points)) {
        fake_points <- fake_points[, c("x", "y", "PANEL"), drop = FALSE]
      }
    }

    nodes <- unique(data[, c("x", "y", "PANEL")])
    fake_points <- rbind(
      fake_points,
      repel_node_points(nodes, node_size, n_node_points)
    )

    if (is.null(fake_points) || nrow(fake_points) == 0) {
      return(data.frame(x = numeric(), y = numeric(), PANEL = integer()))
    }

    fake_points
  }
)

make_debug_repel_layer <- function(
  node_size = NULL,
  n_edge_points = NULL,
  n_node_points = NULL,
  edge_geometry = NULL
) {
  # inherit.aes = FALSE avoids inheriting color/fill mappings that don't exist
  # in the debug stat's output. Map x, y, xend, yend explicitly so edge fake
  # points can be computed. xend/yend always exist in DAG data.
  ggplot2::layer(
    data = NULL,
    mapping = ggplot2::aes(
      x = .data$x,
      y = .data$y,
      xend = .data$xend,
      yend = .data$yend
    ),
    stat = StatDebugRepelPoints,
    geom = ggplot2::GeomPoint,
    position = "identity",
    show.legend = FALSE,
    inherit.aes = FALSE,
    params = list(
      colour = "purple",
      size = 3,
      na.rm = TRUE,
      node_size = node_size,
      n_edge_points = n_edge_points,
      n_node_points = n_node_points,
      edge_geometry = edge_geometry
    )
  )
}

# Tags a label geom constructor so `geom_dag()` threads the node geometry
# parameters (`node_size`, `n_edge_points`, `n_node_points`, `box.padding`,
# and `max.overlaps`) to it. `extra` names further parameters the constructor
# takes beyond those: "edge_cap" for the automatic label geoms.
#
# `box_padding` is what the geom multiplies the threaded box padding by. The
# padding `geom_dag()` threads is scaled by the size the plot is drawn at, so
# it is written over whatever default the constructor has: a geom whose whole
# restyling is a wider padding would be threaded back into the plain one. Such
# a geom declares its padding here, as a multiple of the plain padding rather
# than a value of its own, and keeps both its spacing and the scaling.
dag_node_aware <- function(f, extra = character(), box_padding = 1) {
  attr(f, "dag_node_aware") <- TRUE
  attr(f, "dag_node_aware_extra") <- extra
  attr(f, "dag_node_aware_box_padding") <- box_padding
  f
}

dag_layer <- function(
  layer,
  discover = character(),
  default_label = FALSE,
  debug = FALSE
) {
  structure(
    list(
      layer = layer,
      discover = discover,
      default_label = default_label,
      debug = debug
    ),
    class = "dag_layer"
  )
}

#' @export
`$.dag_layer` <- function(x, name) {
  if (name %in% c("layer", "discover", "default_label", "debug")) {
    .subset2(x, name)
  } else {
    .subset2(x, "layer")[[name]]
  }
}

# A ggproto layer is an environment, so filling in what a layer can only learn
# from the plot it joins would otherwise write into the object the caller
# holds. A layer stored in a variable and added to a second plot would carry
# the first plot's node size, edge geometry, and label mapping with it.
clone_layer <- function(layer) {
  cloned <- list2env(
    as.list(layer, all.names = TRUE),
    parent = parent.env(layer)
  )
  class(cloned) <- class(layer)
  cloned
}

# A layer sees only the layers added before it, so anything it takes from the
# rest of the plot depends on the order the plot was assembled in. The plot is
# whole by the time it is built, so the same question asked again there has an
# order-independent answer, and `setup_layer()` is the first step of the build
# that is handed the plot.
plot_aware_layer <- function(layer, resolve) {
  ggplot2::ggproto(
    "DagPlotAwareLayer",
    layer,
    setup_layer = function(self, data, plot) {
      data <- ggplot2::ggproto_parent(layer, self)$setup_layer(data, plot)
      resolve(self, plot)
      data
    }
  )
}

# Whether a label layer maps its labels to a `label` column the data does not
# hold. `geom_dag(use_labels = TRUE)` maps `label` whether or not the DAG
# carries labels, and a DAG without them has no `label` column at all, so a
# layer whose job is to place a DAG's labels treats that one mapping as
# "nothing to place" rather than an error. Any other mapping is the user's
# own, and is left to ggplot2 to evaluate, which is what names a column that
# does not exist. The label fallback chain cannot stand in for this: it fires
# only when nothing maps `label`, and `geom_dag()` writes the mapping itself.
auto_label_column_missing <- function(layer, plot) {
  if (!inherits(layer$stat, c("StatNodesLabelAuto", "StatNodesRepel"))) {
    return(FALSE)
  }

  label_quo <- layer$mapping$label
  if (is.null(label_quo)) {
    return(FALSE)
  }

  # `geom_dag()` writes the generated mapping as the bare symbol. The two
  # pronoun forms name the same column and are accepted with it, so a mapping
  # written by hand in either of them is treated the same way.
  label_expr <- rlang::get_expr(label_quo)
  generated <- identical(label_expr, quote(label)) ||
    identical(label_expr, quote(.data$label)) ||
    identical(label_expr, quote(.data[["label"]]))
  if (!generated) {
    return(FALSE)
  }

  layer_data <- layer_source_data(layer, plot)
  if (is.null(layer_data)) {
    return(FALSE)
  }

  !"label" %in% names(layer_data)
}

# The data a layer's aesthetics are evaluated against: the layer's own where
# it names data, and the plot's otherwise. A layer that names its own data is
# asking for the columns of that data, so a question about a column is put to
# it rather than to the plot. `NULL` where the answer cannot be settled before
# the plot is built, which is the layer's data function failing on the plot's
# data or either of them being something other than a data frame.
layer_source_data <- function(layer, plot) {
  layer_data <- layer$data
  if (is.null(layer_data) || inherits(layer_data, "waiver")) {
    layer_data <- plot$data
  } else if (is.function(layer_data)) {
    plot_data <- plot$data
    if (inherits(plot_data, "tidy_dagitty")) {
      plot_data <- pull_dag_data(plot_data)
    }
    data_fn <- layer_data
    layer_data <- tryCatch(data_fn(plot_data), error = function(e) NULL)
  }
  if (inherits(layer_data, "tidy_dagitty")) {
    layer_data <- pull_dag_data(layer_data)
  }
  if (!is.data.frame(layer_data)) {
    return(NULL)
  }

  layer_data
}

#' @exportS3Method ggplot2::ggplot_add
ggplot_add.dag_layer <- function(object, plot, ...) {
  layer <- clone_layer(.subset2(object, "layer"))
  if (auto_label_column_missing(layer, plot)) {
    return(plot)
  }
  discover <- .subset2(object, "discover")
  discover_at_build <- character()

  if ("node_size" %in% discover) {
    if (is.null(layer$stat_params$node_size)) {
      discover_at_build <- c(discover_at_build, "node_size")
      discovered <- discover_node_size(plot)
      if (!is.null(discovered)) {
        layer$stat_params$node_size <- discovered
      }
    }
  }

  # the automatic labels trace each panel from the edges drawn in it
  by_panel <- inherits(layer$stat, "StatNodesLabelAuto")
  if ("edge_geometry" %in% discover) {
    if (is.null(layer$stat_params$edge_geometry)) {
      discover_at_build <- c(discover_at_build, "edge_geometry")
      layer$stat_params$edge_geometry <- discover_edge_geometry(
        plot,
        by_panel = by_panel
      )
    }
  }

  if (isTRUE(.subset2(object, "default_label"))) {
    layer <- add_default_label_mapping(layer, plot)
  }

  if (inherits(layer$stat, "StatNodesLabelAuto")) {
    layer <- node_aware_label_layer(layer)
  }

  if (length(discover_at_build) > 0) {
    layer <- plot_aware_layer(layer, function(self, plot) {
      if ("node_size" %in% discover_at_build) {
        self$stat_params$node_size <- discover_node_size(plot)
      }
      if ("edge_geometry" %in% discover_at_build) {
        self$stat_params$edge_geometry <- discover_edge_geometry(
          plot,
          by_panel = by_panel
        )
        warn_untraced_edges(self, plot)
      }
    })
  }

  plot <- ggplot2::ggplot_add(layer, plot, ...)

  if (
    isTRUE(.subset2(object, "debug")) &&
      isTRUE(ggdag_option("debug_repel_points", FALSE))
  ) {
    debug_layer <- make_debug_repel_layer(
      node_size = layer$stat_params$node_size,
      n_edge_points = layer$stat_params$n_edge_points,
      n_node_points = layer$stat_params$n_node_points,
      edge_geometry = layer$stat_params$edge_geometry
    )
    plot <- ggplot2::ggplot_add(debug_layer, plot, ...)
  }

  plot
}

# A default is drawn only when nothing else maps `label`. A plot-level mapping
# is inherited like any other aesthetic, so the default cannot be injected in
# the constructor, where the plot is not yet visible.
add_default_label_mapping <- function(layer, plot) {
  if (!is.null(layer$mapping$label)) {
    return(layer)
  }

  inherits_plot_aes <- !identical(layer$inherit.aes, FALSE)
  if (inherits_plot_aes && !is.null(plot$mapping$label)) {
    return(layer)
  }

  if (is.null(layer$mapping)) {
    layer$mapping <- ggplot2::aes()
  }
  layer$mapping$label <- if (prefers_label_column(layer, plot)) {
    ggplot2::aes(label = .data$label)$label
  } else {
    ggplot2::aes(label = .data$name)$label
  }

  layer
}

# Whether a layer with no `label` mapping of its own falls back to the `label`
# column rather than to the node names. The geoms whose job is to place a
# DAG's labels, automatic and repelled, draw the labels the DAG carries;
# `geom_dag_text()` and `geom_dag_label()` name their nodes and always draw
# the name. A DAG with no labels leaves the label geoms the names to draw, and
# so does a `label` column holding nothing but blanks and missing values,
# which is a DAG whose labels say nothing.
prefers_label_column <- function(layer, plot) {
  if (!inherits(layer$stat, c("StatNodesLabelAuto", "StatNodesRepel"))) {
    return(FALSE)
  }

  data <- layer_source_data(layer, plot)
  if (is.null(data) || !"label" %in% names(data)) {
    return(FALSE)
  }

  !all(is_blank_label(as.character(data[["label"]])))
}

# Whether each label says nothing: missing, empty, or white space alone,
# counting the horizontal and vertical white space `trimws()` leaves alone
# by default, such as a non-breaking space.
is_blank_label <- function(label) {
  is.na(label) | !nzchar(trimws(label, whitespace = "[\\h\\v]"))
}

# The geometry the plot's DAG edge layers draw each edge with. Repulsion
# obstacles follow those curves, so a label cannot be placed on top of a drawn
# edge, and edges no bent layer claims stay straight. With `by_panel`, each
# row also carries the values of the columns the plot's facets are computed
# from that its layer's data hold (`with_facet_columns()`), and the rows are
# left as each layer draws them, so that the automatic label stat can place
# every row in the panels its layer draws it in (`panel_edge_geometry()`) and
# trace each panel from the rows drawn there.
discover_edge_geometry <- function(plot, by_panel = FALSE) {
  plot_data <- plot$data
  if (inherits(plot_data, "tidy_dagitty")) {
    plot_data <- pull_dag_data(plot_data)
  }
  if (!is.data.frame(plot_data)) {
    return(NULL)
  }

  specs <- list()
  scenes <- routed_layer_scenes(plot$layers)
  facets <- if (by_panel) facet_columns(plot$facet) else character()
  for (i in seq_along(plot$layers)) {
    existing <- plot$layers[[i]]
    spec <- edge_layer_geometry(existing, plot_data, facets) %||%
      arrow_layer_geometry(existing, plot_data, plot$mapping, facets) %||%
      routed_layer_geometry(
        existing,
        plot_data,
        plot$mapping,
        plot,
        facets
      ) %||%
      straight_layer_geometry(existing, plot_data, facets)
    if (!is.null(spec)) {
      # every edge names the layer that draws it; the routed grobs route the
      # edges of one scene together, so a routed edge names its scene too
      spec$route_layer <- i
      if ("route_style" %in% names(spec)) {
        spec$route_scene <- scenes[[i]]
      }
      specs[[length(specs) + 1]] <- spec
    }
  }

  if (length(specs) == 0) {
    return(NULL)
  }

  # Every type is one wide row per edge; the routing columns the other
  # builders do not fill are NA.
  geometry <- dplyr::bind_rows(specs)

  # an edge drawn straight is traced as its chord without a row of its own,
  # so a straight row is kept only where a bent edge runs between the same
  # two nodes, and a plot whose every edge is straight has no geometry
  keys <- edge_key(geometry$x, geometry$y, geometry$xend, geometry$yend)
  straight <- geometry$type == "straight"
  geometry <- geometry[!straight | keys %in% keys[!straight], , drop = FALSE]
  if (nrow(geometry) == 0) {
    return(NULL)
  }
  if (by_panel) {
    return(geometry)
  }
  dedupe_edge_geometry(geometry)
}

# The columns of a plot's data that `facet` computes its panels from, the
# variables its facet expressions name.
facet_columns <- function(facet) {
  params <- facet$params
  facets <- c(params$facets, params$rows, params$cols)
  unique(unlist(lapply(facets, function(one) {
    all.vars(rlang::quo_get_expr(one))
  })))
}

# `geometry` with the values of the facet columns `columns` of the rows
# `layer_data` it was built from, row for row, for the columns those data
# hold. A facet column can share its name with a column of the geometry, a
# facet on `type` say, so the values are carried under names of their own
# (`facet_value_column()`), and the names of the columns the data hold are
# carried in `.ggdag_facet_columns`, since the rows of a layer whose data lack
# a facet column are drawn in every panel, which is not where rows holding a
# missing value are drawn.
with_facet_columns <- function(geometry, layer_data, columns) {
  if (length(columns) == 0) {
    return(geometry)
  }
  held <- intersect(columns, names(layer_data))
  for (column in held) {
    geometry[[facet_value_column(column)]] <- layer_data[[column]]
  }
  geometry$.ggdag_facet_columns <- rep(list(held), nrow(geometry))
  geometry
}

# The name the values of the facet column `column` are carried under in a
# discovered geometry.
facet_value_column <- function(column) {
  paste0(".ggdag_facet_value:", column)
}

# `geometry`, discovered by panel, placed in the panels of `layout` its rows
# are drawn in, as ggplot2 places a layer's rows: the rows of each layer are
# placed on their own, from the facet columns that layer's data hold, so that
# a row whose layer's data lack a facet column is repeated in every panel,
# and each row carries its `PANEL`.
panel_edge_geometry <- function(geometry, layout) {
  if (is.null(geometry) || is.null(layout) || nrow(geometry) == 0) {
    return(geometry)
  }

  carried <- c(
    grep(facet_value_column(""), names(geometry), fixed = TRUE, value = TRUE),
    ".ggdag_facet_columns"
  )
  held <- spec_column(geometry, ".ggdag_facet_columns", list(character()))
  layers <- spec_column(geometry, "route_layer", NA_integer_)
  placed <- lapply(
    split(seq_len(nrow(geometry)), match(layers, unique(layers))),
    function(rows) {
      facets <- data.frame(.ggdag_row = rows)
      for (column in held[[rows[[1]]]]) {
        facets[[column]] <- geometry[[facet_value_column(column)]][rows]
      }
      facets <- layout$facet$map_data(
        facets,
        layout$layout,
        layout$facet_params
      )
      piece <- geometry[
        facets$.ggdag_row,
        setdiff(names(geometry), carried),
        drop = FALSE
      ]
      piece$PANEL <- facets$PANEL
      piece
    }
  )
  geometry <- dplyr::bind_rows(placed)
  rownames(geometry) <- NULL
  geometry
}

# The geoms that draw a DAG's edges: the ggraph edge path, which every layer
# named after a ggraph edge geom draws with, and the three ggarrow edge
# geoms. A layer drawn with one of these draws edges, whatever data it draws
# them from.
dag_edge_geoms <- c(
  "GeomEdgePath",
  "GeomDAGArrow",
  "GeomDAGArrowCurve",
  "GeomDAGRoutedArrow"
)

# Whether the plot draws any edges at all. `discover_edge_geometry()` says
# how the plot's edges are bent, and is `NULL` both for a plot that draws no
# edges and for one whose edges are straight, so it cannot tell those apart;
# this is the discovery result that can. An edge layer counts as drawing
# edges when its data hold a row with an endpoint, and also when those data
# cannot be settled before the plot is built, which is a layer whose edges
# are drawn but cannot be read.
plot_draws_edges <- function(plot) {
  plot_data <- plot$data
  if (inherits(plot_data, "tidy_dagitty")) {
    plot_data <- pull_dag_data(plot_data)
  }

  for (existing in plot$layers) {
    if (!inherits(existing$geom, dag_edge_geoms)) {
      next
    }
    layer_data <- resolve_layer_data(existing, plot_data)
    if (is.null(layer_data) || !all(is.na(layer_data$xend))) {
      return(TRUE)
    }
  }

  FALSE
}

# Whether the edges a label layer keeps its labels clear of reach it at all.
# The label stats read the edges out of their own data, one row per edge with
# both endpoints, so a layer whose data carry no endpoint traces nothing.
label_layer_sees_edges <- function(layer, plot) {
  layer_data <- layer_source_data(layer, plot)
  if (!is.data.frame(layer_data)) {
    return(FALSE)
  }
  if (!all(c("xend", "yend") %in% names(layer_data))) {
    return(FALSE)
  }

  !all(is.na(layer_data$xend))
}

# A label layer with no edges of its own on a plot that draws edges places
# every label with nothing to avoid, so a label is set down on top of a drawn
# edge with nothing said. The two cases this has to tell apart are a plot
# that draws no edges, where there is nothing to cover and nothing to report,
# and a plot whose edges are drawn from somewhere the label layer cannot
# read, which is this report. Made once for the layer rather than once for
# each of its labels.
warn_untraced_edges <- function(layer, plot) {
  if (label_layer_sees_edges(layer, plot) || !plot_draws_edges(plot)) {
    return(invisible(FALSE))
  }

  warn(
    c(
      "The labels have no drawn edges to keep clear of.",
      "x" = "This plot's edges are drawn from data the label layer does not see, so a label may be placed on top of one.",
      "i" = "Give the label layer the same data the edges are drawn from, or draw the edges from the plot's own rows."
    ),
    warning_class = "ggdag_untraced_edges_warning"
  )
  invisible(TRUE)
}

# One spec row per edge a layer draws. A spec is built from the layer's data
# before that data is split into panels, so data repeating an edge's
# coordinates across panels, as the equivalent-DAG scenes do, otherwise
# describes the same drawn curve once per panel it appears in and stacks
# obstacle points on top of each other. Rows are told apart by everything
# that decides where the edge goes, the kind of edge included: two edges
# drawn between the same pair of nodes are two rows, and a fan spreads them
# apart only because there are two of them. Routed rows carry routing fields
# of their own and are deduped with `dedupe_routed_geometry()` when they are
# traced, so they are left as they are here.
dedupe_edge_geometry <- function(geometry) {
  if (nrow(geometry) == 0) {
    return(geometry)
  }

  key <- edge_geometry_identity(geometry)
  is_routed <- !is.na(geometry$type) & geometry$type == "routed"
  geometry[is_routed | !duplicated(key), , drop = FALSE]
}

# One string per row of a discovered geometry naming the edge it draws and
# everything that decides where the edge goes, which `dedupe_edge_geometry()`
# tells rows apart by.
edge_geometry_identity <- function(geometry) {
  fields <- c(
    "type",
    "strength",
    "n",
    "fold",
    "flipped",
    "from",
    "to",
    "direction",
    "circular",
    "curvature"
  )
  key <- edge_key(geometry$x, geometry$y, geometry$xend, geometry$yend)
  for (field in fields) {
    key <- paste(key, spec_column(geometry, field, NA), sep = "\r")
  }
  key
}

# The layer whose traced points stand for each bent edge a layer draws in a
# panel. `geometry` is placed in panels, as `panel_edge_geometry()` places
# it, and on the position scales the label stat traces it on. Two layers can
# draw an edge along one path, and each panel traces that path once, from
# the first row that draws it (`dedupe_edge_geometry()`), whose layer the
# traced points name. One row for each bent row: the edge's key and panel,
# joined as the automatic label stat keys the caps of an edge, the layer
# that draws it (`layer`), and the layer its traced points name
# (`traced_layer`). `NULL` where nothing is bent.
traced_edge_layers <- function(geometry) {
  if (is.null(geometry) || !"PANEL" %in% names(geometry)) {
    return(NULL)
  }
  bent <- !is.na(geometry$type) & !geometry$type %in% c("routed", "straight")
  geometry <- geometry[bent, , drop = FALSE]
  if (nrow(geometry) == 0) {
    return(NULL)
  }

  panel <- as.character(geometry$PANEL)
  identity <- paste(edge_geometry_identity(geometry), panel, sep = "\r")
  layer <- spec_column(geometry, "route_layer", NA_integer_)
  data.frame(
    key = paste(
      edge_key(geometry$x, geometry$y, geometry$xend, geometry$yend),
      panel,
      sep = "\r"
    ),
    layer = layer,
    traced_layer = layer[match(identity, identity)]
  )
}

# The curvature a layer draws each row of its data at, or `NULL` when no
# aesthetic gives it one. A mapping on the layer wins; a layer inheriting the
# plot's aesthetics also sees a mapping set there, which is where
# `aes_dag(edge_curvature = ...)` puts it. The mapping is evaluated against
# the layer's data as ggplot2 evaluates it (`layer_mapped_values()`), a single
# value included, so a column of any name reaches the trace the way it
# reaches the drawn edge.
mapped_edge_curvature <- function(layer, layer_data, plot_mapping = NULL) {
  values <- layer_mapped_values(
    layer,
    "edge_curvature",
    layer_data,
    plot_mapping
  )
  if (!is.numeric(values)) {
    return(NULL)
  }

  values
}

# Which of ggdag's bent edge geometries a layer draws, if any. A straight link
# layer needs no tracing, so it is not one of them.
edge_geometry_type <- function(stat) {
  types <- c(
    arc = "StatEdgeArc",
    diagonal = "StatEdgeDiagonal",
    fan = "StatEdgeFan"
  )
  drawn <- names(types)[vapply(types, inherits, logical(1), x = stat)]
  if (length(drawn) == 0) {
    return(NULL)
  }
  drawn[[1]]
}

edge_layer_geometry <- function(layer, plot_data, facet_columns = character()) {
  type <- edge_geometry_type(layer$stat)
  if (is.null(type)) {
    return(NULL)
  }

  strength <- layer$stat_params$strength
  if (!is.numeric(strength) || length(strength) != 1 || strength == 0) {
    return(NULL)
  }

  layer_data <- resolve_layer_data(layer, plot_data)
  if (is.null(layer_data)) {
    return(NULL)
  }

  layer_data <- layer_data[!is.na(layer_data$xend), , drop = FALSE]
  if (nrow(layer_data) == 0) {
    return(NULL)
  }

  # A fan spreads the edges that share a pair of nodes, so it can only be
  # traced when the node names those edges run between are known.
  column <- function(name, default) {
    if (name %in% names(layer_data)) layer_data[[name]] else default
  }
  from <- as.character(column("name", NA_character_))
  to <- as.character(column("to", NA_character_))
  if (identical(type, "fan") && (anyNA(from) || anyNA(to))) {
    return(NULL)
  }

  circular <- column("circular", FALSE)
  circular[is.na(circular)] <- FALSE

  geometry <- data.frame(
    x = layer_data$x,
    y = layer_data$y,
    xend = layer_data$xend,
    yend = layer_data$yend,
    circular = circular,
    type = type,
    strength = strength,
    n = layer$stat_params$n %||% 100,
    fold = isTRUE(layer$stat_params$fold),
    flipped = isTRUE(layer$stat_params$flipped),
    from = from,
    to = to,
    direction = as.character(column("direction", NA_character_)),
    curvature = NA_real_,
    stringsAsFactors = FALSE
  )
  with_facet_columns(geometry, layer_data, facet_columns)
}

# Which edges a ggarrow curve layer draws, with the curvature each one is
# drawn at. A layer that maps the `edge_curvature` aesthetic gives each edge
# its own drawn curvature, so it classifies as type "curve" with the curvature
# as each row's `strength`, which is the arc the consumers that work in data
# space are given. A scalar-curvature layer without the mapping stays type
# "ggarrow_curve", traced only when arrows are asked for. Either way the row
# also carries the curvature in `curvature`, because `grid::curveGrob()` bends
# both on the device: that is the column the automatic label engine traces the
# drawn arc from at draw time. The straight ggarrow segment geom is a
# straight layer (`straight_layer_geometry()`).
arrow_layer_geometry <- function(
  layer,
  plot_data,
  plot_mapping = NULL,
  facet_columns = character()
) {
  if (!inherits(layer$geom, "GeomDAGArrowCurve")) {
    return(NULL)
  }

  layer_data <- resolve_layer_data(layer, plot_data)
  if (is.null(layer_data)) {
    return(NULL)
  }

  layer_data <- layer_data[!is.na(layer_data$xend), , drop = FALSE]
  if (nrow(layer_data) == 0) {
    return(NULL)
  }

  # A layer whose per-edge column holds nothing but NA draws every edge at its
  # scalar curvature, and one that carries a value anywhere draws the rest at
  # whatever its `unset` parameter says an unset edge means: a chord for a
  # directed layer, the layer's own curvature for a bidirected one. The geom
  # decides it the same way, so the trace follows the picture.
  fallback <- layer$geom_params$curvature %||% ggdag_option("curvature")
  unset <- if (identical(layer$geom_params$unset, "curvature")) {
    fallback
  } else {
    0
  }
  curvature <- rep(fallback, nrow(layer_data))
  mapped <- mapped_edge_curvature(layer, layer_data, plot_mapping)
  per_edge <- !is.null(mapped) && !all(is.na(mapped))
  if (per_edge) {
    curvature <- ifelse(is.na(mapped), unset, mapped)
  }

  column <- function(name, default) {
    if (name %in% names(layer_data)) layer_data[[name]] else default
  }
  geometry <- data.frame(
    x = layer_data$x,
    y = layer_data$y,
    xend = layer_data$xend,
    yend = layer_data$yend,
    circular = FALSE,
    type = if (per_edge) "curve" else "ggarrow_curve",
    strength = if (per_edge) curvature else NA_real_,
    n = 100,
    fold = FALSE,
    flipped = FALSE,
    from = as.character(column("name", NA_character_)),
    to = as.character(column("to", NA_character_)),
    direction = as.character(column("direction", NA_character_)),
    curvature = curvature,
    stringsAsFactors = FALSE
  )
  with_facet_columns(geometry, layer_data, facet_columns)
}

# Which edges a straight layer draws, if any: a ggraph link layer, a ggraph
# layer whose bent geometry is drawn at no strength, or the straight ggarrow
# segment layer. An edge drawn straight needs no tracing on its own, since
# an edge no bent layer claims is traced as its chord, but another layer can
# draw a bent edge between the same two nodes, as the arc beside a directed
# edge is, and the tracers are told the chord is drawn as well. The rows
# carry the layer's endpoints and direction as "straight" rows.
straight_layer_geometry <- function(
  layer,
  plot_data,
  facet_columns = character()
) {
  straight_ggraph <- inherits(layer$geom, "GeomEdgePath") &&
    (inherits(layer$stat, "StatEdgeLink") ||
      (!is.null(edge_geometry_type(layer$stat)) &&
        is.numeric(layer$stat_params$strength) &&
        length(layer$stat_params$strength) == 1 &&
        layer$stat_params$strength == 0))
  if (!straight_ggraph && !inherits(layer$geom, "GeomDAGArrow")) {
    return(NULL)
  }

  layer_data <- resolve_layer_data(layer, plot_data)
  if (is.null(layer_data)) {
    return(NULL)
  }
  layer_data <- layer_data[!is.na(layer_data$xend), , drop = FALSE]
  if (nrow(layer_data) == 0) {
    return(NULL)
  }

  column <- function(name, default) {
    if (name %in% names(layer_data)) layer_data[[name]] else default
  }
  geometry <- data.frame(
    x = layer_data$x,
    y = layer_data$y,
    xend = layer_data$xend,
    yend = layer_data$yend,
    circular = FALSE,
    type = "straight",
    strength = NA_real_,
    n = 100,
    fold = FALSE,
    flipped = FALSE,
    from = as.character(column("name", NA_character_)),
    to = as.character(column("to", NA_character_)),
    direction = as.character(column("direction", NA_character_)),
    curvature = NA_real_,
    stringsAsFactors = FALSE
  )
  with_facet_columns(geometry, layer_data, facet_columns)
}

# Which edges a routed arrows layer draws, if any. The layer is recognised by
# its geom, and its data are the plot rows with `.ggdag_draw` marking the ones
# it draws. Waypoints are not communicated: both the edge grob and the label
# grob call the same pure router on the same inputs at draw time, so the spec
# says how the edges are routed rather than where they go.
routed_layer_geometry <- function(
  layer,
  plot_data,
  plot_mapping = NULL,
  plot = NULL,
  facet_columns = character()
) {
  if (!inherits(layer$geom, "GeomDAGRoutedArrow")) {
    return(NULL)
  }

  layer_data <- resolve_layer_data(layer, plot_data)
  if (is.null(layer_data)) {
    return(NULL)
  }

  drawn <- if (".ggdag_draw" %in% names(layer_data)) {
    !is.na(layer_data$.ggdag_draw) & layer_data$.ggdag_draw
  } else {
    rep(TRUE, nrow(layer_data))
  }
  layer_data <- layer_data[drawn & !is.na(layer_data$xend), , drop = FALSE]
  if (nrow(layer_data) == 0) {
    return(NULL)
  }

  column <- function(name, default) {
    if (name %in% names(layer_data)) layer_data[[name]] else default
  }

  # The geom reads the curvature of an edge it must not reroute from the
  # resolved aesthetic, so the spec reads it from there and nowhere else. A
  # column no mapping names never reaches the geom, which routes that edge;
  # taking it from the data anyway would trace an arc nobody draws.
  curvature <- mapped_edge_curvature(layer, layer_data, plot_mapping) %||%
    rep(NA_real_, nrow(layer_data))

  geometry <- data.frame(
    x = layer_data$x,
    y = layer_data$y,
    xend = layer_data$xend,
    yend = layer_data$yend,
    circular = FALSE,
    type = "routed",
    strength = NA_real_,
    n = 100,
    fold = FALSE,
    flipped = FALSE,
    from = as.character(column("name", NA_character_)),
    to = as.character(column("to", NA_character_)),
    curvature = curvature,
    route_style = layer$geom_params$route %||% "spline",
    route_layer_axis = layer$geom_params$layer_axis %||% "auto",
    # the node size the routed grob routes with, which the layer settles from
    # the whole plot when it is built where it is not given one
    route_node_size = layer$geom_params$node_size %||%
      discover_node_size(plot) %||%
      ggdag_option("node_size"),
    # the cap each edge holds its scene's single cap to, as the routed grob
    # reads the edge when it is drawn, so that each panel's scene is routed
    # with the largest cap of the edges drawn there
    route_cap = routed_row_caps(layer, layer_data, plot),
    # the routed grob reads the same flag from the rows the layer wrote
    route_follow_head = routed_layer_follows_head(layer),
    route_follow_fins = routed_layer_follows_fins(layer),
    stringsAsFactors = FALSE
  )
  geometry$route_options <- rep(
    list(layer$geom_params$edge_route_options),
    nrow(geometry)
  )
  # the ornaments the layer draws, whose reach the label engine measures
  # when the plot is drawn, as the routed grob measures it, so that the two
  # route with the same floors
  geometry$route_ornaments <- rep(
    list(routed_layer_ornaments(layer)),
    nrow(geometry)
  )
  with_facet_columns(geometry, layer_data, facet_columns)
}

# The rows a layer draws, from its own data or the plot's. Every geometry
# builder shares it, and every one of them reads the coordinate columns of
# those rows rather than the layer's positional mappings: a layer that maps
# `aes(x = other)` is still traced at the data's `x`.
resolve_layer_data <- function(
  layer,
  plot_data,
  required = c("x", "y", "xend", "yend")
) {
  layer_data <- layer$data
  if (is.null(layer_data) || inherits(layer_data, "waiver")) {
    layer_data <- plot_data
  } else if (is.function(layer_data)) {
    layer_data <- tryCatch(layer_data(plot_data), error = function(e) NULL)
  }

  if (!is.data.frame(layer_data)) {
    return(NULL)
  }
  if (!all(required %in% names(layer_data))) {
    return(NULL)
  }

  layer_data
}

# The cap, in millimetres, of a circle node drawn at `node_size`: the edge
# stops the node gap beyond the node's radius.
node_size_to_cap <- function(node_size) {
  node_radius_mm(node_size) + node_edge_gap_mm
}

dag_edge_layer <- function(layer) {
  structure(
    list(layer = layer),
    class = "dag_edge_layer"
  )
}

#' @export
`$.dag_edge_layer` <- function(x, name) {
  if (name == "layer") {
    .subset2(x, "layer")
  } else {
    .subset2(x, "layer")[[name]]
  }
}

# The ends whose cap the user has not set, either as an aesthetic, on the
# layer or on the plot `plot_mapping` the layer inherits, or as a fixed
# value.
unset_edge_caps <- function(layer, plot_mapping = NULL) {
  ends <- c("start_cap", "end_cap")
  ends[vapply(
    ends,
    function(end) {
      is.null(layer_mapping(layer, end, plot_mapping)) &&
        is.null(layer$aes_params[[end]])
    },
    logical(1)
  )]
}

# An edge layer a user adds by hand stops each end whose cap the user left
# unset 2 mm beyond the node drawn there, as the plotters do. The nodes are
# read when the plot is built, so the node layers can come before or after the
# edges. An end with no node drawn at it keeps the edge geom's default cap of
# 8 mm, the cap of a circle node of the default size. A layer whose caps the
# user set at both ends is wrapped all the same, so that the automatic label
# geoms read the caps it draws with.
#' @exportS3Method ggplot2::ggplot_add
ggplot_add.dag_edge_layer <- function(object, plot, ...) {
  layer <- clone_layer(.subset2(object, "layer"))

  if (!isTRUE(layer$node_aware_caps)) {
    layer <- node_aware_cap_layer(
      layer,
      gap = node_edge_gap_mm,
      fallback_extent = node_radius_mm(GeomDagPoint$default_aes$size),
      ends = unset_edge_caps(layer, plot$mapping)
    )
  }

  ggplot2::ggplot_add(layer, plot, ...)
}

discover_node_size <- function(plot) {
  for (existing in plot$layers) {
    if (
      inherits(existing$geom, "GeomDagNode") ||
        inherits(existing$geom, "GeomDagPoint")
    ) {
      size <- existing$aes_params$size
      if (!is.null(size)) {
        return(size)
      }
      return(existing$geom$default_aes$size %||% 16)
    }
  }
  NULL
}

GeomDagPoint <- ggplot2::ggproto(
  "GeomDagPoint",
  ggplot2::GeomPoint,
  default_aes = ggplot2::aes(
    shape = 19,
    colour = "black",
    size = 16,
    fill = NA,
    alpha = NA,
    stroke = 0.5
  ),
  draw_key = draw_key_dag_point
)

GeomDagNode <- ggplot2::ggproto(
  "GeomDagNode",
  ggplot2::Geom,
  required_aes = c("x", "y"),
  non_missing_aes = c("size", "shape", "colour", "internal_colour"),
  default_aes = ggplot2::aes(
    shape = 19,
    colour = "black",
    size = 16,
    fill = NA,
    alpha = NA,
    stroke = 0.5,
    internal_colour = "white"
  ),
  draw_panel = function(data, panel_params, coord, na.rm = FALSE) {
    coords <- coord$transform(data, panel_params)
    # a shape given by name, as ggplot2's point geom takes it
    coords$shape <- key_point_shape(coords$shape)
    grid::gList(
      ggname(
        "geom_dag_node",
        grid::pointsGrob(
          coords$x,
          coords$y,
          pch = coords$shape,
          gp = grid::gpar(
            col = alpha(coords$colour, coords$alpha),
            fill = alpha(coords$fill, coords$alpha),
            fontsize = coords$size * .pt + coords$stroke * .stroke / 2,
            lwd = coords$stroke * .stroke / 2
          )
        )
      ),
      ggname(
        "geom_dag_node",
        grid::pointsGrob(
          coords$x,
          coords$y,
          pch = coords$shape,
          gp = grid::gpar(
            col = alpha(coords$internal_colour, coords$alpha),
            fill = alpha(coords$fill, coords$alpha),
            fontsize = (coords$size - 1) * .pt + coords$stroke * .stroke / 2,
            lwd = coords$stroke * .stroke / 2
          )
        )
      ),
      ggname(
        "geom_dag_node",
        grid::pointsGrob(
          coords$x,
          coords$y,
          pch = coords$shape,
          gp = grid::gpar(
            col = alpha(coords$colour, coords$alpha),
            fill = alpha(coords$fill, coords$alpha),
            fontsize = (coords$size - 2) * .pt + coords$stroke * .stroke / 2,
            lwd = coords$stroke * .stroke / 2
          )
        )
      )
    )
  },
  draw_key = draw_key_dag_point
)

GeomDagText <- ggplot2::ggproto(
  "GeomDagText",
  ggplot2::GeomText,
  default_aes = ggplot2::aes(
    colour = "white",
    size = 4,
    angle = 0,
    hjust = 0.5,
    vjust = 0.5,
    alpha = NA,
    family = "",
    fontface = "bold",
    lineheight = 1.2
  )
)

StatEdgeLink <- ggplot2::ggproto(
  "StatEdgeLink",
  ggraph::StatEdgeLink,
  setup_data = function(data, params) {
    data <- data[!is.na(data$xend), ]

    # A DAG with no edges keeps its aesthetic columns and draws nothing;
    # returning NULL here would leave `check_required_aesthetics()` reporting
    # every aesthetic as missing.
    if (nrow(data) == 0) {
      return(data)
    }

    data <- ggraph::StatEdgeLink$setup_data(data, params)
    convert_group_to_integer(data)
  },
  compute_panel = function(data, scales, ...) {
    # Call parent method
    data <- ggraph::StatEdgeLink$compute_panel(data, scales, ...)
    # Convert groups to integer after computation
    convert_group_to_integer(data)
  }
)

StatEdgeArc <- ggplot2::ggproto(
  "StatEdgeArc",
  ggraph::StatEdgeArc,
  setup_data = function(data, params) {
    data <- data[!is.na(data$xend), ]
    data <- handle_missing_circular_column(data)

    if (nrow(data) == 0) {
      return(data)
    }

    data <- ggraph::StatEdgeArc$setup_data(data, params)
    convert_group_to_integer(data)
  },
  compute_panel = function(data, scales, ...) {
    data <- ggraph::StatEdgeArc$compute_panel(data, scales, ...)
    convert_group_to_integer(data)
  },
  default_aes = ggplot2::aes(filter = TRUE)
)

StatEdgeDiagonal <- ggplot2::ggproto(
  "StatEdgeDiagonal",
  ggraph::StatEdgeDiagonal,
  setup_data = function(data, params) {
    data <- data[!is.na(data$xend), ]
    data <- handle_missing_circular_column(data)

    if (nrow(data) == 0) {
      return(data)
    }

    data <- ggraph::StatEdgeDiagonal$setup_data(data, params)
    convert_group_to_integer(data)
  },
  compute_panel = function(data, scales, ...) {
    data <- ggraph::StatEdgeDiagonal$compute_panel(data, scales, ...)
    convert_group_to_integer(data)
  },
  default_aes = ggplot2::aes(filter = TRUE)
)

StatEdgeFan <- ggplot2::ggproto(
  "StatEdgeFan",
  ggraph::StatEdgeFan,
  setup_data = function(data, params) {
    data <- data[!is.na(data$xend), ]

    if (nrow(data) == 0) {
      return(data)
    }

    # `ggraph::StatEdgeFan` identifies parallel edges by the pair of node ids
    # in `from` and `to`, so both columns have to be numbered from one shared
    # set of node names. Numbering each column on its own gives the same node
    # a different id in each, which lets unrelated edges collide into a fan.
    node_names <- sort(unique(c(data$from, data$to)))
    data$from <- match(data$from, node_names)
    data$to <- match(data$to, node_names)

    data <- ggraph::StatEdgeFan$setup_data(data, params)
    convert_group_to_integer(data)
  },
  compute_panel = function(data, scales, ...) {
    data <- ggraph::StatEdgeFan$compute_panel(data, scales, ...)
    convert_group_to_integer(data)
  },
  default_aes = ggplot2::aes(filter = TRUE)
)


GeomDAGEdgePath <- ggplot2::ggproto(
  "GeomDAGEdgePath",
  ggraph::GeomEdgePath,
  setup_data = function(data, params) {
    ggraph::GeomEdgePath$setup_data(data, params)
  },
  handle_na = function(data, params) {
    if (
      all(
        c("x", "y", "edge_width", "edge_colour", "edge_linetype") %in%
          names(data)
      )
    ) {
      data <- ggraph::GeomEdgePath$handle_na(data, params)
    } else {
      # data <- NULL
      data$edge_colour <- "black"
      data$edge_width <- 0.6
      data$edge_linetype <- "solid"
      data <- ggraph::GeomEdgePath$handle_na(data, params)
    }
    data
  },
  optional_aes = c("colour", "color"),
  non_missing_aes = c("direction", "direction_type"),
  default_aes = ggplot2::aes(
    linewidth = NA,
    edge_colour = "black",
    edge_width = 0.6,
    edge_linetype = "solid",
    edge_alpha = NA,
    start_cap = ggraph::circle(8, "mm"),
    end_cap = ggraph::circle(8, "mm"),
    label = NA,
    label_pos = 0.5,
    label_size = 3.88,
    angle = 0,
    hjust = 0.5,
    vjust = 0.5,
    family = "",
    fontface = 1,
    lineheight = 1.2,
    direction = "->",
    direction_type = "->"
  ),
  draw_key = draw_key_dag_edge
)


silence_scales <- function(plot) {
  old_scales <- plot$scales
  plot$scales <- ggproto(
    "ScalesListQuiet",
    old_scales,
    add = silent_add
  )
  plot
}

silent_add <- function(self, scale) {
  if (is.null(scale)) {
    return()
  }

  prev_aes <- self$find(scale$aesthetics)
  if (any(prev_aes)) {
    # Get only the first aesthetic name in the returned vector -- it can
    # sometimes be c("x", "xmin", "xmax", ....)
    scalename <- self$scales[prev_aes][[1]]$aesthetics[1]
  }

  # Remove old scale for this aesthetic (if it exists)
  self$scales <- c(self$scales[!prev_aes], list(scale))
}
