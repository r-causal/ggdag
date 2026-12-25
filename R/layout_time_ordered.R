# Overlap-free time-ordered layout engine
# See scratch/time_order.md for full algorithm spec

# Stage 0: Geometric primitives ------------------------------------------------

#' Compute vertical distance from a point to a line segment
#'
#' Returns the Y-component of the distance from point (wx, wy) to the line
#' segment (ax, ay)-(bx, by). Used for detecting node-edge overlaps where
#' X positions are fixed by layer assignment.
#'
#' @param wx,wy Coordinates of the point (intermediate node)
#' @param ax,ay Coordinates of the segment start (edge source)
#' @param bx,by Coordinates of the segment end (edge target)
#' @return A list with `dist` (vertical distance), `t` (parameter along
#'   segment, 0=start, 1=end), and `proj_y` (Y coordinate of projection).
#'   Returns `list(dist = Inf)` for degenerate edges or points outside the
#'   segment.
#' @noRd
y_dist_to_edge <- function(wx, wy, ax, ay, bx, by) {
  dx <- bx - ax
  dy <- by - ay
  len2 <- dx * dx + dy * dy

  if (len2 < 1e-10) {
    return(list(dist = Inf))
  }

  t <- ((wx - ax) * dx + (wy - ay) * dy) / len2

  if (t < 0.005 || t > 0.995) {
    return(list(dist = Inf))
  }

  proj_y <- ay + t * dy
  dist <- abs(wy - proj_y)
  list(dist = dist, t = t, proj_y = proj_y)
}

#' Enforce minimum vertical spacing between same-layer nodes
#'
#' Sorts nodes within each layer by Y position and pushes consecutive pairs
#' apart if they are closer than `min_spacing`.
#'
#' @param positions Named numeric vector of Y positions (names = node names)
#' @param layers Named integer vector of layer assignments (names = node names)
#' @param min_spacing Minimum Y gap between consecutive same-layer nodes
#' @return Updated named numeric vector of Y positions
#' @noRd
enforce_spacing <- function(positions, layers, min_spacing) {
  # The layers are grouped once, as indices into the bare positions, because
  # a lookup by name scans the names on every access
  node_index <- match(names(layers), names(positions))
  groups <- split(node_index, factor(layers, levels = unique(layers)))
  groups <- groups[lengths(groups) >= 2]
  if (length(groups) == 0) {
    return(positions)
  }
  y <- unname(positions)

  for (nodes_in_layer in groups) {
    sorted_nodes <- nodes_in_layer[order(y[nodes_in_layer])]

    for (i in seq(2, length(sorted_nodes))) {
      gap <- y[[sorted_nodes[i]]] - y[[sorted_nodes[i - 1]]]
      if (gap < min_spacing) {
        y[[sorted_nodes[i]]] <- y[[sorted_nodes[i - 1]]] + min_spacing
      }
    }
  }

  positions[] <- y
  positions
}

# Stage 1: Longest-path layer assignment ---------------------------------------

#' Find all descendants of a node in a directed graph
#'
#' BFS from `node` following directed edges to find all reachable nodes.
#'
#' @param node Character scalar: the starting node.
#' @param directed_edges Data frame with `name` and `to` columns (directed edges
#'   only, no NAs in `to`).
#' @return Character vector of descendant node names (not including `node`).
#' @noRd
find_descendants <- function(node, directed_edges) {
  adj <- list()
  for (i in seq_len(nrow(directed_edges))) {
    src <- directed_edges$name[i]
    tgt <- directed_edges$to[i]
    adj[[src]] <- c(adj[[src]], tgt)
  }

  visited <- character(0)
  queue <- adj[[node]] %||% character(0)
  while (length(queue) > 0) {
    current <- queue[1]
    queue <- queue[-1]
    if (current %in% visited) {
      next
    }
    visited <- c(visited, current)
    queue <- c(queue, adj[[current]] %||% character(0))
  }
  visited
}

#' Which rows of an edge data frame are bidirected edges
#'
#' @param edges_df A data frame with columns `name` and `to`, optionally
#'   `direction`.
#' @return A logical vector, one entry per row.
#' @noRd
bidirected_rows <- function(edges_df) {
  if (!"direction" %in% names(edges_df)) {
    return(rep(FALSE, nrow(edges_df)))
  }
  !is.na(edges_df$to) &
    !is.na(edges_df$direction) &
    edges_df$direction == "<->"
}

#' Split an edge data frame into directed and bidirected edges
#'
#' A bidirected edge constrains its two nodes to share a layer; only directed
#' edges order one node before another.
#'
#' @param edges_df A data frame with columns `name` and `to`, optionally
#'   `direction`.
#' @return A list with `directed` and `bidirected` data frames.
#' @noRd
split_edge_types <- function(edges_df) {
  is_bidirected <- bidirected_rows(edges_df)

  list(
    directed = edges_df[!is.na(edges_df$to) & !is_bidirected, , drop = FALSE],
    bidirected = edges_df[is_bidirected, , drop = FALSE]
  )
}

#' Group nodes joined by bidirected edges
#'
#' Union-find over the bidirected edges, so a chain such as `a <-> b <-> c`
#' becomes one group.
#'
#' @param bidirected Data frame of bidirected edges with `name` and `to`.
#' @return A list of character vectors, one per group.
#' @noRd
bidirected_groups <- function(bidirected) {
  groups <- list()
  for (i in seq_len(nrow(bidirected))) {
    u <- bidirected$name[i]
    v <- bidirected$to[i]
    u_grp <- which(vapply(groups, function(g) u %in% g, logical(1)))
    v_grp <- which(vapply(groups, function(g) v %in% g, logical(1)))

    if (length(u_grp) == 0 && length(v_grp) == 0) {
      groups <- c(groups, list(c(u, v)))
    } else if (length(u_grp) > 0 && length(v_grp) == 0) {
      groups[[u_grp[1]]] <- c(groups[[u_grp[1]]], v)
    } else if (length(u_grp) == 0 && length(v_grp) > 0) {
      groups[[v_grp[1]]] <- c(groups[[v_grp[1]]], u)
    } else if (u_grp[1] != v_grp[1]) {
      groups[[u_grp[1]]] <- c(groups[[u_grp[1]]], groups[[v_grp[1]]])
      groups <- groups[-v_grp[1]]
    }
  }

  lapply(groups, unique)
}

#' Map each node to the representative of its bidirected group
#'
#' Nodes outside any group represent themselves, so the result condenses the
#' graph: one entry per supernode.
#'
#' @param all_nodes Character vector of every node in the graph.
#' @param groups List of bidirected groups.
#' @return A named character vector mapping node name to representative.
#' @noRd
group_representatives <- function(all_nodes, groups) {
  reps <- stats::setNames(all_nodes, all_nodes)
  for (grp in groups) {
    members <- grp[grp %in% all_nodes]
    if (length(members) < 2) {
      next
    }
    reps[members] <- members[[1]]
  }

  reps
}

#' Find the condensed nodes that lie on a cycle
#'
#' Condensing a bidirected group can create a cycle where the directed graph
#' had none: a directed path between two members of a group becomes a
#' self-loop, and two groups joined in both directions become a two-node
#' cycle. Every cycle lies inside one strongly connected component, so a
#' component holding more than one node, or a node with an edge to itself,
#' names exactly the supernodes whose shared layer cannot hold. A supernode
#' merely downstream of one of those is not itself on a cycle and keeps its
#' group.
#'
#' @param reps Named character vector from `group_representatives()`.
#' @param directed Data frame of directed edges with `name` and `to`.
#' @return Character vector of representative names caught in a cycle.
#' @noRd
cyclic_supernodes <- function(reps, directed) {
  supernodes <- unique(unname(reps))
  if (length(supernodes) == 0 || nrow(directed) == 0) {
    return(character(0))
  }

  src <- unname(reps[directed$name])
  tgt <- unname(reps[directed$to])

  # A directed edge between two members of one group condenses to a self-loop,
  # which igraph does not count as a strongly connected component of its own
  self_looped <- unique(src[src == tgt])

  condensed <- igraph::graph_from_data_frame(
    data.frame(from = src, to = tgt, stringsAsFactors = FALSE),
    vertices = data.frame(name = supernodes, stringsAsFactors = FALSE)
  )
  components <- igraph::components(condensed, mode = "strong")
  membership <- components$membership
  on_cycle <- names(membership)[membership %in% which(components$csize >= 2L)]

  unique(c(self_looped, on_cycle))
}

#' Drop the bidirected groups whose shared layer is impossible
#'
#' A bidirected edge asks its two nodes to share a time layer; a directed edge
#' asks its source to come strictly earlier than its target. When the directed
#' edges order two members of a group, the two demands contradict each other,
#' and the same-layer demand is the one that gives way: keeping it would draw
#' a directed edge backwards in time, which is the invariant the layout exists
#' to guarantee. The arrow between the two nodes already shows the reader why
#' they sit on different layers, and `x -> y` alongside `x <-> y` is common
#' enough that saying so every time would make ordinary plots chatty, so the
#' dropped constraint is not reported.
#'
#' When two groups order each other, as `a <-> b` and `c <-> d` do with
#' `a -> c` and `d -> b`, either group alone could be kept. Both are dropped
#' rather than picking one, since nothing in the DAG favors either choice and
#' a silent arbitrary pick would be harder to read than the directed order.
#'
#' @param edges_df A data frame with columns `name` and `to`, optionally
#'   `direction`.
#' @return A list of the bidirected groups that can share a layer.
#' @noRd
resolve_bidirected_groups <- function(edges_df) {
  parts <- split_edge_types(edges_df)
  groups <- bidirected_groups(parts$bidirected)
  if (length(groups) == 0) {
    return(groups)
  }

  all_nodes <- unique(c(edges_df$name, edges_df$to))
  all_nodes <- all_nodes[!is.na(all_nodes)]

  repeat {
    reps <- group_representatives(all_nodes, groups)
    stuck <- cyclic_supernodes(reps, parts$directed)
    if (length(stuck) == 0) {
      break
    }

    impossible <- vapply(
      groups,
      function(grp) {
        members <- grp[grp %in% all_nodes]
        length(members) >= 2 && reps[[members[[1]]]] %in% stuck
      },
      logical(1)
    )
    if (!any(impossible)) {
      break
    }

    groups <- groups[!impossible]
  }

  groups
}

#' Choose the edges to reverse so a cyclic graph can be layered
#'
#' A directed cycle has no topological order: every node on it is waiting for
#' a parent that is waiting, in turn, for it. A layering pass that places a
#' node once its parents are placed therefore never reaches any of them, and
#' the whole component collapses onto one layer. Layered drawing engines
#' break the cycles before layering rather than refuse the graph, and so does
#' this: a depth-first pass calls an edge that reaches a node still on the
#' current search path a back edge, and reversing exactly those edges leaves
#' an acyclic graph, since every other edge already runs forward in the
#' reverse postorder the same pass computes. The reversal serves the layer
#' assignment alone. The edge is drawn from its true source to its true
#' target as always, arriving at a node an earlier layer holds, which is what
#' a reader of a feedback loop expects to see.
#'
#' The smallest such set is NP-hard to find, so a depth-first set is the
#' usual answer rather than the optimal one. What matters past its size is
#' that it is the same set every time: the pass visits nodes in name order
#' and each node's children in name order, both sorted in the C locale, so
#' the set is a function of the edges and the node names and of nothing else,
#' row order included.
#'
#' Self-loops take no part, since reversing one leaves it a self-loop;
#' `longest_path_layers()` drops those from the layer pass instead.
#'
#' @param from,to Character vectors of equal length holding the endpoints of
#'   the directed edges, already condensed to supernodes.
#' @return A logical vector over the edges, `TRUE` for each edge in the
#'   feedback set. An acyclic graph returns all `FALSE`.
#' @noRd
feedback_edges <- function(from, to) {
  reversed <- logical(length(from))
  real <- from != to
  if (!any(real)) {
    return(reversed)
  }

  nodes <- sort(unique(c(from[real], to[real])), method = "radix")
  n_nodes <- as.double(length(nodes))
  edge_from <- match(from[real], nodes)
  edge_to <- match(to[real], nodes)

  # Children in ascending name order, so the search is a function of the
  # names rather than of the order the edges arrived in
  by_name <- order(edge_from, edge_to, method = "radix")
  children <- split(
    edge_to[by_name],
    factor(edge_from[by_name], levels = seq_along(nodes))
  )
  children <- lapply(children, unique)

  white <- 0L
  grey <- 1L
  black <- 2L
  colors <- rep(white, length(nodes))

  # The search path is at most one entry per node, so the stack holding it
  # is allocated once: `stack_node` is the path itself and `stack_child` the
  # child each node on it has reached
  stack_node <- integer(length(nodes))
  stack_child <- integer(length(nodes))
  back <- numeric(0)

  for (root in seq_along(nodes)) {
    if (colors[[root]] != white) {
      next
    }
    depth <- 1L
    stack_node[[1L]] <- root
    stack_child[[1L]] <- 1L
    colors[[root]] <- grey

    while (depth > 0L) {
      node <- stack_node[[depth]]
      kids <- children[[node]]
      i <- stack_child[[depth]]

      if (i > length(kids)) {
        colors[[node]] <- black
        depth <- depth - 1L
        next
      }
      stack_child[[depth]] <- i + 1L

      child <- kids[[i]]
      if (colors[[child]] == grey) {
        # The child is still on the search path, so this edge closes a cycle
        back <- c(back, node + (child - 1) * n_nodes)
      } else if (colors[[child]] == white) {
        colors[[child]] <- grey
        depth <- depth + 1L
        stack_node[[depth]] <- child
        stack_child[[depth]] <- 1L
      }
    }
  }

  reversed[real] <- (edge_from + (edge_to - 1) * n_nodes) %in% back
  reversed
}

#' Find a condensed node and everything upstream of it
#'
#' Used to report which pins pushed an unpinned node to the layer it holds.
#'
#' @param node Character scalar: a supernode representative.
#' @param adj Condensed adjacency list (representative -> child
#'   representatives).
#' @param topo_order Character vector: a topological order of the condensed
#'   graph.
#' @return Character vector of representatives, including `node`.
#' @noRd
condensed_ancestors <- function(node, adj, topo_order) {
  upstream <- stats::setNames(logical(length(topo_order)), topo_order)
  upstream[[node]] <- TRUE

  # Walking the order backwards visits every parent after its children, so one
  # pass marks the whole ancestry
  for (parent in rev(topo_order)) {
    if (any(upstream[adj[[parent]]])) {
      upstream[[parent]] <- TRUE
    }
  }

  names(upstream)[upstream]
}

#' Collect the nodes that have to move with a shifted node
#'
#' A node's directed descendants follow it forward in time, and so does any
#' node a bidirected edge ties to the same layer, together with that node's
#' own descendants. Closing over both relations keeps the same-layer
#' constraint intact through the exposure/outcome adjustment.
#'
#' @param node Character scalar: the node being shifted.
#' @param directed_edges Data frame of directed edges with `name` and `to`.
#' @param groups List of bidirected groups.
#' @return Character vector of node names, including `node`.
#' @noRd
shift_closure <- function(node, directed_edges, groups) {
  members <- unique(c(node, find_descendants(node, directed_edges)))

  repeat {
    added <- character(0)
    for (grp in groups) {
      if (any(grp %in% members)) {
        added <- c(added, setdiff(grp, members))
      }
    }
    added <- unique(added)
    if (length(added) == 0) {
      break
    }
    members <- unique(c(members, added))
    for (partner in added) {
      members <- unique(c(members, find_descendants(partner, directed_edges)))
    }
  }

  members
}

#' Assign nodes to time layers
#'
#' Modified Kahn's algorithm (BFS topological sort) that tracks the longest
#' incoming path to each node. Nodes joined by bidirected edges have to share
#' a layer, so each group is condensed into a single supernode before the
#' passes run and expanded again afterwards; laying out the condensed graph
#' satisfies the same-layer constraint without moving anything after the fact,
#' which is what let earlier versions place a node before its own parent.
#'
#' With `sort_direction = "left"`, nodes are placed as far left (early) as
#' possible: each node sits one layer after its latest parent. With
#' `sort_direction = "right"` (default), a backward pass over the reversed
#' topological order then moves each node to one layer before its earliest
#' child, placing nodes as close as possible to their descendants.
#'
#' @param edges_df A data frame with columns `name` (source) and `to` (target).
#'   Rows with `to = NA` represent terminal or isolated nodes.
#' @param sort_direction Either `"right"` (close to descendants, default) or
#'   `"left"` (close to ancestors).
#' @param fixed_time Named vector of 0-based layers to pin nodes to.
#' @param groups Bidirected groups from `resolve_bidirected_groups()`. Computed
#'   from `edges_df` when not supplied.
#' @return A named integer vector mapping node names to 0-based layer indices.
#' @noRd
longest_path_layers <- function(
  edges_df,
  sort_direction = "right",
  fixed_time = NULL,
  groups = NULL
) {
  edges_df$name <- as.character(edges_df$name)
  edges_df$to <- as.character(edges_df$to)
  all_nodes <- unique(c(edges_df$name, edges_df$to))
  all_nodes <- all_nodes[!is.na(all_nodes)]

  directed <- split_edge_types(edges_df)$directed
  groups <- groups %||% resolve_bidirected_groups(edges_df)
  reps <- group_representatives(all_nodes, groups)
  supernodes <- unique(unname(reps))

  # Build condensed adjacency list and in-degree, one entry per supernode.
  # A cycle among the supernodes has no topological order, so the passes
  # below run on the graph a feedback set of edges is reversed in, and a
  # self-loop, which reversing cannot help, takes no part in them at all.
  # Both concern the layer assignment only: every edge is drawn from its
  # true source to its true target, a reversed one arriving at a node an
  # earlier layer holds. An acyclic graph has neither a feedback set nor a
  # self-loop, so the graph laid out below is the one given.
  condensed_from <- unname(reps[directed$name])
  condensed_to <- unname(reps[directed$to])
  reversed <- feedback_edges(condensed_from, condensed_to)
  self_loop <- condensed_from == condensed_to
  layer_from <- ifelse(reversed, condensed_to, condensed_from)
  layer_to <- ifelse(reversed, condensed_from, condensed_to)

  adj <- stats::setNames(vector("list", length(supernodes)), supernodes)
  in_deg <- stats::setNames(integer(length(supernodes)), supernodes)

  for (i in which(!self_loop)) {
    src <- layer_from[[i]]
    tgt <- layer_to[[i]]
    adj[[src]] <- c(adj[[src]], tgt)
    in_deg[[tgt]] <- in_deg[[tgt]] + 1L
  }

  # Forward pass: longest path from roots, i.e. the earliest layer each
  # supernode can occupy. The dequeue order is a topological order.
  dist <- stats::setNames(integer(length(supernodes)), supernodes)
  queue <- names(in_deg[in_deg == 0L])
  topo_order <- character(0)

  while (length(queue) > 0) {
    node <- queue[1]
    queue <- queue[-1]
    topo_order <- c(topo_order, node)

    for (child in adj[[node]]) {
      new_dist <- dist[[node]] + 1L
      if (new_dist > dist[[child]]) {
        dist[[child]] <- new_dist
      }
      in_deg[[child]] <- in_deg[[child]] - 1L
      if (in_deg[[child]] == 0L) {
        queue <- c(queue, child)
      }
    }
  }

  earliest <- dist
  pinned_supernodes <- character(0)

  # Apply fixed_time pins
  if (!is.null(fixed_time) && length(fixed_time) > 0) {
    pin_names <- names(fixed_time)
    fixed_time <- stats::setNames(as.integer(fixed_time), pin_names)

    # Warn and drop unknown nodes
    unknown <- setdiff(pin_names, all_nodes)
    if (length(unknown) > 0) {
      warn(c(
        "{.arg fixed_time} contains node{?s} not in the DAG: {.val {unknown}}.",
        "i" = "These will be ignored."
      ))
      fixed_time <- fixed_time[pin_names %in% all_nodes]
      pin_names <- names(fixed_time)
    }
  } else {
    fixed_time <- NULL
  }

  if (length(fixed_time) > 0) {
    pin_supernodes <- stats::setNames(unname(reps[pin_names]), pin_names)
    pinned_supernodes <- unique(unname(pin_supernodes))

    # Members of one bidirected group share a layer, so their pins must agree
    for (supernode in pinned_supernodes) {
      grp_pinned <- pin_names[pin_supernodes == supernode]
      pin_values <- unname(fixed_time[grp_pinned])
      if (length(grp_pinned) >= 2 && length(unique(pin_values)) > 1) {
        abort(
          c(
            "Conflicting {.arg fixed_time} values in bidirected group.",
            "x" = "Nodes {.val {grp_pinned}} are connected by bidirected edges and must share the same layer,
but are pinned to different times: {.val {pin_values + 1L}}."
          ),
          error_class = "ggdag_dag_error"
        )
      }
    }

    # A pin cannot come before the earliest layer a node's ancestors allow
    for (nm in pin_names) {
      floor_layer <- earliest[[pin_supernodes[[nm]]]]
      if (fixed_time[[nm]] < floor_layer) {
        abort(
          c(
            "Pinned time {fixed_time[[nm]] + 1L} for {.val {nm}} is too early.",
            "x" = "{.val {nm}} has ancestors requiring at least time {floor_layer + 1L}."
          ),
          error_class = "ggdag_dag_error"
        )
      }
    }

    # Validate: no directed edge has parent pinned >= child pinned. An edge
    # the cycle breaking set aside is drawn backwards in time by design, so
    # it is no evidence that a pin is wrong.
    for (i in which(!reversed & !self_loop)) {
      src <- directed$name[i]
      tgt <- directed$to[i]
      if (src %in% pin_names && tgt %in% pin_names) {
        if (fixed_time[[src]] >= fixed_time[[tgt]]) {
          abort(
            c(
              "Pinned times violate DAG ordering.",
              "x" = "{.val {src}} (time {fixed_time[[src]] + 1L}) must be before {.val {tgt}} (time {fixed_time[[tgt]] + 1L})."
            ),
            error_class = "ggdag_dag_error"
          )
        }
      }
    }

    # Override pinned supernodes
    for (nm in pin_names) {
      dist[[pin_supernodes[[nm]]]] <- fixed_time[[nm]]
    }

    # Re-propagate: ensure all non-pinned descendants respect ordering
    for (node in topo_order) {
      for (child in adj[[node]]) {
        if (child %nin% pinned_supernodes) {
          min_valid <- dist[[node]] + 1L
          if (dist[[child]] < min_valid) {
            dist[[child]] <- min_valid
          }
        }
      }
    }

    # A pinned node the re-propagation could not move may now sit at or before
    # one of its own ancestors. The nodes at the failing edge are often
    # unpinned intermediates, so name the pins that put them there instead.
    for (node in topo_order) {
      for (child in adj[[node]]) {
        if (dist[[child]] <= dist[[node]]) {
          late_pins <- pin_names[pin_supernodes == child]
          early_pins <- pin_names[
            pin_supernodes %in% condensed_ancestors(node, adj, topo_order)
          ]
          abort(
            c(
              "Pinned times violate DAG ordering.",
              "x" = "{.val {late_pins}} {?is/are} pinned to time {dist[[child]] + 1L}, but {.val {early_pins}} push{?es/} it to time {dist[[node]] + 2L} at the earliest.",
              "i" = "Move {.val {late_pins}} later, or move {.val {early_pins}} earlier."
            ),
            error_class = "ggdag_dag_error"
          )
        }
      }
    }
  }

  # For "right": backward pass pushing nodes toward their children. Walking the
  # reversed topological order means every child already holds its final layer,
  # so each node really does land one layer before its earliest child rather
  # than being left behind by a child that moved after it. Pinned supernodes
  # are never moved; sinks keep their forward layers, so the span is unchanged.
  if (identical(sort_direction, "right")) {
    for (node in rev(topo_order)) {
      if (node %in% pinned_supernodes) {
        next
      }
      children <- adj[[node]]
      if (length(children) > 0) {
        dist[[node]] <- min(dist[children]) - 1L
      }
    }
  }

  # Expand the supernodes back out: every member of a group shares its layer
  stats::setNames(unname(dist[reps[all_nodes]]), all_nodes)
}

# Stage 2: Barycenter crossing minimization ------------------------------------

#' Count edge crossings between adjacent layers
#'
#' @param layer_nodes List of character vectors, one per layer (ordered by
#'   within-layer position).
#' @param edges_df Data frame with `name` and `to` columns. Rows with
#'   `to = NA` or naming nodes absent from `layer_assign` are ignored.
#' @param layer_assign Named integer vector (node -> 0-based layer index).
#' @return Count of crossings: an integer, or a double past the integer
#'   range.
#' @noRd
count_crossings <- function(layer_nodes, edges_df, layer_assign) {
  directed <- edges_df[!is.na(edges_df$to), , drop = FALSE]
  if (nrow(directed) == 0) {
    return(0L)
  }

  from_layer <- layer_assign[directed$name]
  to_layer <- layer_assign[directed$to]

  # Summed in double, as one pair of dense layers can cross more often than
  # an integer holds
  crossings <- 0
  for (li in seq_len(length(layer_nodes) - 1L)) {
    # Edges between this layer and next
    between <- which(from_layer == li - 1L & to_layer == li)
    if (length(between) < 2L) {
      next
    }
    crossings <- crossings +
      count_crossings_bilayer(
        layer_nodes[[li]],
        layer_nodes[[li + 1L]],
        directed[between, , drop = FALSE]
      )
  }

  whole_count(crossings)
}

#' Reorder nodes within layers to minimize edge crossings
#'
#' Uses the barycenter heuristic with iterative forward/backward sweeps.
#' Each pass runs `barycenter_reorder()`, so a node moves to the mean
#' position of its parents (forward) or children (backward) in the fixed
#' neighbor layer, with a stable sort keeping the incumbent order on ties.
#' Sweeping stops early once a full forward-plus-backward sweep leaves every
#' layer unchanged, since further passes could not move anything.
#'
#' @param layer_nodes List of character vectors (one per layer).
#' @param edges_df Data frame with `name` and `to` columns.
#' @param sweeps Number of forward+backward sweep iterations.
#' @return Reordered `layer_nodes` list.
#' @noRd
barycenter_sort <- function(layer_nodes, edges_df, sweeps = 40L) {
  directed <- edges_df[!is.na(edges_df$to), , drop = FALSE]
  if (nrow(directed) == 0 || length(layer_nodes) < 2) {
    return(layer_nodes)
  }

  parents_of <- split(directed$name, directed$to)
  children_of <- split(directed$to, directed$name)

  for (s in seq_len(sweeps)) {
    before <- layer_nodes

    # Forward pass: left to right
    for (i in seq(2, length(layer_nodes))) {
      layer_nodes[[i]] <- barycenter_reorder(
        layer_nodes[[i]],
        layer_nodes[[i - 1]],
        parents_of
      )
    }

    # Backward pass: right to left
    for (i in seq(length(layer_nodes) - 1, 1)) {
      layer_nodes[[i]] <- barycenter_reorder(
        layer_nodes[[i]],
        layer_nodes[[i + 1]],
        children_of
      )
    }

    if (identical(layer_nodes, before)) {
      break
    }
  }

  layer_nodes
}

# Stage 3: Force-directed Y optimization --------------------------------------

#' Median-based initial Y positions from an augmented layer ordering
#'
#' Dummy-aware median sweeps over the augmented graph described by
#' `order_layers()$augmented`. Positions start evenly spaced within each
#' augmented layer, then alternating forward passes (each node moves to the
#' median of its parents' positions) and backward passes (median of its
#' children's positions) pull connected nodes into vertical alignment; after
#' each layer update the within-layer order is restored with a `node_gap`
#' minimum gap, moving the layer's nodes as little as possible. Because the
#' dummy chains route multi-layer edges through every intermediate layer,
#' long edges pull their endpoints together layer by layer instead of being
#' invisible to the sweeps. Parts of the DAG that no directed edge joins are
#' then brought back within `node_gap` of each other by
#' `close_empty_bands()`. Bidirected edges take no part in the sweeps, so
#' they hold nothing in place, and two parts joined only by one are brought
#' together like any others. The dummies are dropped at the end, so the real
#' nodes' positions can seed `force_directed_y()`.
#'
#' @param augmented The `augmented` element of an `order_layers()` result:
#'   a list with `layer_nodes`, `layer_assign`, and `edges`.
#' @param node_gap Vertical spacing unit between same-layer nodes.
#' @param sweeps Number of forward-plus-backward sweep iterations.
#' @return A named numeric vector of Y positions covering every real node.
#' @noRd
median_y_init <- function(augmented, node_gap = 85, sweeps = 4L) {
  aug_layers <- augmented$layer_nodes
  aug_edges <- augmented$edges[!is.na(augmented$edges$to), , drop = FALSE]

  max_size <- max(lengths(aug_layers))
  y <- numeric(0)
  for (i in seq_along(aug_layers)) {
    nodes <- aug_layers[[i]]
    offset <- (max_size - length(nodes)) * node_gap / 2
    y[nodes] <- offset + (seq_along(nodes) - 1) * node_gap
  }

  # Restores the layer's order and gaps by moving its nodes as little as
  # possible: the least-squares positions with each node at least node_gap
  # beyond the one before it. Less each node's minimum offset, that is the
  # isotonic regression of the positions, which keeps the layer's mean, so
  # a crowded layer spreads about where its nodes want to be. Pushing only
  # the later node of each pair would carry the layer, and the part of the
  # DAG hanging from it, a little further one way on every sweep.
  fix_layer <- function(y, nodes) {
    yy <- y[nodes]
    if (length(nodes) > 1 && any(diff(yy) < node_gap)) {
      offset <- (seq_along(nodes) - 1) * node_gap
      y[nodes] <- stats::isoreg(unname(yy) - offset)$yf + offset
    }
    y
  }

  # Each node's parents and children, as positions in `y`, found once for
  # every sweep. A node's median does not depend on the order of its
  # neighbors, and the sweeps read and write `y` by position, which is the
  # order the layers laid it out in
  parents_of <- unname(split(
    match(aug_edges$name, names(y)),
    factor(aug_edges$to, levels = names(y))
  ))
  children_of <- unname(split(
    match(aug_edges$to, names(y)),
    factor(aug_edges$name, levels = names(y))
  ))
  layer_pos <- lapply(aug_layers, match, names(y))
  for (s in seq_len(sweeps)) {
    for (i in seq_along(aug_layers)[-1]) {
      for (k in layer_pos[[i]]) {
        parents <- parents_of[[k]]
        if (length(parents) > 0) {
          y[[k]] <- stats::median(y[parents])
        }
      }
      y <- fix_layer(y, aug_layers[[i]])
    }
    for (i in rev(seq_along(aug_layers)[-length(aug_layers)])) {
      for (k in layer_pos[[i]]) {
        children <- children_of[[k]]
        if (length(children) > 0) {
          y[[k]] <- stats::median(y[children])
        }
      }
      y <- fix_layer(y, aug_layers[[i]])
    }
  }

  # A node no edge reaches never moves, and a part of the DAG that no edge
  # ties to the rest settles wherever its own edges take it
  reach <- drawn_edge_extent(list(y = y), aug_edges)
  y <- close_empty_bands(y, reach$lo, reach$hi, node_gap)
  y[!startsWith(names(y), dummy_node_prefix)]
}

#' Close the empty bands that separate the components of a layout
#'
#' Every stage that places nodes along the within-layer axis answers to the
#' edges alone: the median sweeps align a node with its neighbours, the force
#' simulation pulls it toward them, and the crossing, overlap, and stress
#' scores that choose between candidates are blind to the distance between
#' two parts of a DAG that no edge joins. Each such part is free to settle
#' wherever its own edges take it, and a node with no edges stays where even
#' spacing put it, so a separate component can end up many layer gaps from
#' the rest with nothing to bring it back.
#'
#' A band of the within-layer axis that no node occupies and none of the
#' given edges reaches into, as drawn, separates parts of the DAG that those
#' edges do not tie together. Each such band wider than `node_gap` is closed
#' to `node_gap` by moving everything beyond it rigidly toward the rest.
#' Every given edge spans a band its nodes sit on both sides of, so parts
#' those edges connect come back unchanged. Each part keeps its own geometry,
#' every node keeps its side of every band, and anything the given edges draw
#' on one side of a closed band stays `node_gap` clear of anything drawn on
#' the other, so no crossing or overlap among them is created or removed.
#'
#' The caller chooses the edges that hold a band open. The layout passes the
#' directed edges it optimized, so an edge it set aside, a bidirected edge or
#' a directed edge dropped because it contradicts the given time periods, is
#' still drawn but may cross a band that is closed.
#'
#' @param y Named numeric vector of positions along the within-layer axis.
#' @param edge_lo,edge_hi Numeric vectors giving, for every edge, the lowest
#'   and highest positions its drawn path reaches along the same axis.
#' @param node_gap Width a closed band is left with.
#' @return `y`, with the separating bands closed.
#' @noRd
close_empty_bands <- function(y, edge_lo, edge_hi, node_gap) {
  if (length(y) < 2) {
    return(y)
  }

  # The occupied stretches of the axis: one point per node and one interval
  # per edge, merged where they meet
  starts <- c(unname(y), edge_lo)
  ends <- c(unname(y), edge_hi)
  by_start <- order(starts)
  starts <- starts[by_start]
  reach <- cummax(ends[by_start])

  # A band opens wherever the next stretch starts beyond everything so far
  n <- length(starts)
  floors <- reach[-n]
  widths <- starts[-1] - floors
  wide <- widths > node_gap
  if (!any(wide)) {
    return(y)
  }

  floors <- floors[wide]
  excess <- widths[wide] - node_gap
  shift <- vapply(y, function(v) sum(excess[floors < v]), numeric(1))
  y - shift
}

#' Close the bands between parts of the DAG without crossing more nodes
#'
#' The layout optimizes the directed edges, so a band that only bidirected
#' arcs cross holds nothing in place, and closing it to `node_gap` keeps the
#' parts on either side together. Moving a part also moves the arcs that
#' leave it, and an arc pulled across the band can come to pass through a
#' node, so the close is checked against the node-on-edge overlap count
#' that `better_positions()` scores with, and it never raises that count.
#'
#' The candidates are tried in turn, and the first that crosses no more
#' nodes than `positions` does is returned:
#'
#' 1. The bands no directed edge crosses closed to `node_gap`. The greedy
#'    correction is rerun on the close with the arcs where they now run, and
#'    the rerun replaces the close only if it crosses strictly fewer nodes
#'    and draws no more edge crossings, because the rerun spreads the nodes
#'    the close brought together. A close that crosses no node at all is
#'    returned without the rerun.
#' 2. When the close crosses more nodes than `positions`, that rerun, if it
#'    crosses no more nodes and draws no more edge crossings than
#'    `positions`.
#' 3. The bands no edge at all crosses closed to `node_gap`, and those only
#'    bidirected arcs cross then narrowed to 1, 1.25 or 1.4 layer gaps, or to
#'    `node_gap` where that is wider, the first of those widths that crosses
#'    no more nodes.
#' 4. The bands no edge crosses closed and every other band held. Moving
#'    parts no edge ties together leaves every drawn edge where it was
#'    relative to its own part.
#' 5. `positions` unchanged.
#'
#' A DAG in which every band that no directed edge crosses is crossed by no
#' bidirected arc either has a single close, which is returned unchecked.
#'
#' @param positions List with `$x` and `$y` (named numeric vectors), as the
#'   greedy correction left them.
#' @param edges_df Data frame of the drawn edges, with `name` and `to`.
#' @param curvature Per-row trace curvature for `edges_df`, as drawn.
#' @param bidirected Logical vector marking the bidirected rows of
#'   `edges_df`.
#' @param node_radius,node_gap,layer_gap Geometry of the layout.
#' @param recorrect Function taking and returning `positions` that reruns
#'   the greedy correction. It must leave every node's position along the
#'   time axis, `$x`, as it was: the overlap counts of the placements tried
#'   are kept by their `$y` alone.
#' @return `positions`, with the separating bands closed.
#' @noRd
close_separating_bands <- function(
  positions,
  edges_df,
  curvature,
  bidirected,
  node_radius,
  node_gap,
  layer_gap,
  recorrect
) {
  close_held_by <- function(pos, holding, gap = node_gap) {
    reach <- drawn_edge_extent(
      pos,
      edges_df[holding, , drop = FALSE],
      curvature[holding]
    )
    pos$y <- close_empty_bands(pos$y, reach$lo, reach$hi, gap)
    pos
  }
  coords_of <- function(pos) {
    data.frame(
      name = names(pos$x),
      x = unname(pos$x),
      y = unname(pos$y[names(pos$x)]),
      stringsAsFactors = FALSE
    )
  }
  # The candidates often repeat a placement, as when narrowing leaves the
  # held bands as they were, so each placement is counted once. Every
  # candidate moves nodes only within their time points, so the positions
  # along the time axis are the same throughout
  counted <- new.env(parent = emptyenv())
  counted$placements <- list()
  nodes_on_edges <- function(pos) {
    for (seen in counted$placements) {
      if (identical(seen$y, pos$y)) {
        return(seen$n)
      }
    }
    n <- count_node_edge_overlaps(
      coords_of(pos),
      edges_df,
      node_radius,
      curvature
    )
    counted$placements[[length(counted$placements) + 1L]] <- list(
      y = pos$y,
      n = n
    )
    n
  }
  edge_crossings <- function(pos) {
    count_edge_crossings(coords_of(pos), edges_df)
  }

  closed <- close_held_by(positions, !bidirected)
  held <- close_held_by(positions, rep(TRUE, nrow(edges_df)))
  if (identical(closed$y, held$y)) {
    return(closed)
  }

  limit <- nodes_on_edges(positions)
  n_closed <- nodes_on_edges(closed)
  # A close within the limit is kept unless the rerun clears more nodes, so
  # the nodes it brought together are not spread for nothing. A close that
  # leaves no node on an edge cannot be bettered, and is kept without the
  # rerun.
  if (n_closed <= limit) {
    if (n_closed == 0) {
      return(closed)
    }
    recorrected <- recorrect(closed)
    if (
      nodes_on_edges(recorrected) < n_closed &&
        edge_crossings(recorrected) <= edge_crossings(closed)
    ) {
      return(recorrected)
    }
    return(closed)
  }
  # Past the limit, the rerun can trade the nodes the close put on an arc
  # for crossings, so it is taken only when it adds none
  recorrected <- recorrect(closed)
  if (
    nodes_on_edges(recorrected) <= limit &&
      edge_crossings(recorrected) <= edge_crossings(positions)
  ) {
    return(recorrected)
  }
  # A band is never narrowed below the width a closed band is left with, so
  # nodes drawn larger than a layer gap stay clear of one another
  # Widths a large node gap raises to the same value are tried once
  for (width in unique(pmax(c(1, 1.25, 1.4) * layer_gap, node_gap))) {
    narrowed <- close_held_by(held, !bidirected, width)
    if (nodes_on_edges(narrowed) <= limit) {
      return(narrowed)
    }
  }
  if (nodes_on_edges(held) <= limit) {
    return(held)
  }
  positions
}

#' Where each edge reaches along the within-layer axis as it is drawn
#'
#' A straight edge reaches no further than its endpoints. A curved one bows
#' off its chord by `curve_spline_depth_ratio * |curvature|` chord lengths
#' at its deepest, as `sample_curved_edge()` traces it, and that bow is
#' counted in full whichever way the chord runs.
#'
#' @param positions List with `$x` and `$y` (named numeric vectors).
#' @param edges_df Data frame with `name` and `to` columns; rows with
#'   `to = NA` are ignored.
#' @param curvature Per-row trace curvature for `edges_df`, or `NULL` for
#'   straight edges.
#' @return A list with numeric vectors `lo` and `hi`, one entry per edge.
#' @noRd
drawn_edge_extent <- function(positions, edges_df, curvature = NULL) {
  curvature <- curvature %||% rep(0, nrow(edges_df))
  keep <- !is.na(edges_df$to)
  from <- edges_df$name[keep]
  to <- edges_df$to[keep]

  y0 <- unname(positions$y[from])
  y1 <- unname(positions$y[to])
  bow <- if (is.null(positions$x)) {
    0
  } else {
    chord <- sqrt(
      (unname(positions$x[to]) - unname(positions$x[from]))^2 + (y1 - y0)^2
    )
    curve_spline_depth_ratio * abs(curvature[keep]) * chord
  }

  list(lo = pmin(y0, y1) - bow, hi = pmax(y0, y1) + bow)
}

#' Optimize Y positions using force simulation
#'
#' Adjusts vertical positions to prevent node-edge overlaps using three forces:
#' barycenter pull, bidirectional edge-avoidance, and same-layer repulsion.
#'
#' @param layer_nodes List of character vectors (from barycenter_sort).
#' @param layer_assign Named integer vector (node -> 0-based layer).
#' @param edges_df Data frame with `name` and `to` columns.
#' @param node_radius Radius of each node circle.
#' @param layer_gap Horizontal distance between time layers.
#' @param node_gap Initial vertical spacing between same-layer nodes.
#' @param min_spacing Minimum Y gap enforced between same-layer nodes.
#' @param clearance Edge-avoidance trigger distance.
#' @param iterations Number of force simulation iterations.
#' @param y_init Optional named numeric vector of initial Y positions
#'   covering every node, such as the result of `median_y_init()`. `NULL`
#'   falls back to even spacing within each layer.
#' @return A list with `$x` and `$y`, both named numeric vectors.
#' @noRd
force_directed_y <- function(
  layer_nodes,
  layer_assign,
  edges_df,
  node_radius = 26,
  layer_gap = 180,
  node_gap = 85,
  min_spacing = 72,
  clearance = node_radius * 2.5 + 12,
  iterations = 350L,
  y_init = NULL
) {
  directed <- edges_df[!is.na(edges_df$to), , drop = FALSE]
  all_nodes <- unlist(layer_nodes)

  # Initial positions: evenly spaced within each layer, centered
  x_pos <- stats::setNames(numeric(length(all_nodes)), all_nodes)
  y_pos <- stats::setNames(numeric(length(all_nodes)), all_nodes)

  max_layer_size <- max(lengths(layer_nodes))

  for (i in seq_along(layer_nodes)) {
    nodes <- layer_nodes[[i]]
    n <- length(nodes)
    layer_idx <- i - 1L
    offset <- (max_layer_size - n) * node_gap / 2

    for (j in seq_along(nodes)) {
      x_pos[[nodes[j]]] <- layer_idx * layer_gap
      y_pos[[nodes[j]]] <- offset + (j - 1) * node_gap
    }
  }

  if (!is.null(y_init)) {
    y_pos <- y_init[all_nodes]
  }

  if (nrow(directed) == 0) {
    return(list(x = x_pos, y = y_pos))
  }

  # The simulation below runs hundreds of iterations, so every per-iteration
  # lookup works on integer indices into all_nodes precomputed here; the
  # arithmetic itself is untouched, so positions come out bit-identical to
  # the name-indexed loops this replaces

  # Precompute intermediates for each edge, as indices into all_nodes
  n_edges <- nrow(directed)
  edge_from <- match(directed$name, all_nodes)
  edge_to <- match(directed$to, all_nodes)
  intermediates <- vector("list", n_edges)
  # Every node's layer, looked up by name once rather than once per edge
  node_layer <- layer_assign[all_nodes]
  for (ei in seq_len(n_edges)) {
    u <- directed$name[ei]
    v <- directed$to[ei]
    u_layer <- layer_assign[[u]]
    v_layer <- layer_assign[[v]]
    lo <- min(u_layer, v_layer)
    hi <- max(u_layer, v_layer)

    if (hi - lo <= 1) {
      intermediates[[ei]] <- integer(0)
      next
    }

    intermediates[[ei]] <- which(
      all_nodes != u &
        all_nodes != v &
        node_layer > lo &
        node_layer < hi
    )
  }
  # Flatten the edge-avoidance work into one vector per (edge, intermediate)
  # pair, ordered edge by edge and intermediate by intermediate exactly as
  # the nested loops would visit them. The x geometry never changes during
  # the simulation, so it is computed once here.
  pair_w <- unlist(intermediates)
  n_pairs <- length(pair_w)
  pair_count <- lengths(intermediates)
  pair_u <- rep(edge_from, pair_count)
  pair_v <- rep(edge_to, pair_count)
  pair_wx <- x_pos[pair_w]
  pair_ax <- x_pos[pair_u]
  pair_dx <- x_pos[pair_v] - pair_ax

  # Build neighbor lookup (all nodes connected by any edge)
  neighbors <- vector("list", length(all_nodes))
  for (ei in seq_len(n_edges)) {
    u <- edge_from[ei]
    v <- edge_to[ei]
    if (!is.na(u) && !is.na(v)) {
      neighbors[[u]] <- c(neighbors[[u]], v)
      neighbors[[v]] <- c(neighbors[[v]], u)
    }
  }
  # The mean of a single value is that value, so single-neighbor nodes skip
  # the mean() call entirely
  single_neighbor <- which(lengths(neighbors) == 1)
  multi_neighbor <- which(lengths(neighbors) > 1)
  single_neighbor_of <- vapply(
    neighbors[single_neighbor],
    identity,
    integer(1)
  )

  # Same-layer node groups, as indices into all_nodes, flattened layer by
  # layer for the repulsion pass
  layer_index <- lapply(layer_nodes, function(nodes) match(nodes, all_nodes))
  layer_index <- layer_index[lengths(layer_index) >= 2]
  repel_nodes <- unlist(layer_index) %||% integer(0)
  repel_layer <- rep(seq_along(layer_index), lengths(layer_index))
  # Positions in the layer-sorted node vector of each adjacent same-layer
  # pair, lower member first
  repel_second <- which(repel_layer[-1] == repel_layer[-length(repel_layer)]) +
    1L
  repel_first <- repel_second - 1L

  # Force simulation. Arithmetic on named vectors copies the names at every
  # step, so the simulation runs on bare positions and the names return at
  # the end.
  pair_wx <- unname(pair_wx)
  pair_ax <- unname(pair_ax)
  pair_dx <- unname(pair_dx)
  y_names <- names(y_pos)
  y_pos <- unname(y_pos)
  forces <- numeric(length(all_nodes))

  for (iter in seq(0, iterations - 1)) {
    progress <- iter / iterations
    avoid_weight <- 1.2 - progress * 0.5
    bary_weight <- 0.02 + progress * 0.10
    damping <- 0.45 * max(0.12, 1 - progress * 0.7)

    forces[] <- 0

    # FORCE A: Barycenter pull. Each node only reads positions and writes
    # its own force, so the two groups can run in any order
    forces[single_neighbor] <- forces[single_neighbor] +
      (y_pos[single_neighbor_of] - y_pos[single_neighbor]) * bary_weight
    for (node in multi_neighbor) {
      avg_y <- mean.default(y_pos[neighbors[[node]]])
      forces[node] <- forces[node] + (avg_y - y_pos[node]) * bary_weight
    }

    # FORCE B: Edge-avoidance (bidirectional). The projection geometry of
    # y_dist_to_edge() is computed for every (edge, intermediate) pair at
    # once, elementwise, then the affected nodes accumulate their pushes in
    # the order the original nested loops visited them. A degenerate edge
    # (near-zero length) takes no part, as the per-pair distance helper
    # would have reported an infinite distance for it.
    if (n_pairs > 0) {
      ay <- y_pos[pair_u]
      dy <- y_pos[pair_v] - ay
      len2 <- pair_dx * pair_dx + dy * dy
      wy <- y_pos[pair_w]
      t <- ((pair_wx - pair_ax) * pair_dx + (wy - ay) * dy) / len2
      proj_y <- ay + t * dy
      dist <- abs(wy - proj_y)
      hits <- which(
        len2 >= 1e-10 & t >= 0.005 & t <= 0.995 & dist < clearance
      )

      if (length(hits) > 0) {
        # The per-hit scalars are computed for every hit at once. Each hit
        # pushes its node one way and the edge's endpoints the other, and a
        # node's pushes are added to its force one at a time, in hit order,
        # because floating-point addition is not associative and a node can
        # take pushes from several hits. `rowsum()` adds the values of each
        # group in the order they are given, starting from zero, so listing
        # each node's current force first and then its pushes in hit order
        # makes the same additions in the same order. Subtracting a push is
        # adding its negation, exactly.
        overlap <- clearance - dist[hits]
        push <- c(-1, 1)[(wy[hits] >= proj_y[hits]) + 1L] *
          (overlap * avoid_weight * (1 + overlap / clearance))
        hit_t <- t[hits]
        target <- c(rbind(pair_w[hits], pair_u[hits], pair_v[hits]))
        amount <- c(rbind(
          push,
          -(push * 0.45 * (1 - hit_t)),
          -(push * 0.45 * hit_t)
        ))
        touched <- unique(target)
        forces[touched] <- rowsum(
          c(forces[touched], amount),
          c(touched, target),
          reorder = FALSE
        )[, 1]
      }
    }

    # FORCE C: Same-layer repulsion. Every multi-node layer is sorted by y
    # at once; the sort is stable, so ties keep the layer's own order, as
    # the per-layer sort did. A node is the upper member of the pair below
    # it before it is the lower member of the pair above it, so the pushes
    # it receives as an upper member are added first.
    if (length(repel_nodes) > 0) {
      lower <- repel_nodes[repel_first]
      upper <- repel_nodes[repel_second]
      if (any(y_pos[lower] > y_pos[upper])) {
        sorted <- repel_nodes[order(repel_layer, y_pos[repel_nodes])]
        lower <- sorted[repel_first]
        upper <- sorted[repel_second]
      }
      gap <- y_pos[upper] - y_pos[lower]
      close <- which(gap < min_spacing)
      repel <- (min_spacing - gap[close]) * 0.5
      forces[upper[close]] <- forces[upper[close]] + repel
      forces[lower[close]] <- forces[lower[close]] - repel
    }

    # Apply forces
    y_pos <- y_pos + forces * damping
  }

  names(y_pos) <- y_names

  # Enforce spacing as hard constraint after simulation
  y_pos <- enforce_spacing(y_pos, layer_assign, min_spacing)

  list(x = x_pos, y = y_pos)
}

# Stage 4: Greedy post-correction ----------------------------------------------

#' Find nodes too close to drawn bidirected arcs
#'
#' Traces each bidirected edge as the arc it is drawn with, at
#' `trace_curvature`, and reports every node, other than the two
#' endpoints, whose center comes closer to the arc than `node_radius + 8`,
#' mirroring the straight-line detection threshold in `find_overlaps()`.
#' Unlike the straight-line check, the arc of a same-layer pair bows into
#' the neighboring column, so no layer-between filter applies: every other
#' node is a candidate.
#'
#' @param positions List with `$x` and `$y` (named numeric vectors).
#' @param bidirected Data frame of bidirected edges with `name` and `to`.
#' @param node_radius Radius of each node circle.
#' @param trace_curvature Signed curvature the drawn arcs are traced at, in
#'   `sample_curved_edge()`'s convention: positive bows to the right of
#'   travel. `compute_time_ordered_layout()` resolves the sign from the edge
#'   engine, so this function applies none of its own.
#' @param candidates The pairs `arc_candidates()` lists for `bidirected`,
#'   which a caller checking the same arcs many times computes once.
#' @return Data frame with columns: `edge_from`, `edge_to`, `node`, `dist`.
#' @noRd
find_arc_overlaps <- function(
  positions,
  bidirected,
  node_radius,
  trace_curvature,
  candidates = NULL
) {
  if (is.null(candidates)) {
    candidates <- arc_candidates(bidirected, names(positions$x))
  }
  arc_overlap_hits(positions, candidates, node_radius + 8, trace_curvature)
}

#' Pair each traced arc with the nodes it is checked against
#'
#' Lists, arc by arc and within an arc in the order of `all_nodes`, every
#' node other than the arc's endpoints, or, when `layer_assign` is given,
#' every node on a layer strictly between them. The layers never change while
#' the positions are corrected, so the pairs are found once per layout.
#'
#' @param arcs Data frame of the traced edges with `name` and `to`.
#' @param all_nodes Character vector of node names that the indices refer
#'   to.
#' @param layer_assign Optional named integer vector (node -> 0-based layer)
#'   that restricts each arc to the nodes on the layers it spans.
#' @return A list of integer vectors: `u` and `v`, indices into `all_nodes`
#'   of each arc's endpoints, and per pair `arc`, the index of its arc, and
#'   `w`, the index of its node.
#' @noRd
arc_candidates <- function(arcs, all_nodes, layer_assign = NULL) {
  u <- match(arcs$name, all_nodes)
  v <- match(arcs$to, all_nodes)
  node_index <- seq_along(all_nodes)
  node_layer <- if (!is.null(layer_assign)) unname(layer_assign[all_nodes])
  between <- lapply(seq_along(u), function(i) {
    keep <- node_index != u[[i]] & node_index != v[[i]]
    if (!is.null(node_layer)) {
      lo <- min(node_layer[[u[[i]]]], node_layer[[v[[i]]]])
      hi <- max(node_layer[[u[[i]]]], node_layer[[v[[i]]]])
      keep <- keep & node_layer > lo & node_layer < hi
    }
    which(keep)
  })

  list(
    u = u,
    v = v,
    arc = rep(seq_along(u), lengths(between)),
    w = unlist(between) %||% integer(0)
  )
}

#' Sample points along many drawn curved edges at once
#'
#' The arithmetic of `sample_curved_edge()`, elementwise over a vector of
#' edges, so each point is bit-identical to the one the scalar helper traces
#' for the same edge.
#'
#' @param x,y,xend,yend Numeric vectors of edge endpoint coordinates.
#' @param curvature Scalar curvature in `(-1, 1)`.
#' @param n Number of points to sample along each curve.
#' @return A list of two matrices, `x` and `y`, with a row per edge and a
#'   column per sampled point.
#' @noRd
arc_points <- function(x, y, xend, yend, curvature, n = 24) {
  t <- seq(0, 1, length.out = n)

  dx <- xend - x
  dy <- yend - y
  len <- sqrt(dx^2 + dy^2)

  offset <- curve_spline_depth_ratio * curvature * len
  mx <- (x + xend) / 2
  my <- (y + yend) / 2
  through_x <- mx + offset * dy / len
  through_y <- my - offset * dx / len
  ctrl_x <- 2 * through_x - mx
  ctrl_y <- 2 * through_y - my

  px <- outer(x, (1 - t)^2) + outer(ctrl_x, 2 * t * (1 - t)) + outer(xend, t^2)
  py <- outer(y, (1 - t)^2) + outer(ctrl_y, 2 * t * (1 - t)) + outer(yend, t^2)

  # A zero-length edge is traced as its single point repeated
  flat <- which(len == 0)
  px[flat, ] <- x[flat]
  py[flat, ] <- y[flat]

  list(x = px, y = py)
}

#' The weights a traced arc samples its Bezier curve at
#'
#' @param n Number of points to sample along each curve.
#' @return A list of three numeric vectors of length `n`: the weights of the
#'   start point, the control point, and the end point at each sample.
#' @noRd
arc_weights <- function(n = 24) {
  t <- seq(0, 1, length.out = n)
  list(start = (1 - t)^2, ctrl = 2 * t * (1 - t), end = t^2)
}

#' Sample points along one drawn curved edge
#'
#' The arithmetic of `sample_curved_edge()` for a single edge, returned as a
#' list rather than a data frame, so that a loop tracing one arc at a time
#' pays for neither the data frame nor the weights on every call. Each point
#' is bit-identical to the one the data frame helper traces.
#'
#' @param x,y,xend,yend Scalar edge endpoint coordinates.
#' @param curvature Scalar curvature in `(-1, 1)`.
#' @param weights The weights `arc_weights()` gives for the number of points
#'   to sample.
#' @return A list of two numeric vectors, `x` and `y`.
#' @noRd
arc_trace <- function(x, y, xend, yend, curvature, weights = arc_weights()) {
  dx <- xend - x
  dy <- yend - y
  len <- sqrt(dx^2 + dy^2)

  if (len == 0) {
    n <- length(weights$start)
    return(list(x = rep(x, n), y = rep(y, n)))
  }

  offset <- curve_spline_depth_ratio * curvature * len
  mx <- (x + xend) / 2
  my <- (y + yend) / 2
  through_x <- mx + offset * dy / len
  through_y <- my - offset * dx / len
  ctrl_x <- 2 * through_x - mx
  ctrl_y <- 2 * through_y - my

  list(
    x = weights$start * x + weights$ctrl * ctrl_x + weights$end * xend,
    y = weights$start * y + weights$ctrl * ctrl_y + weights$end * yend
  )
}

#' Nodes closer to a traced arc than a clearance
#'
#' The distance from a node to an arc is the smallest of its distances to
#' the points `arc_points()` traces, found for every (arc, node) pair at
#' once. Taking the square root after the minimum rather than before gives
#' the same value, because the square root is monotone and correctly
#' rounded.
#'
#' @param positions List with `$x` and `$y` (named numeric vectors).
#' @param candidates The pairs to check, as `arc_candidates()` lists them.
#' @param clearance Distance below which a node overlaps the arc.
#' @param trace_curvature Signed curvature the arcs are traced at.
#' @return Data frame with columns: `edge_from`, `edge_to`, `node`, `dist`,
#'   arc by arc and within an arc in the order of the candidates.
#' @noRd
arc_overlap_hits <- function(
  positions,
  candidates,
  clearance,
  trace_curvature
) {
  all_nodes <- names(positions$x)
  if (length(candidates$w) == 0) {
    return(data.frame(
      edge_from = character(0),
      edge_to = character(0),
      node = character(0),
      dist = numeric(0),
      stringsAsFactors = FALSE
    ))
  }

  x <- unname(positions$x)
  y <- unname(positions$y[all_nodes])
  u <- candidates$u
  v <- candidates$v
  pts <- arc_points(x[u], y[u], x[v], y[v], trace_curvature)

  arc <- candidates$arc
  node <- candidates$w
  wx <- x[node]
  wy <- y[node]

  # A node at least the clearance away from the box around an arc's traced
  # points is at least that far from every point, so only the pairs nearer
  # than that are traced point by point. Rounding is monotone, so the
  # distance to the box computed in floating point is never more than the
  # distance to any point computed the same way, and a pair set aside here
  # is one the full trace would not have reported.
  lo_x <- hi_x <- pts$x[, 1]
  lo_y <- hi_y <- pts$y[, 1]
  for (j in seq_len(ncol(pts$x))[-1]) {
    lo_x <- pmin(lo_x, pts$x[, j])
    hi_x <- pmax(hi_x, pts$x[, j])
    lo_y <- pmin(lo_y, pts$y[, j])
    hi_y <- pmax(hi_y, pts$y[, j])
  }
  gap_x <- pmax(lo_x[arc] - wx, wx - hi_x[arc], 0)
  gap_y <- pmax(lo_y[arc] - wy, wy - hi_y[arc], 0)
  near <- which(sqrt(gap_x^2 + gap_y^2) < clearance)
  arc <- arc[near]
  node <- node[near]
  wx <- wx[near]
  wy <- wy[near]

  squared <- (wx - pts$x[arc, 1])^2 + (wy - pts$y[arc, 1])^2
  for (j in seq_len(ncol(pts$x))[-1]) {
    squared <- pmin(squared, (wx - pts$x[arc, j])^2 + (wy - pts$y[arc, j])^2)
  }
  dist <- sqrt(squared)
  hit <- which(dist < clearance)

  data.frame(
    edge_from = all_nodes[u[arc[hit]]],
    edge_to = all_nodes[v[arc[hit]]],
    node = all_nodes[node[hit]],
    dist = dist[hit],
    stringsAsFactors = FALSE
  )
}

#' Find nodes too close to the drawn arcs of spanning directed edges
#'
#' Traces each directed edge that spans two or more layers as the arc the
#' `arc` and `diagonal` edge types draw it with. Reports every node on a
#' strictly intermediate layer whose center comes closer to the arc than
#' `node_radius + 8`, mirroring the straight-line detection threshold in
#' `find_overlaps()`.
#'
#' @param positions List with `$x` and `$y` (named numeric vectors).
#' @param spanning Data frame of directed edges spanning two or more layers,
#'   with `name` and `to`.
#' @param layer_assign Named integer vector (node -> 0-based layer).
#' @param node_radius Radius of each node circle.
#' @param trace_curvature Signed curvature the drawn arcs are traced at, in
#'   `sample_curved_edge()`'s convention: positive bows to the right of
#'   travel. `compute_time_ordered_layout()` resolves the sign from the edge
#'   engine, so this function applies none of its own.
#' @param candidates The pairs `arc_candidates()` lists for `spanning`, which
#'   a caller checking the same arcs many times computes once.
#' @return Data frame with columns: `edge_from`, `edge_to`, `node`, `dist`.
#' @noRd
find_spanning_arc_overlaps <- function(
  positions,
  spanning,
  layer_assign,
  node_radius,
  trace_curvature,
  candidates = NULL
) {
  if (is.null(candidates)) {
    candidates <- arc_candidates(spanning, names(positions$x), layer_assign)
  }
  arc_overlap_hits(positions, candidates, node_radius + 8, trace_curvature)
}

#' Find node-edge overlaps
#'
#' @param positions List with `$x` and `$y` (named numeric vectors).
#' @param edges_df Data frame with `name` and `to` columns.
#' @param layer_assign Named integer vector (node -> 0-based layer).
#' @param node_radius Radius of each node circle.
#' @return Data frame with columns: `edge_from`, `edge_to`, `node`, `dist`.
#' @noRd
find_overlaps <- function(
  positions,
  edges_df,
  layer_assign,
  node_radius = 26,
  candidates = NULL
) {
  clearance <- node_radius + 8
  all_nodes <- names(positions$x)
  if (is.null(candidates)) {
    directed <- edges_df[!is.na(edges_df$to), , drop = FALSE]
    candidates <- overlap_candidates(directed, layer_assign, all_nodes)
  }

  # The arithmetic of y_dist_to_edge(), elementwise over every candidate
  # pair at once, so each distance is bit-identical to the scalar helper's
  x <- unname(positions$x)
  y <- unname(positions$y[all_nodes])
  u <- candidates$u
  v <- candidates$v
  w <- candidates$w
  ax <- x[u]
  ay <- y[u]
  dx <- x[v] - ax
  dy <- y[v] - ay
  len2 <- dx * dx + dy * dy
  wy <- y[w]
  t <- ((x[w] - ax) * dx + (wy - ay) * dy) / len2
  dist <- abs(wy - (ay + t * dy))

  # A degenerate edge, or a node whose projection falls at the very ends of
  # the segment, is never an overlap, as the scalar helper reports an
  # infinite distance for both
  hit <- which(len2 >= 1e-10 & t >= 0.005 & t <= 0.995 & dist < clearance)

  data.frame(
    edge_from = all_nodes[u[hit]],
    edge_to = all_nodes[v[hit]],
    node = all_nodes[w[hit]],
    dist = dist[hit],
    stringsAsFactors = FALSE
  )
}

#' Pair each long directed edge with the nodes on the layers it spans
#'
#' Lists every (edge, node) pair `find_overlaps()` checks: a directed edge
#' that spans two or more layers, paired with each node, other than its
#' endpoints, on a layer strictly between them. The pairs run edge by edge,
#' and within an edge in the order of `all_nodes`. Layers never change while
#' the positions are corrected, so the pairs are found once per layout.
#'
#' @param directed Data frame of directed edges with `name` and `to`.
#' @param layer_assign Named integer vector (node -> 0-based layer).
#' @param all_nodes Character vector of node names that the indices refer
#'   to.
#' @return A list of integer vectors `u`, `v`, and `w`, indices into
#'   `all_nodes` of each pair's edge source, edge target, and node.
#' @noRd
overlap_candidates <- function(directed, layer_assign, all_nodes) {
  node_layer <- unname(layer_assign[all_nodes])
  node_index <- seq_along(all_nodes)
  from <- match(directed$name, all_nodes)
  to <- match(directed$to, all_nodes)
  between <- lapply(seq_len(nrow(directed)), function(i) {
    u_layer <- layer_assign[[directed$name[i]]]
    v_layer <- layer_assign[[directed$to[i]]]
    lo <- min(u_layer, v_layer)
    hi <- max(u_layer, v_layer)
    if (hi - lo <= 1) {
      return(integer(0))
    }
    which(
      node_index != from[i] &
        node_index != to[i] &
        node_layer > lo &
        node_layer < hi
    )
  })
  count <- lengths(between)

  list(
    u = rep(from, count),
    v = rep(to, count),
    w = unlist(between) %||% integer(0)
  )
}

#' Fix remaining overlaps with exact displacements
#'
#' @param positions List with `$x` and `$y` (named numeric vectors).
#' @param edges_df Data frame with `name` and `to` columns; a `direction`
#'   column is honored when present, and bidirected rows take no part in the
#'   straight-line correction.
#' @param layer_assign Named integer vector (node -> 0-based layer).
#' @param node_radius Radius of each node circle.
#' @param min_spacing Minimum Y gap between same-layer nodes.
#' @param max_passes Maximum correction iterations.
#' @param check_bidirected If `TRUE`, each pass also traces the arcs the
#'   bidirected rows of `edges_df` are drawn with and applies the same
#'   displacement correction to nodes the arcs pass through.
#' @param trace_curvature Signed curvature the drawn arcs are traced at, in
#'   `sample_curved_edge()`'s convention: positive bows to the right of
#'   travel. `compute_time_ordered_layout()` resolves the sign from the edge
#'   engine, so the correction clears the arcs as they will appear.
#' @param spanning_arcs If `TRUE`, directed edges spanning two or more layers
#'   are also traced as the arcs the `arc` and `diagonal` edge types draw
#'   them with, and an intermediate node the arc passes through is displaced
#'   outward on the side of the straight chord it already occupies.
#' @return Updated positions list.
#' @noRd
greedy_post_correction <- function(
  positions,
  edges_df,
  layer_assign,
  node_radius = 26,
  min_spacing = 72,
  max_passes = 50L,
  check_bidirected = FALSE,
  trace_curvature,
  spanning_arcs = FALSE
) {
  target_clearance <- node_radius + 12

  parts <- split_edge_types(edges_df)
  directed <- parts$directed
  bidirected <- if (isTRUE(check_bidirected)) {
    parts$bidirected
  } else {
    parts$bidirected[0, , drop = FALSE]
  }
  spanning <- if (isTRUE(spanning_arcs)) {
    spans <- abs(
      layer_assign[directed$to] - layer_assign[directed$name]
    ) >=
      2
    directed[spans, , drop = FALSE]
  } else {
    directed[0, , drop = FALSE]
  }

  # The layers never change, so the (edge, node) pairs the straight-line
  # check visits are found once for every pass
  candidates <- overlap_candidates(
    directed,
    layer_assign,
    names(positions$x)
  )
  arc_pairs <- arc_candidates(bidirected, names(positions$x))
  spanning_pairs <- arc_candidates(spanning, names(positions$x), layer_assign)

  # The Bezier weights every traced arc is sampled at, computed once
  weights <- arc_weights()

  # Enforce spacing first
  positions$y <- enforce_spacing(positions$y, layer_assign, min_spacing)

  for (pass in seq_len(max_passes)) {
    overlaps <- find_overlaps(
      positions,
      directed,
      layer_assign,
      node_radius,
      candidates = candidates
    )
    arc_overlaps <- find_arc_overlaps(
      positions,
      bidirected,
      node_radius,
      trace_curvature,
      candidates = arc_pairs
    )
    spanning_overlaps <- find_spanning_arc_overlaps(
      positions,
      spanning,
      layer_assign,
      node_radius,
      trace_curvature,
      candidates = spanning_pairs
    )
    if (
      nrow(overlaps) == 0 &&
        nrow(arc_overlaps) == 0 &&
        nrow(spanning_overlaps) == 0
    ) {
      break
    }

    # Sort by distance ascending (hardest first)
    overlaps <- overlaps[order(overlaps$dist), ]

    # The fixes run on bare vectors indexed by position, because a lookup
    # by name scans the names on every access
    y_names <- names(positions$y)
    y <- unname(positions$y)
    x <- unname(positions$x[y_names])
    fix_u <- match(overlaps$edge_from, y_names)
    fix_v <- match(overlaps$edge_to, y_names)
    fix_w <- match(overlaps$node, y_names)

    for (oi in seq_along(fix_w)) {
      u <- fix_u[[oi]]
      v <- fix_v[[oi]]
      w <- fix_w[[oi]]

      # Recompute, because earlier fixes may have changed positions. This is
      # the arithmetic of y_dist_to_edge(), written out because the call and
      # the list it returns cost more than the arithmetic; an edge it would
      # report as infinitely far is skipped
      ax <- x[[u]]
      ay <- y[[u]]
      dx <- x[[v]] - ax
      dy <- y[[v]] - ay
      len2 <- dx * dx + dy * dy
      if (len2 < 1e-10) {
        next
      }
      t <- ((x[[w]] - ax) * dx + (y[[w]] - ay) * dy) / len2
      if (t < 0.005 || t > 0.995) {
        next
      }
      proj_y <- ay + t * dy
      dist <- abs(y[[w]] - proj_y)
      if (dist >= target_clearance) {
        next
      }

      needed <- target_clearance - dist + 2
      direction <- if (y[[w]] >= proj_y) 1 else -1
      t_safe <- max(0.1, min(0.9, t))

      # Distribute: 55% to intermediate node, 45% to endpoints
      y[[w]] <- y[[w]] + direction * needed * 0.55
      y[[u]] <- y[[u]] - direction * needed * 0.45 * (1 - t_safe)
      y[[v]] <- y[[v]] - direction * needed * 0.45 * t_safe
    }
    # The arcs are fixed one hit at a time, each against the positions the
    # fixes before it left, on the same bare vectors
    arc_u <- match(arc_overlaps$edge_from, y_names)
    arc_v <- match(arc_overlaps$edge_to, y_names)
    arc_w <- match(arc_overlaps$node, y_names)
    for (oi in seq_along(arc_w)) {
      u <- arc_u[[oi]]
      v <- arc_v[[oi]]
      w <- arc_w[[oi]]

      # Recompute against the current arc, because earlier fixes may have
      # moved nodes
      pts <- arc_trace(x[[u]], y[[u]], x[[v]], y[[v]], trace_curvature, weights)
      dists <- sqrt((x[[w]] - pts$x)^2 + (y[[w]] - pts$y)^2)
      nearest <- which.min(dists)
      if (dists[[nearest]] >= target_clearance) {
        next
      }

      needed <- target_clearance - dists[[nearest]] + 2
      direction <- if (y[[w]] >= pts$y[[nearest]]) 1 else -1
      t_safe <- max(0.1, min(0.9, (nearest - 1) / (length(pts$x) - 1)))

      # Same displacement split as the straight-line correction above
      y[[w]] <- y[[w]] + direction * needed * 0.55
      y[[u]] <- y[[u]] - direction * needed * 0.45 * (1 - t_safe)
      y[[v]] <- y[[v]] - direction * needed * 0.45 * t_safe
    }

    span_u <- match(spanning_overlaps$edge_from, y_names)
    span_v <- match(spanning_overlaps$edge_to, y_names)
    span_w <- match(spanning_overlaps$node, y_names)
    for (oi in seq_along(span_w)) {
      u <- span_u[[oi]]
      v <- span_v[[oi]]
      w <- span_w[[oi]]

      # Recompute against the current arc, because earlier fixes may have
      # moved nodes
      pts <- arc_trace(x[[u]], y[[u]], x[[v]], y[[v]], trace_curvature, weights)
      dists <- sqrt((x[[w]] - pts$x)^2 + (y[[w]] - pts$y)^2)
      if (min(dists) >= target_clearance) {
        next
      }

      # Displace the node outward on the side of the straight chord it
      # already occupies, past the arc's extent near the node's x, so one
      # move clears the whole bow rather than chasing its nearest point.
      chord_y <- y[[u]] +
        (x[[w]] - x[[u]]) / (x[[v]] - x[[u]]) * (y[[v]] - y[[u]])
      side <- if (y[[w]] >= chord_y) 1 else -1
      near <- which(abs(pts$x - x[[w]]) < 2 * node_radius + 24)
      # The window is twice the clearance, so any point close enough to have
      # triggered this correction falls inside it. The guard keeps the extent
      # below well defined should that relationship ever change.
      if (length(near) == 0) {
        next
      }
      arc_extent <- if (side > 0) max(pts$y[near]) else min(pts$y[near])
      y[[w]] <- arc_extent + side * target_clearance
    }
    positions$y <- stats::setNames(y, y_names)

    # Re-enforce spacing
    positions$y <- enforce_spacing(positions$y, layer_assign, min_spacing)
  }

  positions
}

# Fixed layer assignment -------------------------------------------------------

#' Validate a fixed layer assignment and convert it to internal layers
#'
#' Checks that `fixed_layers` is a named vector of whole non-negative tiers,
#' assigns each node at most once, and covers every node in the edge data.
#' The stages downstream index layers from 0 with no gaps, so the given tiers
#' are ranked densely; their relative order is all the stages use, and
#' `normalize_positions()` maps the ranks back to time points at the end.
#'
#' @param fixed_layers Named numeric vector (node name -> tier).
#' @param edges_df Data frame with columns `name` and `to`.
#' @param arg Argument name used in error messages, so a validation failure
#'   speaks in the caller's vocabulary: `time_ordered_coords()` passes
#'   `".vars"`, while direct engine calls keep the default.
#' @return A named integer vector of 0-based dense layer indices, in the
#'   order the nodes were given, so within-tier order survives into the
#'   layer construction.
#' @noRd
validate_fixed_layers <- function(
  fixed_layers,
  edges_df,
  arg = "fixed_layers"
) {
  nms <- names(fixed_layers)
  if (
    length(fixed_layers) == 0 ||
      is.null(nms) ||
      anyNA(nms) ||
      any(nms == "")
  ) {
    abort(
      "{.arg {arg}} must be a named vector (e.g. {.code c(x = 1, z = 2)}).",
      error_class = "ggdag_type_error"
    )
  }
  if (anyDuplicated(nms) > 0) {
    dupes <- unique(nms[duplicated(nms)])
    abort(
      c(
        "{.arg {arg}} must assign each node exactly one time period.",
        "x" = "{.val {dupes}} {?is/are} assigned more than once."
      ),
      error_class = "ggdag_type_error"
    )
  }
  if (
    !is.numeric(fixed_layers) ||
      anyNA(fixed_layers) ||
      !all(is.finite(fixed_layers))
  ) {
    abort(
      "{.arg {arg}} values must be finite numbers.",
      error_class = "ggdag_type_error"
    )
  }
  if (any(fixed_layers != round(fixed_layers))) {
    fractional <- nms[fixed_layers != round(fixed_layers)]
    abort(
      c(
        "{.arg {arg}} values must be whole numbers.",
        "x" = "{.val {fractional}} {?is/are} assigned a fractional time period."
      ),
      error_class = "ggdag_type_error"
    )
  }
  if (any(fixed_layers < 0)) {
    negative <- nms[fixed_layers < 0]
    abort(
      c(
        "{.arg {arg}} values must not be negative.",
        "x" = "{.val {negative}} {?is/are} assigned a negative time period."
      ),
      error_class = "ggdag_type_error"
    )
  }

  edge_nodes <- unique(c(edges_df$name, edges_df$to))
  edge_nodes <- edge_nodes[!is.na(edge_nodes)]
  uncovered <- setdiff(edge_nodes, nms)
  if (length(uncovered) > 0) {
    abort(
      c(
        "{.arg {arg}} must assign a time period to every node.",
        "x" = "No time period for: {.val {uncovered}}."
      ),
      error_class = "ggdag_type_error"
    )
  }

  tiers <- as.numeric(fixed_layers)
  stats::setNames(match(tiers, sort(unique(tiers))) - 1L, nms)
}

#' Warn about and drop edges that violate a fixed layer assignment
#'
#' A directed edge whose source tier is not strictly earlier than its target
#' tier contradicts the given layers, and the layers win: every such edge is
#' named in a single warning and removed from the data the ordering and
#' geometry stages optimize. The caller still draws it, since the returned
#' layout covers both of its endpoints.
#'
#' @param edges_df A data frame with columns `name` and `to`, optionally
#'   `direction`. Bidirected rows carry no time order and are never
#'   violations.
#' @param layer_assign Named integer vector (node -> 0-based layer index).
#' @return `edges_df` without the violating rows.
#' @noRd
drop_tier_violations <- function(edges_df, layer_assign) {
  if ("direction" %in% names(edges_df)) {
    is_bidirected <- !is.na(edges_df$to) &
      !is.na(edges_df$direction) &
      edges_df$direction == "<->"
  } else {
    is_bidirected <- rep(FALSE, nrow(edges_df))
  }

  violating <- rep(FALSE, nrow(edges_df))
  directed_idx <- which(!is.na(edges_df$to) & !is_bidirected)
  violating[directed_idx] <- layer_assign[edges_df$name[directed_idx]] >=
    layer_assign[edges_df$to[directed_idx]]

  n_bad <- sum(violating)
  if (n_bad > 0) {
    bad <- edges_df[violating, , drop = FALSE]
    bad_edges <- paste(bad$name, "->", bad$to)
    warn(
      c(
        "{cli::qty(n_bad)}{?An edge contradicts/Edges contradict} the given time periods.",
        "x" = "{cli::qty(n_bad)}Edge{?s} {.val {bad_edges}} do{?es/} not point to a later time period.",
        "i" = "The time periods are kept as given; {cli::qty(n_bad)}{?this edge is/these edges are} drawn but excluded from layout optimization."
      ),
      warning_class = "ggdag_tier_violation_warning"
    )
  }

  edges_df[!violating, , drop = FALSE]
}

#' Keep a user's spread grid unless optimizing strictly improves on it
#'
#' Under `fixed_layers`, the spread grid is the user's own arrangement:
#' tiers on the time axis, tier-mates spread evenly in the order they were
#' listed. The optimized layout replaces that grid only when it strictly
#' improves straight-line edge crossings, or ties crossings and strictly
#' improves node-edge overlaps; otherwise the grid comes back exactly as
#' `time_ordered_coords(optimize = FALSE)` would return it. Both layouts
#' are scored on the internal pixel scale, one layer gap per axis unit.
#'
#' @param coords Optimized layout tibble with `name`, `x`, `y` in data
#'   units.
#' @param layer_assign Named integer vector (node -> 0-based layer), in the
#'   order the user listed the nodes.
#' @param edges_df Data frame with `name` and `to` columns.
#' @param node_radius Node circle radius in internal pixels.
#' @param time_points Optional numeric vector of axis positions, one per
#'   tier in ascending tier order.
#' @param direction `"x"` or `"y"`.
#' @param layer_gap Internal pixel distance one axis unit maps to.
#' @param curvature Per-row trace curvature for `edges_df`, from
#'   `edge_trace_curvature()`.
#' @return Either `coords` or the spread grid tibble.
#' @noRd
prefer_spread_grid <- function(
  coords,
  layer_assign,
  edges_df,
  node_radius,
  time_points,
  direction,
  layer_gap,
  curvature
) {
  layers <- sort(unique(layer_assign))
  axis_points <- unname(layer_axis_points(layer_assign, time_points))
  tiers <- lapply(layers, function(l) names(layer_assign)[layer_assign == l])
  grid <- purrr::map2_dfr(
    axis_points,
    tiers,
    spread_coords,
    direction = direction
  )

  score <- function(layout) {
    scaled <- data.frame(
      name = layout$name,
      x = layout$x * layer_gap,
      y = layout$y * layer_gap,
      stringsAsFactors = FALSE
    )
    c(
      count_edge_crossings(scaled, edges_df),
      count_node_edge_overlaps(
        scaled,
        edges_df,
        node_radius,
        curvature = curvature
      )
    )
  }

  optimized <- score(coords)
  spread <- score(grid)
  if (
    optimized[[1]] < spread[[1]] ||
      (optimized[[1]] == spread[[1]] && optimized[[2]] < spread[[2]])
  ) {
    coords
  } else {
    grid
  }
}

# Size guard -------------------------------------------------------------------

# The most work, as `layout_work()` weighs it, that the force simulation and
# the greedy correction take on. Measured against a saturated DAG of 11 time
# points of 5 nodes, which weighs about 33,000 and is refined in about two
# seconds, on random, saturated, layered, chain, and hub DAGs, on DAGs of
# many small time points joined by edges that skip a time point or more, and
# on DAGs of two or a few time points joined by thousands of edges, with and
# without bidirected edges and traced arcs, in one part and in many: the
# slowest DAG measured below this limit was laid out in 1.45 times as long
# as that reference. A 150-node DAG with 360 edges weighs about 18,600, a
# 300-node DAG with 550 edges about 43,000, a chain of 1,200 nodes about
# 48,000, two time points of 361 nodes joined by 2,000 edges about 73,000,
# 50 nodes joined by 35 directed and 1,057 bidirected edges about 75,000,
# and 38 nodes joined by 3 directed and 700 bidirected edges about 37,600,
# the last two because the parts their directed edges leave apart make the
# layout close the bands between them.
max_layout_work <- 35000

#' Count the (edge, node) pairs the geometry stages visit
#'
#' Counts, over every directed edge, the nodes on layers strictly between the
#' edge's endpoints: the length of the pair list `overlap_candidates()`
#' builds, without building it.
#'
#' @param directed Data frame of directed edges with `name` and `to`.
#' @param layer_assign Named integer vector (node -> 0-based layer).
#' @return A single number.
#' @noRd
count_span_pairs <- function(directed, layer_assign) {
  if (nrow(directed) == 0) {
    return(0)
  }
  # below[l + 1] is the number of nodes on layers before layer l
  below <- c(0, cumsum(tabulate(layer_assign + 1L, max(layer_assign) + 1L)))
  from <- layer_assign[directed$name]
  to <- layer_assign[directed$to]
  lo <- pmin(from, to)
  hi <- pmax(from, to)
  long <- hi - lo >= 2
  sum(below[hi[long] + 1L] - below[lo[long] + 2L])
}

#' Weigh the work the geometry stages would do on a DAG
#'
#' Counts the checks the layout repeats on every sweep, iteration, or pass,
#' in units of one (edge, intermediate node) pair of the straight-line
#' check:
#'
#' * every such pair, which the force simulation and the greedy correction
#'   both visit;
#' * under traced spanning arcs, the same pairs again, because each spanning
#'   edge is also traced as its arc against the nodes it passes over;
#' * every (bidirected edge, other node) pair, because a bidirected arc is
#'   traced against every node, which costs about 0.65 of a straight pair;
#' * the pairs of directed edges, which the comparison of the two candidate
#'   layouts counts crossings over, at 1/300 of a straight pair each;
#' * the pairs of directed edges between each two adjacent time points,
#'   which the layer ordering compares on every sweep, at 1/130 of a
#'   straight pair each (see `count_ordering_pairs()`);
#' * every (drawn directed edge, node) pair, which the comparison of the two
#'   candidate layouts measures for overlaps, at 1/200 of a straight pair;
#' * every node, at 30 pairs each, because the force simulation pulls each
#'   node towards its neighbors one node at a time on every iteration;
#' * every directed edge that spans two or more time points, at 3 pairs
#'   each, and every node on a time point such an edge passes over, at 15
#'   pairs each, because the greedy correction moves those nodes off the
#'   edges and spaces their time points again on every pass, one fix at a
#'   time (see `count_long_edges()`);
#' * when `correction_can_rerun()` says closing the bands between the parts
#'   of the DAG can rerun the greedy correction, the traced bidirected pairs
#'   again and 0.4 of the straight and spanning pairs, because the rerun
#'   repeats the correction for each candidate layout, and every (drawn
#'   edge, node) pair 14 times, the most placements the close scores for
#'   the two candidate layouts: at 0.01 of a straight pair for a bidirected
#'   edge, and for a directed edge when spanning edges are traced as arcs,
#'   and at 0.003 for a directed edge otherwise.
#'
#' The weights were fitted to the time each part takes. The layer ordering
#' runs whether or not the layout is refined, and is weighed with the rest
#' because the limit bounds the time the whole layout takes: a DAG whose
#' ordering takes much of that time leaves the refinement less of it. A
#' node's pushes in the force simulation are accumulated in one vector
#' operation, so the pairs that come within the clearance cost no more than
#' the pairs that do not, and the pair count covers them.
#'
#' @param directed Data frame of directed edges with `name` and `to`.
#' @param bidirected Data frame of the bidirected edges traced as arcs.
#' @param layer_assign Named integer vector (node -> 0-based layer).
#' @param spanning_arcs Whether spanning directed edges are traced as arcs.
#' @return A single number.
#' @noRd
layout_work <- function(directed, bidirected, layer_assign, spanning_arcs) {
  pairs <- count_span_pairs(directed, layer_assign)
  traced_spans <- if (isTRUE(spanning_arcs)) pairs else 0
  traced_bidirected <- nrow(bidirected) * max(length(layer_assign) - 2, 0)
  # The rerun repeats the correction's passes over the traced arcs and a
  # part of its passes over the straight pairs, and closing the bands scores
  # up to seven placements for each of the two candidate layouts, each over
  # every (drawn edge, node) pair
  rerun <- if (
    correction_can_rerun(directed, bidirected, names(layer_assign))
  ) {
    drawn_directed <- sum(!is.na(directed$to))
    scored <- 14 *
      length(layer_assign) *
      (0.01 *
        nrow(bidirected) +
        (if (isTRUE(spanning_arcs)) 0.01 else 0.003) * drawn_directed)
    0.65 * traced_bidirected + 0.4 * (pairs + traced_spans) + scored
  } else {
    0
  }
  drawn_pairs <- sum(!is.na(directed$to)) * length(layer_assign)
  long <- count_long_edges(directed, layer_assign)
  pairs +
    3 * long$edges +
    15 * long$crossed_nodes +
    traced_spans +
    0.65 * traced_bidirected +
    nrow(directed)^2 / 300 +
    count_ordering_pairs(directed, layer_assign) / 130 +
    drawn_pairs / 200 +
    30 * length(layer_assign) +
    rerun
}

#' Count the long edges and the nodes they pass over
#'
#' A directed edge that spans two or more time points passes over every node
#' on the time points strictly between its endpoints. On DAGs of many small
#' time points, the greedy correction finds such a node in the way of most
#' long edges on every pass and runs all its passes, so its time follows the
#' long edges and the nodes they pass over more closely than the pairs.
#'
#' @param directed Data frame of directed edges with `name` and `to`.
#' @param layer_assign Named integer vector (node -> 0-based layer).
#' @return A list of `edges`, the number of directed edges that span two or
#'   more time points, and `crossed_nodes`, the number of nodes on a time
#'   point one of them passes over: the distinct nodes of the pair list
#'   `overlap_candidates()` builds.
#' @noRd
count_long_edges <- function(directed, layer_assign) {
  n_layers <- if (length(layer_assign) > 0) max(layer_assign) + 1L else 0L
  from <- layer_assign[directed$name]
  to <- layer_assign[directed$to]
  lo <- pmin(from, to)
  hi <- pmax(from, to)
  long <- !is.na(lo) & hi - lo >= 2
  if (!any(long)) {
    return(list(edges = 0L, crossed_nodes = 0L))
  }
  # An edge from layer lo to layer hi passes over layers lo + 1 to hi - 1,
  # which sit at positions lo + 2 to hi of the 1-based tallies
  marks <- tabulate(lo[long] + 2L, n_layers + 1L) -
    tabulate(hi[long] + 1L, n_layers + 1L)
  crossed <- cumsum(marks)[seq_len(n_layers)] > 0
  sizes <- tabulate(layer_assign + 1L, n_layers)
  list(edges = sum(long), crossed_nodes = sum(sizes[crossed]))
}

#' Count the pairs of edges the layer ordering compares
#'
#' The ordering counts the crossings between each two adjacent time points
#' on every sweep, either pair by pair over the directed edges between them
#' or, where that is cheaper, from a table of those edges by their two
#' endpoints, whose products take about `s1 * s2 * (s1 + s2)` steps for time
#' points of `s1` and `s2` nodes. `count_crossings_bilayer()` and the
#' ordering's own counts take the table when it needs no more than eight
#' times the pairs, so each two adjacent time points count the smaller of
#' the `n^2` ordered pairs of their `n` edges and an eighth of those steps.
#'
#' @param directed Data frame of directed edges with `name` and `to`.
#' @param layer_assign Named integer vector (node -> 0-based layer).
#' @return A single number.
#' @noRd
count_ordering_pairs <- function(directed, layer_assign) {
  joined <- !is.na(directed$to)
  n_layers <- if (length(layer_assign) > 0) max(layer_assign) + 1L else 0L
  if (!any(joined) || n_layers < 2L) {
    return(0)
  }
  from <- layer_assign[directed$name[joined]]
  to <- layer_assign[directed$to[joined]]
  adjacent <- abs(to - from) == 1
  # boundary b joins layers b - 1 and b
  edges <- as.numeric(tabulate(pmax(from, to)[adjacent], n_layers - 1L))
  sizes <- as.numeric(tabulate(layer_assign + 1L, n_layers))
  s1 <- sizes[-n_layers]
  s2 <- sizes[-1L]
  sum(pmin(edges^2, s1 * s2 * (s1 + s2) / 8))
}

#' Whether closing the bands can rerun the greedy correction
#'
#' `close_separating_bands()` reruns the correction only when a band that no
#' directed edge crosses is held open by a bidirected arc. Such a band has
#' nodes on either side that no path of directed edges joins, so it needs a
#' bidirected edge and the directed edges falling into more than one part.
#' A DAG whose directed edges join every node into one part never reruns it.
#'
#' @param directed Data frame of directed edges with `name` and `to`.
#' @param bidirected Data frame of the bidirected edges traced as arcs.
#' @param nodes Character vector of every node laid out.
#' @return `TRUE` or `FALSE`.
#' @noRd
correction_can_rerun <- function(directed, bidirected, nodes) {
  if (nrow(bidirected) == 0 || length(nodes) < 2) {
    return(FALSE)
  }
  joined <- !is.na(directed$to)
  parts <- igraph::components(igraph::graph_from_data_frame(
    data.frame(
      from = directed$name[joined],
      to = directed$to[joined],
      stringsAsFactors = FALSE
    ),
    directed = FALSE,
    vertices = data.frame(name = nodes, stringsAsFactors = FALSE)
  ))
  parts$no > 1
}

# Orchestrator -----------------------------------------------------------------

#' Curvature that traces a curved edge the way its engine draws it
#'
#' `sample_curved_edge()` models a curve as a quadratic Bezier whose midpoint
#' sits `2 * curve_spline_depth_ratio * curvature` half chords off the chord,
#' on the right of travel for a positive curvature, which is how
#' `grid::curveGrob()` draws one. The ggraph arcs are drawn by neither that
#' spline nor to that depth, and they bow to the opposite side, so what the
#' tracing helpers receive is the curvature that reproduces the drawn bow,
#' not the curvature the edge geoms are handed.
#'
#' Sides. ggraph puts both control points of its arc on the same side of the
#' chord as a positive rotation, which is the left of travel. `curveGrob()`,
#' which ggarrow wraps, bows to the right, the side `sample_curved_edge()`
#' calls positive, so only the ggraph depth is negated.
#'
#' Depths, as a fraction of the half chord `L / 2`:
#'
#' * ggraph. `ggraph:::create_arc()` builds a cubic Bezier whose control
#'   points sit one half chord from each end, turned `strength * pi / 2`
#'   off the chord, so each is `(L / 2) * sin(strength * pi / 2)` clear of
#'   it. A cubic Bezier at `t = 0.5` is `(P0 + 3 P1 + 3 P2 + P3) / 8`, and
#'   the two ends contribute nothing off the chord, so the midpoint bows
#'   `(3 / 4) * sin(strength * pi / 2)` half chords. That is 0.340 at the
#'   default strength of 0.3.
#' * ggarrow. `curveGrob(angle = 90)` lays its control points on a circle,
#'   solving for an origin offset of `(curvature^2 - 1) / (2 * curvature)`
#'   and sweeping `pi - 2 * atan(|offset|)`, which reduces to
#'   `4 * atan(curvature)`. An arc that subtends `theta` has a sagitta of
#'   `tan(theta / 4)` half chords, so the circle bows `curvature` half chords
#'   exactly. The X-spline drawn through those control points falls about
#'   two percent inside that circle, which is the depth
#'   `sample_curved_edge()` models, so the two agree at the same nominal
#'   curvature and the ggarrow conversion is the identity.
#'
#' ggarrow builds its curve at draw time in device space, so the depth it
#' reaches in data units also carries the panel aspect. The figure above is
#' the one drawn where a data unit is as wide as it is tall, which is the
#' only aspect a layout solved in data units can plan for.
#'
#' @param arc_curvature Unsigned curvature the edge geoms draw arcs with,
#'   as the `curvature` option supplies it.
#' @param edge_engine Either `"ggraph"` or `"ggarrow"`.
#' @return Scalar signed curvature for `sample_curved_edge()`.
#' @noRd
engine_trace_curvature <- function(arc_curvature, edge_engine) {
  edge_engine <- match.arg(edge_engine, c("ggraph", "ggarrow"))

  # Drawn bow in half chords, signed the way `sample_curved_edge()` signs
  # one: positive to the right of travel.
  sagitta <- switch(
    edge_engine,
    ggraph = -0.75 * sin(arc_curvature * pi / 2),
    ggarrow = 2 * curve_spline_depth_ratio * arc_curvature
  )

  # Undo the tracer's own depth, `2 * curve_spline_depth_ratio * curvature`
  # half chords.
  sagitta / (2 * curve_spline_depth_ratio)
}

#' Compute overlap-free time-ordered layout
#'
#' Runs the full 4-stage algorithm: longest-path layer assignment, exact
#' within-layer crossing minimization, force-directed Y optimization, and
#' greedy post-correction. Stage 3 runs from two initializations, even
#' spacing and median sweeps, and the geometrically better result is kept.
#' Returns normalized coordinates suitable for ggdag.
#'
#' @param edges_df Data frame with `name` and `to` columns (from `edges2df()`).
#' @param direction Either `"x"` (default, time on x-axis) or `"y"`.
#' @param fixed_layers Optional named numeric vector assigning every node in
#'   `edges_df` to a tier (node name -> tier). When supplied, layer inference
#'   is skipped entirely and the assignment is honored exactly as given;
#'   `fixed_time`, `sort_direction`, `exposure`, `outcome`, and
#'   `adjust_exposure_outcome` take no part. Tiers must be whole non-negative
#'   numbers, and a directed edge that does not point to a strictly later
#'   tier is named in one warning and excluded from the optimization, though
#'   its endpoints still receive coordinates.
#' @param time_points Optional numeric vector mapping tiers to axis
#'   positions, one value per distinct tier in ascending tier order. Only
#'   used with `fixed_layers`; the default positions tiers at 1, 2, 3, and
#'   so on.
#' @param fixed_layers_arg Argument name used in `fixed_layers` error
#'   messages; `time_ordered_coords()` passes `".vars"` so the errors its
#'   layout closures raise name the argument the user actually supplied.
#' @param node_scale Multiplier for the drawn node size, `node_size / 16`
#'   for the default node size of 16. Scales `node_radius` and, through it,
#'   the `min_spacing`, `node_gap`, and clearance defaults below. `layer_gap`
#'   does not scale and positions are normalized by it, so a larger scale
#'   widens the within-layer spread relative to the gap between layers; the
#'   extra room is visible only where both axes are drawn to one scale.
#'   Explicit values for those arguments override the scaled defaults.
#' @param node_radius Node circle radius for overlap detection.
#' @param arc_curvature Curvature the drawn bidirected arcs are modelled at,
#'   read from the `curvature` option once when the layout is computed so the
#'   correction pass and the never-worse guard clear the arcs as the edge
#'   geoms will draw them. The value is unsigned, as the `curvature` option
#'   is; `edge_engine` decides which side of travel it is traced on.
#' @param edge_type The edge type the DAG will be drawn with, read from the
#'   `edge_type` option once when the layout is computed. Under `"arc"` and
#'   `"diagonal"`, directed edges spanning two or more layers are drawn
#'   curved, so the correction pass and the never-worse guard trace them as
#'   the arcs they are drawn with; every other edge type draws them straight
#'   and the chord checks apply unchanged.
#' @param edge_engine The engine the DAG will be drawn with, read from the
#'   `edge_engine` option once when the layout is computed. The engines bow
#'   an arc to opposite sides of the chord and to different depths, so the
#'   engine decides both the side and the depth every stage below traces;
#'   see `engine_trace_curvature()`.
#' @param layer_gap Horizontal distance between layers (internal).
#' @param node_gap Initial vertical spacing between same-layer nodes.
#' @param min_spacing Minimum Y gap enforced between same-layer nodes.
#' @param iterations Force simulation iterations.
#' @param sweeps Barycenter sweep iterations for the ordering stage.
#' @param max_correction_passes Maximum greedy correction iterations.
#' @return A tibble with columns `name`, `x`, `y`.
#' @noRd
compute_time_ordered_layout <- function(
  edges_df,
  direction = "x",
  sort_direction = "right",
  fixed_time = NULL,
  fixed_layers = NULL,
  time_points = NULL,
  fixed_layers_arg = "fixed_layers",
  exposure = character(0),
  outcome = character(0),
  adjust_exposure_outcome = TRUE,
  force_y = TRUE,
  node_scale = 1,
  node_radius = 26 * node_scale,
  arc_curvature = ggdag_option("curvature"),
  edge_type = ggdag_option("edge_type"),
  edge_engine = ggdag_option("edge_engine", "ggraph"),
  layer_gap = 180,
  node_gap = max(85, min_spacing + 13),
  min_spacing = 2 * node_radius + 20,
  iterations = 350L,
  sweeps = 8L,
  max_correction_passes = 50L,
  ...
) {
  edges_df$name <- as.character(edges_df$name)
  edges_df$to <- as.character(edges_df$to)

  # The arc and diagonal edge types draw every directed edge curved, so a
  # spanning edge bows away from its straight chord and the geometry stages
  # must clear the arc as drawn rather than the chord.
  spanning_arcs <- any(edge_type %in% c("arc", "diagonal"))

  # The two engines agree on neither the side nor the depth of a bow, so the
  # curvature every stage below traces with is resolved once, here, from the
  # engine that will draw. No helper carries a side or a depth of its own.
  trace_curvature <- engine_trace_curvature(arc_curvature, edge_engine)

  # Filter out bidirected edges, because only directed edges drive stages 2-4
  directed <- split_edge_types(edges_df)$directed

  if (!is.null(fixed_layers)) {
    # The given tiers replace Stage 1 wholesale: no layer inference runs, no
    # exposure/outcome adjustment applies, and an edge that contradicts the
    # tiers is warned about once and set aside for the stages below.
    layer_assign <- validate_fixed_layers(
      fixed_layers,
      edges_df,
      arg = fixed_layers_arg
    )
    if (
      !is.null(time_points) &&
        length(time_points) != length(unique(layer_assign))
    ) {
      abort(
        c(
          "{.arg time_points} must have one value per time period.",
          "x" = "{.arg time_points} has {length(time_points)} value{?s}, but
                 {.arg {fixed_layers_arg}} holds
                 {length(unique(layer_assign))} time period{?s}."
        ),
        error_class = "ggdag_type_error"
      )
    }
    edges_df <- drop_tier_violations(edges_df, layer_assign)
    directed <- split_edge_types(edges_df)$directed
    fixed_time <- NULL
  } else {
    time_points <- NULL

    # Validate fixed_time
    if (!is.null(fixed_time) && length(fixed_time) > 0) {
      if (
        is.null(names(fixed_time)) ||
          anyNA(names(fixed_time)) ||
          any(names(fixed_time) == "")
      ) {
        abort(
          "{.arg fixed_time} must be a named vector (e.g. {.code c(x = 2, z = 3)})."
        )
      }
      if (
        !is.numeric(fixed_time) ||
          anyNA(fixed_time) ||
          !all(is.finite(fixed_time))
      ) {
        abort(
          "{.arg fixed_time} values must be finite numbers."
        )
      }
      if (any(fixed_time < 1)) {
        abort(
          "{.arg fixed_time} values must be >= 1 (time points are 1-based)."
        )
      }
      # A time point is a layer index, so a fractional pin has no meaning here.
      # Truncating one silently would contradict the promise that a pinned time
      # comes back unchanged, and rounding would guess at the user's intent.
      if (any(fixed_time != round(fixed_time))) {
        fractional <- names(fixed_time)[fixed_time != round(fixed_time)]
        abort(
          c(
            "{.arg fixed_time} values must be whole numbers.",
            "x" = "{.val {fractional}} {?is/are} pinned to a fractional time."
          )
        )
      }
    }

    # Convert user-facing 1-based fixed_time to internal 0-based layers
    internal_fixed_time <- fixed_time
    if (!is.null(internal_fixed_time) && length(internal_fixed_time) > 0) {
      internal_fixed_time <- stats::setNames(
        as.integer(internal_fixed_time) - 1L,
        names(internal_fixed_time)
      )
    }

    # Stage 1: Layer assignment (handles bidirected internally). Resolve the
    # bidirected groups here so the exposure/outcome adjustment below sees the
    # same groups the layering used, including any the layering had to drop.
    groups <- resolve_bidirected_groups(edges_df)
    layer_assign <- longest_path_layers(
      edges_df,
      sort_direction = sort_direction,
      fixed_time = internal_fixed_time,
      groups = groups
    )

    # Exposure/outcome same-layer adjustment
    if (
      isTRUE(adjust_exposure_outcome) &&
        length(exposure) > 0 &&
        length(outcome) > 0
    ) {
      pinned <- if (!is.null(internal_fixed_time)) {
        names(internal_fixed_time)
      } else {
        character(0)
      }

      for (exp_node in exposure) {
        for (out_node in outcome) {
          if (
            !(exp_node %in% names(layer_assign)) ||
              !(out_node %in% names(layer_assign))
          ) {
            next
          }
          if (layer_assign[[exp_node]] == layer_assign[[out_node]]) {
            # Check whether the outcome is pinned, and if so skip with a
            # message
            if (out_node %in% pinned) {
              cli::cli_inform(
                c(
                  "Outcome {.val {out_node}} shares a layer with exposure
{.val {exp_node}}, but was not shifted because it has a
{.arg fixed_time} pin.",
                  "i" = "Remove the pin or adjust it manually to separate them."
                ),
                class = "ggdag_message"
              )
              next
            }
            # Shift the outcome, its descendants, and anything the same-layer
            # bidirected constraint ties to them, all by +1
            shift_nodes <- shift_closure(out_node, directed, groups)
            shift_nodes <- intersect(shift_nodes, names(layer_assign))

            # The exposure travels with the outcome when a bidirected edge ties
            # the two, or when the outcome is an ancestor of the exposure. The
            # shift cannot separate them then, and applying it anyway moves the
            # pair to a later time point for no reason, which shows once
            # `fixed_time` fixes the layers to absolute time points.
            if (exp_node %in% shift_nodes) {
              cli::cli_inform(
                c(
                  "Outcome {.val {out_node}} shares a layer with exposure
{.val {exp_node}}, but was not shifted because the two move together.",
                  "i" = "Separate them with {.arg fixed_time}, or set
{.code adjust_exposure_outcome = FALSE}."
                ),
                class = "ggdag_message"
              )
              next
            }

            movable <- setdiff(shift_nodes, pinned)
            blocked <- intersect(shift_nodes, pinned)

            candidate <- layer_assign
            candidate[movable] <- candidate[movable] + 1L
            # Only the edges the shift touches can change: everything else keeps
            # the layers it already had
            touched <- directed$name %in%
              shift_nodes |
              directed$to %in% shift_nodes
            # An edge the cycle breaking left pointing backwards in time was
            # never going to advance, so it has no say in whether the shift
            # does; every edge of an acyclic DAG advances already.
            forward <- layer_assign[directed$name] < layer_assign[directed$to]
            advances <- all(
              candidate[directed$name[touched & forward]] <
                candidate[directed$to[touched & forward]]
            )
            if (!advances) {
              # Only a pinned member of the shifted set can hold a node back,
              # and moving the rest would draw a cause and its effect at the
              # same time point
              cli::cli_inform(
                c(
                  "Outcome {.val {out_node}} shares a layer with exposure
{.val {exp_node}}, but was not shifted because {.val {blocked}} {?has/have} a
{.arg fixed_time} pin.",
                  "i" = "Remove the pin or adjust it manually to separate them."
                ),
                class = "ggdag_message"
              )
              next
            }
            layer_assign <- candidate
          }
        }
      }
    }
  }

  # Defense in depth: every stage below enumerates layers from 0 upward, so a
  # negative layer would drop its node from the output entirely. Validation
  # rules them out, and this shift is a no-op whenever the minimum is already
  # 0, which is every case that reaches here.
  if (length(layer_assign) > 0 && min(layer_assign) < 0L) {
    layer_assign <- layer_assign - min(layer_assign)
  }

  # Stage 2: Build layer_nodes and barycenter sort
  if (length(layer_assign) == 0L) {
    return(tibble::tibble(name = character(), x = numeric(), y = numeric()))
  }
  max_layer <- max(layer_assign)
  # Each time point's nodes in the order they are assigned, in one pass
  layer_nodes <- unname(split(
    names(layer_assign),
    factor(layer_assign, levels = seq(0, max_layer))
  ))

  if (nrow(directed) > 0) {
    # Same-layer bidirected pairs feed the adjacency penalty, nudging the
    # members of a pair next to each other so their arc stays short
    ordering <- order_layers(
      layer_nodes,
      directed,
      layer_assign,
      sweeps = sweeps,
      bidirected_pairs = split_edge_types(edges_df)$bidirected
    )
    layer_nodes <- ordering$layer_nodes

    # Size guard: stages 3 and 4 spend their time on the pairs of long edges
    # and the nodes those edges pass over, on the arcs they trace, and on
    # every node, so a DAG with too much of that work takes the even spacing
    # below instead of a refinement lasting many seconds
    if (
      isTRUE(force_y) &&
        layout_work(
          directed,
          split_edge_types(edges_df)$bidirected,
          layer_assign,
          spanning_arcs
        ) >
          max_layout_work
    ) {
      option_route <- paste(
        "ggdag_options_set(layout =",
        "time_ordered_coords(force_y = FALSE))"
      )
      cli::cli_inform(
        c(
          "This DAG is too large for the time-ordered layout to refine, so
           nodes are spaced evenly within each time point.",
          "i" = "Set {.code force_y = FALSE} to space them evenly without this
                 message, or, where a call takes no layout arguments, call
                 {.code {option_route}}."
        ),
        class = c("ggdag_layout_size_guard", "ggdag_message")
      )
      force_y <- FALSE
    }

    if (isTRUE(force_y)) {
      # Stages 3 and 4: force-directed Y optimization, then greedy
      # post-correction
      drawn_curvature <- edge_trace_curvature(
        edges_df,
        trace_curvature,
        layer_assign = layer_assign,
        spanning_arcs = spanning_arcs
      )
      drawn_bidirected <- bidirected_rows(edges_df)
      run_geometry <- function(y_init) {
        positions <- force_directed_y(
          layer_nodes,
          layer_assign,
          directed,
          node_radius = node_radius,
          layer_gap = layer_gap,
          node_gap = node_gap,
          min_spacing = min_spacing,
          clearance = node_radius * 2.5 + 12,
          iterations = iterations,
          y_init = y_init
        )
        positions <- greedy_post_correction(
          positions,
          edges_df,
          layer_assign,
          node_radius = node_radius,
          min_spacing = min_spacing,
          max_passes = max_correction_passes,
          check_bidirected = TRUE,
          trace_curvature = trace_curvature,
          spanning_arcs = spanning_arcs
        )
        # The force simulation and the correction answer to the directed
        # edges alone, so they can carry one part of the DAG away from
        # another that only bidirected edges, or nothing, ties to it. Such
        # parts are brought back together, but only as far as the arcs
        # between them allow without crossing more nodes.
        close_separating_bands(
          positions,
          edges_df,
          curvature = drawn_curvature,
          bidirected = drawn_bidirected,
          node_radius = node_radius,
          node_gap = node_gap,
          layer_gap = layer_gap,
          recorrect = function(positions) {
            greedy_post_correction(
              positions,
              edges_df,
              layer_assign,
              node_radius = node_radius,
              min_spacing = min_spacing,
              max_passes = max_correction_passes,
              check_bidirected = TRUE,
              trace_curvature = trace_curvature,
              spanning_arcs = spanning_arcs
            )
          }
        )
      }

      # Never-worse guard: the median initialization untangles most DAGs
      # better than even spacing, but not all of them, so both run and the
      # geometrically better result is kept. Ties keep the even-spacing
      # result.
      #
      # The median start spaces each layer half again as wide as the layout
      # will. The force stage pulls the nodes together from there, and a
      # looser start leaves it room to untangle edges that a start packed at
      # the final spacing holds in place. On generated DAGs this factor drew
      # fewer crossings than a start at the final spacing, and kept the
      # layout more compact than factors of two or three.
      even_result <- run_geometry(NULL)
      median_result <- run_geometry(
        median_y_init(ordering$augmented, node_gap = 1.5 * node_gap)
      )
      # Both the comparison and the symmetry override below read the
      # crossings of the two candidates, which are counted once
      even_coords <- position_coords(even_result)
      median_coords <- position_coords(median_result)
      crossings <- c(
        count_edge_crossings(even_coords, edges_df),
        count_edge_crossings(median_coords, edges_df)
      )
      positions <- better_positions(
        even_result,
        median_result,
        edges_df,
        node_radius,
        trace_curvature = trace_curvature,
        layer_assign = layer_assign,
        spanning_arcs = spanning_arcs,
        crossings = crossings
      )

      # Symmetry override: a mirror-symmetric DAG reads best drawn as a
      # symmetric figure, so the even-spacing candidate is kept over a
      # median candidate that untangles one or two more crossings, provided
      # the even candidate is itself mirror-symmetric and free of
      # straight-line node-edge overlaps. A median win with no crossing
      # advantage, on overlaps or stress alone, stands: overriding it would
      # trade real clearance for symmetry the crossings never paid for.
      if (!identical(positions, even_result)) {
        crossing_gap <- crossings[[1]] - crossings[[2]]
        if (
          (crossing_gap == 1L || crossing_gap == 2L) &&
            count_node_edge_overlaps(even_coords, edges_df, node_radius) ==
              0L &&
            mirror_symmetric_positions(even_result)
        ) {
          positions <- even_result
        }
      }
    } else {
      # Skip force simulation and space nodes evenly within each layer
      all_nodes <- unlist(layer_nodes)
      x_pos <- stats::setNames(numeric(length(all_nodes)), all_nodes)
      y_pos <- stats::setNames(numeric(length(all_nodes)), all_nodes)
      max_layer_size <- max(lengths(layer_nodes))
      for (i in seq_along(layer_nodes)) {
        nodes <- layer_nodes[[i]]
        n <- length(nodes)
        offset <- (max_layer_size - n) * node_gap / 2
        for (j in seq_along(nodes)) {
          x_pos[[nodes[j]]] <- (i - 1L) * layer_gap
          y_pos[[nodes[j]]] <- offset + (j - 1) * node_gap
        }
      }
      positions <- list(x = x_pos, y = y_pos)
    }
  } else {
    # With no edges, just assign positions by layer
    all_nodes <- unlist(layer_nodes)
    x_pos <- stats::setNames(numeric(length(all_nodes)), all_nodes)
    y_pos <- stats::setNames(numeric(length(all_nodes)), all_nodes)
    for (i in seq_along(layer_nodes)) {
      for (j in seq_along(layer_nodes[[i]])) {
        x_pos[[layer_nodes[[i]][j]]] <- (i - 1) * layer_gap
        y_pos[[layer_nodes[[i]][j]]] <- (j - 1) * node_gap
      }
    }
    positions <- list(x = x_pos, y = y_pos)
  }

  # Normalize: x → integer layer indices (1, 2, 3, ...)
  # y → centered, divided by the same uniform scale as x
  coords <- normalize_positions(
    positions,
    layer_assign,
    direction,
    fixed_time = fixed_time,
    time_points = time_points,
    layer_gap = layer_gap
  )

  if (!is.null(fixed_layers)) {
    coords <- prefer_spread_grid(
      coords,
      layer_assign,
      edges_df,
      node_radius,
      time_points = time_points,
      direction = direction,
      layer_gap = layer_gap,
      curvature = edge_trace_curvature(
        edges_df,
        trace_curvature,
        layer_assign = layer_assign,
        spanning_arcs = spanning_arcs
      )
    )
  }

  coords
}

#' Per-edge curvature for tracing edges as they are drawn
#'
#' Builds the curvature vector the scoring helpers trace each edge with:
#' bidirected rows carry the curvature the edge layers draw them with, and,
#' when `spanning_arcs` is `TRUE`, so do directed rows spanning two or more
#' layers. Every other row is straight.
#'
#' @param edges_df Data frame with `name` and `to` columns; a `direction`
#'   column marks the bidirected rows.
#' @param trace_curvature Signed curvature the drawn arcs are traced at, in
#'   `sample_curved_edge()`'s convention: positive bows to the right of
#'   travel. `compute_time_ordered_layout()` resolves the sign from the edge
#'   engine, so this function applies none of its own.
#' @param layer_assign Named integer vector (node -> 0-based layer);
#'   required to find spanning rows when `spanning_arcs` is `TRUE`.
#' @param spanning_arcs If `TRUE`, trace spanning directed rows as arcs.
#' @return Numeric vector with one curvature per row of `edges_df`.
#' @noRd
edge_trace_curvature <- function(
  edges_df,
  trace_curvature,
  layer_assign = NULL,
  spanning_arcs = FALSE
) {
  curvature <- rep(0, nrow(edges_df))

  if ("direction" %in% names(edges_df)) {
    bidirected <- !is.na(edges_df$to) &
      !is.na(edges_df$direction) &
      edges_df$direction == "<->"
  } else {
    bidirected <- rep(FALSE, nrow(edges_df))
  }
  curvature[bidirected] <- trace_curvature

  if (isTRUE(spanning_arcs) && !is.null(layer_assign)) {
    directed <- !is.na(edges_df$to) & !bidirected
    spans <- directed
    spans[directed] <- abs(
      layer_assign[edges_df$to[directed]] -
        layer_assign[edges_df$name[directed]]
    ) >=
      2
    curvature[spans] <- trace_curvature
  }

  curvature
}

#' Test whether a position set is mirror-symmetric about its mid-x
#'
#' `TRUE` when reflecting the layout about the vertical line through its
#' horizontal center maps the node set onto itself: every node has a
#' partner, possibly itself, at the mirrored x with the same y, within
#' `tol` internal pixels.
#'
#' @param positions List with `$x` and `$y` (named numeric vectors).
#' @param tol Matching tolerance in internal pixels.
#' @return `TRUE` or `FALSE`.
#' @noRd
mirror_symmetric_positions <- function(positions, tol = 1) {
  x <- positions$x
  y <- positions$y[names(x)]
  mirrored_x <- max(x) + min(x) - x
  used <- rep(FALSE, length(x))
  for (i in seq_along(x)) {
    j <- which(!used & abs(x - mirrored_x[i]) < tol & abs(y - y[i]) < tol)
    if (length(j) == 0) {
      return(FALSE)
    }
    used[j[1]] <- TRUE
  }
  TRUE
}

#' The coordinates the scoring helpers read from a position list
#'
#' @param positions List with `$x` and `$y` (named numeric vectors, in the
#'   same order).
#' @return Data frame with columns `name`, `x`, and `y`.
#' @noRd
position_coords <- function(positions) {
  data.frame(
    name = names(positions$x),
    x = unname(positions$x),
    y = unname(positions$y),
    stringsAsFactors = FALSE
  )
}

#' Choose the better of two candidate position sets
#'
#' Compares two stage 3/4 results computed on the same internal coordinate
#' scale: fewer straight-line edge crossings wins, then fewer node-edge
#' overlaps, then lower stress. Ties keep the first candidate, and two
#' stresses within floating-point noise of each other tie: the candidates of
#' a symmetric DAG are often mirror images, whose stress differs only in the
#' last bits of the sum, so the even-spacing candidate is kept for them
#' rather than whichever mirror image the rounding favours. The overlap
#' count traces bidirected rows as the arcs they are drawn with, so a
#' candidate whose arcs clear the nodes beats one whose arcs pass through
#' them even when the straight-line criteria tie.
#'
#' @param a,b Position lists with `$x` and `$y` (named numeric vectors).
#' @param edges_df Data frame with `name` and `to` columns; a `direction`
#'   column marks the bidirected rows traced as arcs.
#' @param node_radius Radius of each node circle.
#' @param trace_curvature Signed curvature the drawn arcs are traced at, in
#'   `sample_curved_edge()`'s convention: positive bows to the right of
#'   travel. `compute_time_ordered_layout()` resolves the sign from the edge
#'   engine, so this function applies none of its own.
#' @param layer_assign Named integer vector (node -> 0-based layer), used
#'   with `spanning_arcs` to find the directed edges that span layers.
#' @param spanning_arcs If `TRUE`, directed edges spanning two or more
#'   layers are scored as the arcs the `arc` and `diagonal` edge types draw
#'   them with rather than as straight chords.
#' @param crossings Optional integer vector of the edge crossings of `a`
#'   and `b`, as `count_edge_crossings()` counts them, for a caller that
#'   counted them already. `NULL` counts them here.
#' @return Either `a` or `b`.
#' @noRd
better_positions <- function(
  a,
  b,
  edges_df,
  node_radius,
  trace_curvature,
  layer_assign = NULL,
  spanning_arcs = FALSE,
  crossings = NULL
) {
  curvature <- edge_trace_curvature(
    edges_df,
    trace_curvature,
    layer_assign = layer_assign,
    spanning_arcs = spanning_arcs
  )

  score <- function(positions, crossing_count) {
    coords <- position_coords(positions)
    c(
      crossing_count %||% count_edge_crossings(coords, edges_df),
      count_node_edge_overlaps(
        coords,
        edges_df,
        node_radius,
        curvature = curvature
      ),
      layout_stress(coords, edges_df)
    )
  }

  score_a <- score(a, crossings[1])
  score_b <- score(b, crossings[2])
  for (i in seq_along(score_a)) {
    tol <- 1e-9 * max(abs(score_a[[i]]), abs(score_b[[i]]))
    if (score_b[[i]] < score_a[[i]] - tol) {
      return(b)
    }
    if (score_a[[i]] < score_b[[i]] - tol) {
      return(a)
    }
  }
  a
}

#' Axis positions for the layers of a layout
#'
#' One position on the time axis per occupied layer, named by layer index.
#' `time_points` gives them explicitly; otherwise `fixed_time` keeps the
#' user's 1-based time points (internal 0-based plus one) and the plain case
#' numbers the layers from one in ascending order.
#'
#' @param layer_assign Named integer vector (node -> 0-based layer).
#' @param time_points Optional numeric vector of axis positions, one per
#'   distinct layer in ascending layer order; takes precedence over
#'   `fixed_time`.
#' @param fixed_time Named vector of user pins, or `NULL`.
#' @return An integer or numeric vector of axis positions, named by layer
#'   index.
#' @noRd
layer_axis_points <- function(
  layer_assign,
  time_points = NULL,
  fixed_time = NULL
) {
  unique_layers <- sort(unique(layer_assign))
  positions <- if (!is.null(time_points) && length(time_points) > 0) {
    as.numeric(time_points)
  } else if (!is.null(fixed_time) && length(fixed_time) > 0) {
    unique_layers + 1L
  } else {
    seq_along(unique_layers)
  }

  stats::setNames(positions, as.character(unique_layers))
}

#' Normalize pixel-space positions to ggdag-friendly coordinates
#'
#' @param positions List with `$x` and `$y` (named numeric vectors).
#' @param layer_assign Named integer vector (node -> 0-based layer).
#' @param direction `"x"` or `"y"`; `"y"` swaps the axes.
#' @param fixed_time Named vector of user pins; its presence switches the
#'   layer-to-x mapping to preserve the pinned 1-based time points.
#' @param time_points Optional numeric vector of axis positions, one per
#'   distinct layer in ascending layer order; used verbatim as the layer-to-x
#'   mapping and taking precedence over `fixed_time`.
#' @param layer_gap Horizontal pixel distance between layers. Both axes are
#'   divided by this one scale, so internal geometry (spacing, clearances,
#'   the bow of arc edges) survives into data space undistorted.
#' @return A tibble with `name`, `x`, `y`.
#' @noRd
normalize_positions <- function(
  positions,
  layer_assign,
  direction = "x",
  fixed_time = NULL,
  time_points = NULL,
  layer_gap = 180
) {
  node_names <- names(positions$x)

  # x: one axis position per layer, so pinned nodes keep the time point they
  # were given and the plain case numbers the layers from one
  layer_map <- layer_axis_points(layer_assign, time_points, fixed_time)
  norm_x <- vapply(
    node_names,
    function(n) {
      layer_map[[as.character(layer_assign[[n]])]]
    },
    numeric(1)
  )

  # y: center the whole graph at y = 0, then divide by the layer gap, the
  # same uniform scale that maps one internal layer to one x unit. A single
  # isotropic scale keeps the solved geometry intact in data space, so a
  # clearance or an arc bow measured internally means the same thing after
  # normalization.
  norm_y <- positions$y - mean(positions$y)
  norm_y <- norm_y / layer_gap

  if (direction == "y") {
    tibble::tibble(name = node_names, x = unname(norm_y), y = unname(norm_x))
  } else {
    tibble::tibble(name = node_names, x = unname(norm_x), y = unname(norm_y))
  }
}
