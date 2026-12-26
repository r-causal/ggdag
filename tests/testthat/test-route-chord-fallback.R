# A routed edge that cannot be kept clear of the nodes and is drawn deeper
# into a node than its straight chord passes into any is drawn as that chord.

# A random DAG of `n` nodes and `ratio * n` edges, the edges joining nodes
# close in index more often than distant ones, drawn from `seed` without
# touching the session's random numbers.
fallback_random_dag <- function(n, seed, ratio = 1.5) {
  nodes <- sprintf("v%02d", seq_len(n))
  pairs <- t(utils::combn(n, 2))
  w <- 1 / (pairs[, 2] - pairs[, 1])^1.5
  pick <- withr::with_seed(
    seed,
    pairs[
      sample(nrow(pairs), min(round(ratio * n), nrow(pairs)), prob = w),
      ,
      drop = FALSE
    ]
  )
  edges <- paste(
    sprintf("%s -> %s", nodes[pick[, 1]], nodes[pick[, 2]]),
    collapse = "; "
  )
  dagitty::dagitty(paste0(
    "dag { ",
    paste(nodes, collapse = " "),
    " ; ",
    edges,
    " }"
  ))
}

# How far a polyline passes inside every node of `nodes` but `ends`, in mm:
# inside the disc of a circle, by its radius less the polyline's distance
# from the centre, and inside a square, by the depth of
# `segment_square_depth()` within its half side `face`. A depth is negative,
# or `-Inf` for a square, where the polyline stays out.
fallback_node_depths <- function(nodes, ends, x, y) {
  others <- setdiff(seq_len(nrow(nodes)), ends)
  n <- length(x)
  vapply(
    others,
    \(k) {
      if (isTRUE(nodes$square[[k]])) {
        max(segment_square_depth(
          x[-n],
          y[-n],
          x[-1],
          y[-1],
          nodes$x[[k]],
          nodes$y[[k]],
          nodes$face[[k]]
        ))
      } else {
        nodes$r[[k]] -
          min(point_segment_distance(
            nodes$x[[k]],
            nodes$y[[k]],
            x[-n],
            y[-n],
            x[-1],
            y[-1]
          ))
      }
    },
    numeric(1)
  )
}

# What the router returns for `call`, with each edge's deepest pass into a
# node other than its ends along its drawn path, along the path the router
# finds without the fallback, and along its chord. `raw` is the router's
# answer without the fallback.
fallback_depths <- function(call) {
  res <- do.call(route_edges_mm, call)
  raw_call <- call
  raw_call$opts$chord_fallback <- FALSE
  raw <- do.call(route_edges_mm, raw_call)
  nodes <- call$nodes
  from <- match(call$edges$from, nodes$name)
  to <- match(call$edges$to, nodes$name)
  depth <- function(e, x, y) {
    max(fallback_node_depths(nodes, c(from[[e]], to[[e]]), x, y), -Inf)
  }
  edges <- seq_len(nrow(call$edges))
  path_depth <- function(paths) {
    vapply(edges, \(e) depth(e, paths[[e]]$x, paths[[e]]$y), numeric(1))
  }
  list(
    call = call,
    res = res,
    raw = raw,
    from = from,
    to = to,
    route_depth = path_depth(res$paths),
    raw_depth = path_depth(raw$paths),
    chord_depth = vapply(
      edges,
      \(e) {
        depth(e, nodes$x[c(from[[e]], to[[e]])], nodes$y[c(from[[e]], to[[e]])])
      },
      numeric(1)
    )
  )
}

# What the router draws for the routed layer of a random DAG at the package
# defaults on a 7 by 5 inch device, with the depths of `fallback_depths()`.
fallback_scene <- function(n, seed, route) {
  p <- withr::with_options(
    list(ggdag.edge_engine = "ggarrow", ggdag.edge_route = route),
    ggdag(tidy_dagitty(fallback_random_dag(n, seed)))
  )
  fallback_depths(routed_router_inputs(p, 7, 5)[[1]])
}

# For each edge `plot` would draw as its chord whatever the length the arrow
# layer leaves of it, on a device `width` by `height` inches: the length the
# layer leaves between its two cuts (`left`), the shortest it may be drawn
# (`need`), and whether it is drawn as the chord (`chord`). The plot is drawn
# three ways, as it stands, with every chord the fallback would draw kept
# whatever its length, and with none, and the edges whose drawn paths differ
# between the last two are the ones read, in every routed grob.
fallback_cut_decisions <- function(plot, width, height) {
  quiet <- function(expr) {
    withCallingHandlers(
      expr,
      ggdag_label_unresolved_warning = function(cnd) rlang::cnd_muffle(cnd)
    )
  }
  calls <- quiet(routed_router_inputs(plot, width, height))
  need <- unique(vapply(
    calls,
    \(call) max(3, call$opts$head_reach + call$opts$fins_reach),
    numeric(1)
  ))
  stopifnot(length(need) == 1)
  drawings <- function(cut_length = NULL) {
    if (is.null(cut_length)) {
      return(quiet(routed_arrow_drawings(plot, width, height)))
    }
    testthat::with_mocked_bindings(
      quiet(routed_arrow_drawings(plot, width, height)),
      chord_cut_length = cut_length
    )
  }
  drawn <- drawings()
  every <- drawings(function(chord, cap, square) Inf)
  none <- drawings(function(chord, cap, square) -Inf)
  same_path <- function(a, b) {
    length(a$x) == length(b$x) &&
      max(abs(a$x - b$x), abs(a$y - b$y)) < 1e-9
  }
  rows <- list()
  for (g in seq_along(every)) {
    n <- length(every[[g]]$paths)
    fins <- rep_len(every[[g]]$fins, n)
    head <- rep_len(every[[g]]$head, n)
    for (k in seq_len(n)) {
      chord <- every[[g]]$paths[[k]]
      if (same_path(chord, none[[g]]$paths[[k]])) {
        next
      }
      rows[[length(rows) + 1]] <- data.frame(
        grob = g,
        edge = k,
        points = length(chord$x),
        left = sqrt(diff(chord$x)^2 + diff(chord$y)^2) - fins[[k]] - head[[k]],
        need = need,
        chord = same_path(drawn[[g]]$paths[[k]], chord)
      )
    }
  }
  do.call(rbind, rows)
}

# Every decision of `fallback_cut_decisions()` follows the length the layer
# leaves of the chord, and the number of chords that length allows.
expect_fallback_cuts <- function(decisions, label) {
  for (i in seq_len(nrow(decisions))) {
    row <- decisions[i, ]
    expect_identical(row$points, 2L, label = label)
    expect_identical(
      row$chord,
      row$left >= row$need,
      label = sprintf(
        "%s: the edge drawn %s by grob %s, whose chord the layer cuts to %.2f mm",
        label,
        row$edge,
        row$grob,
        row$left
      )
    )
  }
  sum(decisions$left >= decisions$need)
}

# The random DAG of `n` nodes from `seed` drawn by two orthogonal routed
# layers of one scene, each drawing half the edges with the arguments `...`,
# at square nodes, with automatic labels where `labels` is set.
fallback_two_layer_plot <- function(n, seed, ..., labels = FALSE) {
  half <- function(keep) {
    function(x) dplyr::filter(x, .data$direction == "->", .data$half == keep)
  }
  tdy <- dplyr::mutate(
    tidy_dagitty(fallback_random_dag(n, seed)),
    half = (as.integer(factor(paste(name, to))) %% 2) == 0
  )
  layer <- function(keep) {
    geom_dag_routed_arrows(
      data_directed = half(keep),
      route = "orthogonal",
      ...
    )
  }
  plot <- ggplot2::ggplot(tdy, aes_dag()) +
    layer(TRUE) +
    layer(FALSE) +
    geom_dag_point(shape = 22, size = 16)
  if (labels) {
    plot + geom_dag_text_auto(colour = "black", size = 3)
  } else {
    plot + geom_dag_text()
  }
}

# The scenes the routing survey draws: 12, 16, and 20 nodes from the first
# five seeds, and for spline routing two 30 node scenes whose routes went
# into a node their chords clear.
fallback_survey <- rbind(
  expand.grid(
    n = c(12, 16, 20),
    seed = 1:5,
    route = c("spline", "orthogonal"),
    stringsAsFactors = FALSE
  ),
  data.frame(n = 30, seed = c(4, 5), route = "spline")
)

test_that("no routed edge is drawn deeper into a node than its chord", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  withr::local_options(
    ggdag.edge_cap = NULL,
    ggdag.node_size = NULL,
    ggdag.edge_route = NULL
  )

  # Where the gaps between layers are too narrow for a stub, the orthogonal
  # router places its runs anyway and draws them through the nodes beside
  # the gap, and a spline that cannot find a clear bow can be drawn through
  # a node too. Of those, the edges whose straight chord passes less deep
  # into every node are drawn as that chord: in these scenes 31 orthogonal
  # routes and 3 spline routes went into a node their chords pass by or go
  # less deep into. A path that only grazes a node, by 0.05 mm or less, is
  # not read as entering it.
  fallbacks <- c(spline = 0, orthogonal = 0)
  for (i in seq_len(nrow(fallback_survey))) {
    row <- fallback_survey[i, ]
    label <- sprintf(
      "%s routing of %d nodes, seed %d",
      row$route,
      row$n,
      row$seed
    )
    scene <- fallback_scene(row$n, row$seed, row$route)
    meta <- scene$res$meta
    worse <- scene$route_depth > 0.05 &
      scene$chord_depth < scene$route_depth - 1e-4
    expect_equal(
      meta$edge[worse],
      character(),
      label = paste(
        "the edges drawn deeper into a node than their chord in",
        label
      )
    )

    # an edge drawn as its chord is one whose route lost its clearance and
    # went deeper into a node than the chord does, it runs from centre to
    # centre, and it says so
    fb <- which(meta$chord_fallback)
    expect_true(!any(meta$routed[fb]), label = label)
    expect_true(all(meta$mode[fb] == "straight"), label = label)
    expect_true(all(meta$n_waypoints[fb] == 0L), label = label)
    expect_false(any(scene$raw$meta$clearance_ok[fb]), label = label)
    nodes <- scene$call$nodes
    for (e in fb) {
      expect_equal(
        scene$res$paths[[e]],
        data.frame(
          x = nodes$x[c(scene$from[[e]], scene$to[[e]])],
          y = nodes$y[c(scene$from[[e]], scene$to[[e]])]
        ),
        ignore_attr = TRUE,
        label = paste(meta$edge[[e]], "in", label)
      )
      expect_gt(scene$raw_depth[[e]], 0.05)
      expect_lte(scene$chord_depth[[e]], scene$raw_depth[[e]] - 0.05)
      # the chord keeps its clearance where it passes every other disc by
      # its radius and margin, to within the router's verifying tolerance
      ends <- c(scene$from[[e]], scene$to[[e]])
      others <- setdiff(seq_len(nrow(nodes)), ends)
      clear <- all(
        vapply(
          others,
          \(k) {
            point_segment_distance(
              nodes$x[[k]],
              nodes$y[[k]],
              nodes$x[[ends[[1]]]],
              nodes$y[[ends[[1]]]],
              nodes$x[[ends[[2]]]],
              nodes$y[[ends[[2]]]]
            )
          },
          numeric(1)
        ) >=
          nodes$r[others] + scene$call$opts$m - scene$call$opts$verify_tol
      )
      expect_identical(
        meta$clearance_ok[[e]],
        clear,
        label = paste("the clearance of", meta$edge[[e]], "in", label)
      )
      # and it is drawn at least 3 mm long once cut back by its caps
      expect_gte(
        sqrt(sum(diff(nodes$x[ends])^2 + diff(nodes$y[ends])^2)) -
          sum(nodes$cap[ends]),
        3
      )
    }
    if (row$route == "orthogonal" && length(fb) > 0) {
      # the arrow layer cuts a chord back by each end's own cap
      expect_equal(
        meta$resect_head[fb],
        nodes$cap[scene$to[fb]],
        label = label
      )
      expect_equal(
        meta$resect_fins[fb],
        nodes$cap[scene$from[fb]],
        label = label
      )
    }
    fallbacks[[row$route]] <- fallbacks[[row$route]] + length(fb)
  }
  expect_equal(fallbacks, c(spline = 3, orthogonal = 31))
})

test_that("the chord replaces only the routes that went deeper into a node", {
  skip_if_slow()
  skip_if_not_installed("ragg")
  withr::local_options(
    ggdag.edge_cap = NULL,
    ggdag.node_size = NULL,
    ggdag.edge_route = NULL
  )

  # The arrow layer and the label engine ask the router for the fallback.
  # Asked without it, the router returns every route as it found it, and the
  # two answers differ only at the edges drawn as their chords.
  scene <- fallback_scene(12, 2, "orthogonal")
  call <- scene$call
  expect_true(call$opts$chord_fallback)
  call$opts$chord_fallback <- FALSE
  raw <- do.call(route_edges_mm, call)
  fb <- scene$res$meta$chord_fallback
  expect_equal(sum(fb), 1)
  expect_null(raw$meta$chord_fallback)
  expect_false(raw$meta$clearance_ok[fb])
  expect_true(raw$meta$routed[fb])
  expect_identical(scene$res$paths[!fb], raw$paths[!fb])
  keep <- setdiff(names(raw$meta), "chord_fallback")
  expect_identical(
    scene$res$meta[!fb, keep, drop = FALSE],
    raw$meta[!fb, keep, drop = FALSE]
  )
  expect_identical(scene$res$ortho, raw$ortho)

  # with a cap of its own at each node, the chord is cut back by the cap of
  # the node at each end, and it keeps its clearance, since it passes every
  # other disc by more than its radius and margin
  call$opts$chord_fallback <- TRUE
  call$nodes$cap <- 6 + 0.5 * seq_len(nrow(call$nodes))
  res <- do.call(route_edges_mm, call)
  fb <- which(res$meta$chord_fallback)
  expect_length(fb, 1)
  expect_equal(res$meta$resect_head[fb], call$nodes$cap[scene$to[fb]])
  expect_equal(res$meta$resect_fins[fb], call$nodes$cap[scene$from[fb]])
  expect_false(isTRUE(all.equal(
    res$meta$resect_head[fb],
    res$meta$resect_fins[fb]
  )))
  expect_true(res$meta$clearance_ok[fb])
})

test_that("a chord too short for the ornaments the layer draws keeps the route", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  withr::local_options(
    ggdag.edge_cap = NULL,
    ggdag.node_size = NULL,
    ggdag.edge_route = NULL
  )

  # The spline routing of 30 nodes from seed 5 draws one edge as its chord,
  # which is about 4 mm long once cut back by its two caps. The arrowhead
  # the layer draws reaches 1.76 mm, so the chord holds it and a shaft. Fins
  # that reach the rest of the chord and a millimetre more leave it no room,
  # so the edge keeps the route the router found, and the other edges are
  # routed as before.
  scene <- fallback_scene(30, 5, "spline")
  call <- scene$call
  nodes <- call$nodes
  fb <- which(scene$res$meta$chord_fallback)
  expect_length(fb, 1)
  ends <- c(scene$from[[fb]], scene$to[[fb]])
  drawn <- sqrt(diff(nodes$x[ends])^2 + diff(nodes$y[ends])^2) -
    sum(nodes$cap[ends])
  expect_gt(drawn, 3)
  expect_lt(call$opts$head_reach + call$opts$fins_reach, 3)

  call$opts$fins_reach <- drawn - call$opts$head_reach + 1
  res <- do.call(route_edges_mm, call)
  expect_false(any(res$meta$chord_fallback))
  expect_identical(res$paths[[fb]], scene$raw$paths[[fb]])
  expect_identical(res$paths[-fb], scene$res$paths[-fb])
})

test_that("every chord drawn at a square node keeps its shaft once cut back", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  withr::local_options(
    ggdag.edge_cap = NULL,
    ggdag.node_size = NULL,
    ggdag.edge_route = NULL
  )

  # Each chord a crowded scene of squares draws is cut back at a square end
  # where it crosses the square of half side `cap`, as the arrow layer cuts
  # it, and still holds the larger of 3 mm and the ornaments' reach. These
  # scenes drew chords cut to nothing when the ends were cut as circles,
  # among them the 18-node ggdag_adjust() plot of seed 41, whose v14 -> v18
  # read 3.51 mm though the layer left -1.37 mm of it
  adjust <- function(n, seed) {
    \(tdy) {
      ggdag_adjust(
        tdy,
        var = sprintf("v%02d", seq(2, n, by = 2)),
        collider_lines = FALSE
      )
    }
  }
  squares <- function(size) {
    \(tdy) {
      ggplot2::ggplot(tdy, aes_dag()) +
        geom_dag_edges() +
        geom_dag_point(shape = 22, size = size) +
        geom_dag_text()
    }
  }
  scenes <- list(
    list(18, 41, "orthogonal", adjust(18, 41), 5, 3.5),
    list(18, 47, "spline", adjust(18, 47), 5, 3.5),
    list(18, 42, "orthogonal", squares(16), 4, 3),
    list(18, 42, "spline", squares(20), 5, 3.5),
    list(14, 43, "orthogonal", squares(16), 4, 3)
  )
  for (scene in scenes) {
    label <- paste(scene[[3]], scene[[1]], "nodes from seed", scene[[2]])
    call <- withr::with_options(
      list(ggdag.edge_engine = "ggarrow", ggdag.edge_route = scene[[3]]),
      routed_router_inputs(
        scene[[4]](tidy_dagitty(fallback_random_dag(scene[[1]], scene[[2]]))),
        scene[[5]],
        scene[[6]]
      )[[1]]
    )
    nodes <- call$nodes
    expect_true(any(nodes$square %in% TRUE), label = label)
    res <- do.call(route_edges_mm, call)
    from <- match(call$edges$from, nodes$name)
    to <- match(call$edges$to, nodes$name)
    reach <- call$opts$head_reach + call$opts$fins_reach
    for (e in which(res$meta$chord_fallback)) {
      ends <- c(from[[e]], to[[e]])
      x <- nodes$x[ends]
      y <- nodes$y[ends]
      cut <- vapply(
        1:2,
        \(i) {
          end <- ends[[i]]
          cap <- nodes$cap[[end]]
          if (!isTRUE(nodes$square[[end]])) {
            return(cap)
          }
          along <- if (i == 1) 2:1 else 1:2
          square_end_resect(x[along], y[along], x[[i]], y[[i]], cap)
        },
        numeric(1)
      )
      drawn <- sqrt(diff(x)^2 + diff(y)^2) - sum(cut)
      expect_gte(drawn, max(3, reach) - 1e-9, label = label)
    }
  }
})

test_that("the README's adjustment sets draw w1 -> z1 and z2 -> y as their chords", {
  skip_if_slow()
  skip_if_not_installed("ragg")
  withr::local_options(
    ggdag.edge_cap = NULL,
    ggdag.node_size = NULL,
    ggdag.edge_route = NULL
  )

  # The router names a node by its coordinates, and the README's nodes keep
  # the order of their coordinates on the page, so each is named by its
  # place in that order.
  coords <- unique(
    pull_dag_data(tidy_dagitty(readme_time_ordered_dag()))[, c(
      "name",
      "x",
      "y"
    )]
  )
  coords <- coords[order(coords$x, coords$y), ]
  edge_names <- function(scene) {
    nodes <- scene$call$nodes
    name <- character(nrow(nodes))
    name[order(nodes$x, nodes$y)] <- coords$name
    paste(name[scene$from], "->", name[scene$to])
  }

  # The gaps between the README's layers are too narrow for the orthogonal
  # runs of `w1 -> z1` and `z2 -> y`, which the router draws 4.5 mm into `v`
  # and `x`. Their chords pass `v` and `x` by, or pass less deep inside them
  # where `v` is adjusted for and drawn as a square or the device is
  # smaller, so both are drawn as their chords in every set, as are the
  # other routes drawn deeper into a node than their chords, and no edge
  # drawn as routed enters a node. At 7 by 5 inches the chord of `w1 -> z1`
  # passes inside `v` in the set that adjusts for `v` and draws it as a
  # square, in each of that panel's routed layers, and at 6 by 5 inches
  # both chords pass inside `v` and `x` in every layer of every set.
  chords_inside <- c("7x5" = 4, "6x5" = 24)
  for (device in list(c(7, 5), c(6, 5))) {
    size <- paste(device, collapse = "x")
    inside <- 0
    for (call in routed_router_inputs(
      readme_orthogonal_plot(),
      device[1],
      device[2]
    )) {
      scene <- fallback_depths(call)
      edges <- edge_names(scene)
      through <- edges[
        scene$raw_depth > 0.05 & scene$chord_depth < scene$raw_depth
      ]
      expect_contains(through, c("w1 -> z1", "z2 -> y"))
      fb <- scene$res$meta$chord_fallback
      expect_setequal(edges[fb], through)
      expect_equal(
        edges[scene$route_depth > 0.05 & !fb],
        character(),
        label = paste("the routed edges drawn into a node at", size)
      )
      inside <- inside + sum(fb & scene$chord_depth > 0.05)
    }
    expect_equal(inside, chords_inside[[size]], label = size)
  }
})

test_that("a node's depth is measured within the square it is drawn as", {
  # a square of half side 6 and the disc of radius 6 about the origin, each
  # with the radius of a square's corner
  nodes <- data.frame(
    x = 0,
    y = 0,
    r = 6 * sqrt(2),
    face = 6,
    square = c(TRUE, FALSE)
  )
  nodes$r[[2]] <- 6
  depth <- function(x, y) polyline_node_depths(cbind(x, y), nodes, 1:2)

  # a line half a millimetre past a side stays out of both
  expect_equal(depth(c(6.5, 6.5), c(-10, 10)), c(-0.5, -0.5))
  # a diagonal passes deeper into the square's corner than into the disc
  expect_equal(depth(c(-10, 12), c(12, -10)), c(5, 6 - sqrt(2)))
  # along a polyline, the deepest pass of its segments
  expect_equal(depth(c(-10, 2, 2), c(3, 3, -10)), c(4, 4))
  # a segment parallel to the diagonal comes nearest the square's centre
  # where it crosses the other diagonal, at (1, -1)
  expect_equal(depth(c(-10, 12), c(-12, 10)), c(5, 6 - sqrt(2)))
})

test_that("a polyline's least distance along the farther axis is exact", {
  # The farther of the two axis distances from a point to a segment, sampled
  # finely along it, is never below the least the measure finds, and comes
  # within the sampling step of it.
  far_sampled <- function(P, ox, oy) {
    t <- seq(0, 1, length.out = 20001)
    min(vapply(
      seq_len(nrow(P) - 1),
      \(i) {
        x <- P[i, 1] + (P[i + 1, 1] - P[i, 1]) * t - ox
        y <- P[i, 2] + (P[i + 1, 2] - P[i, 2]) * t - oy
        min(pmax(abs(x), abs(y)))
      },
      numeric(1)
    ))
  }
  withr::with_seed(11, {
    for (i in 1:60) {
      P <- matrix(round(stats::runif(2 * sample(2:4, 1), -10, 10), 1), ncol = 2)
      o <- round(stats::runif(2, -5, 5), 1)
      found <- polyline_min_chebyshev(P, o[[1]], o[[2]])
      sampled <- far_sampled(P, o[[1]], o[[2]])
      expect_lte(found, sampled + 1e-12)
      expect_gte(found, sampled - 2e-3)
    }
  })
  # a segment parallel to an axis, and one parallel to each diagonal
  P <- rbind(c(-10, 4), c(10, 4))
  expect_equal(polyline_min_chebyshev(P, 0, 0), 4)
  P <- rbind(c(-10, -12), c(12, 10))
  expect_equal(polyline_min_chebyshev(P, 0, 0), 1)
  P <- rbind(c(-10, 12), c(12, -10))
  expect_equal(polyline_min_chebyshev(P, 0, 0), 1)
})

test_that("a route is drawn as its chord only where the chord passes less deep", {
  # `m` stands 3 mm off the chord from `a` to `c`, so the chord passes 3 mm
  # inside it, whether it is a disc or a square
  for (square in c(FALSE, TRUE)) {
    nodes <- data.frame(
      x = c(0, 40, 20),
      y = c(0, 0, 3),
      r = if (square) 6 * sqrt(2) else 6,
      face = 6,
      cap = 8,
      square = square
    )
    fallback <- function(x, y, clearance_ok = FALSE, mode = "orthogonal") {
      chord_fallback_edges(
        nodes,
        1L,
        2L,
        list(data.frame(x = x, y = y)),
        clearance_ok,
        mode
      )
    }
    label <- if (square) "square" else "disc"
    # a route through the centre goes deeper than the chord
    expect_true(fallback(c(0, 20, 40), c(0, 3, 0)), label = label)
    # a route as deep as the chord keeps its route, and so does one that
    # passes deeper by less than 0.05 mm: through (20, 0.04), it passes
    # 3.04 mm inside m. Through (20, 0.06), 0.06 mm deeper, it is replaced
    expect_false(fallback(c(0, 20, 40), c(0, 0, 0)), label = label)
    expect_false(fallback(c(0, 20, 40), c(0, 0.04, 0)), label = label)
    expect_true(fallback(c(0, 20, 40), c(0, 0.06, 0)), label = label)
    # a route that stays out, or that kept its clearance, keeps its route
    expect_false(
      fallback(c(0, 0, 40, 40), c(0, -10, -10, 0)),
      label = label
    )
    expect_false(
      fallback(c(0, 20, 40), c(0, 3, 0), clearance_ok = TRUE),
      label = label
    )
    # a fixed edge keeps its route
    expect_false(
      fallback(c(0, 20, 40), c(0, 3, 0), mode = "fixed"),
      label = label
    )
  }

  # two edges between one pair of nodes keep their routes
  nodes <- data.frame(x = c(0, 40, 20), y = c(0, 0, 3), r = 6, face = 6)
  nodes$cap <- 8
  nodes$square <- FALSE
  route <- data.frame(x = c(0, 20, 40), y = c(0, 3, 0))
  expect_equal(
    chord_fallback_edges(
      nodes,
      c(1L, 2L),
      c(2L, 1L),
      list(route, route),
      c(FALSE, FALSE),
      c("orthogonal", "orthogonal")
    ),
    c(FALSE, FALSE)
  )
})

test_that("a route is drawn as its chord only where the cut chord keeps a shaft", {
  # `a` and `c` are 22 mm apart and `m` sits 3 mm off their chord, which
  # clears it, while the route passes through m's centre
  fallback <- function(cap, ...) {
    nodes <- data.frame(
      x = c(0, 22, 11),
      y = c(0, 0, 3),
      r = c(6, 6, 2),
      face = c(6, 6, 2),
      cap = c(cap, cap, 8),
      square = FALSE
    )
    chord_fallback_edges(
      nodes,
      1L,
      2L,
      list(data.frame(x = c(0, 11, 22), y = c(0, 3, 0))),
      FALSE,
      "orthogonal",
      ...
    )
  }
  # cut back by 9.5 mm at each end, the chord is drawn 3 mm long; cut back by
  # 10 at each end it would be drawn 2 mm long, too short for its arrowhead
  # and a shaft, and the route is kept
  expect_true(fallback(9.5))
  expect_false(fallback(10))
  # an arrowhead and fins that reach 4 mm between them need 4 mm
  expect_false(fallback(9.5, min_drawn = 4))
  expect_true(fallback(9, min_drawn = 4))
})

test_that("a chord is cut back at a square end where it crosses the square", {
  # The arrow layer cuts a chord at a square node where it crosses the
  # square of half side `cap`, `cap * len / max(|dx|, |dy|)` from the centre,
  # which along a diagonal is sqrt(2) times the cap. `m` sits 3 mm off the
  # chord, which clears it, while the route passes through its centre
  fallback <- function(end, cap, square) {
    mid <- end / 2 + c(3, -3) / sqrt(2)
    nodes <- data.frame(
      x = c(0, end[[1]], mid[[1]]),
      y = c(0, end[[2]], mid[[2]]),
      r = c(6, 6, 2),
      face = c(6, 6, 2),
      cap = c(cap, cap, 8),
      square = c(square, FALSE)
    )
    chord_fallback_edges(
      nodes,
      1L,
      2L,
      list(data.frame(
        x = c(0, mid[[1]], end[[1]]),
        y = c(0, mid[[2]], end[[2]])
      )),
      FALSE,
      "orthogonal"
    )
  }
  # Two squares of cap 7.32 whose centres are 12.5 mm apart in x and in y:
  # the centres less the caps read 3.04 mm, but each end is cut back by
  # 10.35 mm, which leaves nothing of the chord, so the route is kept
  expect_false(fallback(c(12.5, 12.5), 7.32, c(TRUE, TRUE)))
  # the same chord between circles is cut back by the caps alone
  expect_true(fallback(c(12.5, 12.5), 7.32, c(FALSE, FALSE)))
  # one square end cuts 10.35 mm and the circle 7.32, leaving no 3 mm
  expect_false(fallback(c(12.5, 12.5), 7.32, c(TRUE, FALSE)))
  # 20 mm apart in x and in y, each square cuts 10.35 mm and leaves 7.58
  expect_true(fallback(c(20, 20), 7.32, c(TRUE, TRUE)))
  # along an axis a square cuts by its cap: 22 mm less 9.5 at each end
  # leaves 3 mm, and 10 at each end leaves 2
  expect_true(fallback(c(22, 0), 9.5, c(TRUE, TRUE)))
  expect_false(fallback(c(22, 0), 10, c(TRUE, TRUE)))
})

test_that("a chord is cut back at each end as the arrow layer cuts that end", {
  # Two squares of cap 7.32 whose centres are 15 mm apart in x and in y, so
  # the chord is 21.21 mm long, with `m` 3 mm off it, which clears it, while
  # the route passes through its centre. An end that follows a square is cut
  # where the chord crosses the square, 10.35 mm from the centre, and an end
  # whose resection is fixed is cut by that length, whatever the node's shape
  fallback <- function(cuts = NULL) {
    mid <- c(7.5, 7.5) + c(3, -3) / sqrt(2)
    nodes <- data.frame(
      x = c(0, 15, mid[[1]]),
      y = c(0, 15, mid[[2]]),
      r = c(6, 6, 2),
      face = c(6, 6, 2),
      cap = c(7.32, 7.32, 8),
      square = c(TRUE, TRUE, FALSE)
    )
    chord_fallback_edges(
      nodes,
      1L,
      2L,
      list(data.frame(x = c(0, mid[[1]], 15), y = c(0, mid[[2]], 15))),
      FALSE,
      "orthogonal",
      cuts = cuts
    )
  }
  cuts <- function(cut_from, cut_to, square_from, square_to) {
    list(
      cut_from = cut_from,
      cut_to = cut_to,
      square_from = square_from,
      square_to = square_to
    )
  }
  # both ends follow their squares and cut 10.35 mm each, leaving 0.51 mm
  expect_false(fallback())
  expect_false(fallback(cuts(7.32, 7.32, TRUE, TRUE)))
  # both fixed at 7.32 mm leave 6.57 mm, room for the arrowhead and a shaft
  expect_true(fallback(cuts(7.32, 7.32, FALSE, FALSE)))
  # the fins fixed at 7.32 mm and the head following its square leave 3.54
  expect_true(fallback(cuts(7.32, 7.32, FALSE, TRUE)))
  # the fins fixed at 9 mm and the head following its square leave 1.86
  expect_false(fallback(cuts(9, 7.32, FALSE, TRUE)))
})

test_that("an end the layer gives no cut of its own is cut by its node's", {
  nodes <- data.frame(cap = c(5, 6, 7), square = c(TRUE, FALSE, NA))
  from <- c(1L, 2L, 3L)
  to <- c(2L, 3L, 1L)
  expect_identical(
    chord_end_cuts(NULL, nodes, from, to),
    list(
      cut_from = c(5, 6, 7),
      cut_to = c(6, 7, 5),
      square_from = c(TRUE, FALSE, FALSE),
      square_to = c(FALSE, FALSE, TRUE)
    )
  )
  edges <- data.frame(
    from = from,
    to = to,
    cut_from = c(2, NA, 4),
    cut_to = c(NA, 3, 3),
    cut_square_from = c(FALSE, NA, TRUE),
    cut_square_to = c(NA, NA, FALSE)
  )
  expect_identical(
    chord_end_cuts(edges, nodes, from, to),
    list(
      cut_from = c(2, 6, 4),
      cut_to = c(6, 3, 3),
      square_from = c(FALSE, FALSE, TRUE),
      square_to = c(FALSE, FALSE, FALSE)
    )
  )
})

test_that("an edge keeps its route for want of a shaft only where the layer would cut one off", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  withr::local_options(
    ggdag.edge_cap = NULL,
    ggdag.node_size = NULL,
    ggdag.edge_route = NULL
  )

  # Where the user fixes the edge cap or the resection, the arrow layer cuts
  # each end by that length, as at a circle, and cuts at the square only an
  # end that follows a square node. Each scene is drawn three ways: as it
  # stands, with every chord the fallback would draw kept whatever its
  # length, and with none. For each edge the fallback would draw as its
  # chord, the length the layer leaves of that chord between its two cuts
  # decides whether it is drawn as the chord. The 18-node ggdag_adjust() plot
  # of seed 41 with `edge_cap = 8` kept v14 -> v18 on a route through a node
  # though the layer leaves 3.51 mm of its chord
  adjust <- function(n) {
    \(tdy) {
      ggdag_adjust(
        tdy,
        var = sprintf("v%02d", seq(2, n, by = 2)),
        collider_lines = FALSE,
        edge_cap = 8
      )
    }
  }
  squares <- function(...) {
    \(tdy) {
      ggplot2::ggplot(tdy, aes_dag()) +
        geom_dag_routed_arrows(route = "orthogonal", ...) +
        geom_dag_point(shape = 22, size = 16) +
        geom_dag_text()
    }
  }
  scenes <- list(
    list("edge_cap = 8, seed 41", 41, adjust(18)),
    list("resect = 7.32, seed 41", 41, squares(resect = 7.32)),
    list("resect = 7.32, seed 42", 42, squares(resect = 7.32)),
    list("resect_head = 7.32, seed 41", 41, squares(resect_head = 7.32)),
    list("resect_head = 7.32, seed 42", 42, squares(resect_head = 7.32))
  )
  withr::local_options(
    ggdag.edge_engine = "ggarrow",
    ggdag.edge_route = "orthogonal"
  )
  decided <- 0
  for (scene in scenes) {
    p <- scene[[3]](tidy_dagitty(fallback_random_dag(18, scene[[2]])))
    decided <- decided +
      expect_fallback_cuts(
        fallback_cut_decisions(p, 5, 3.5),
        paste0("18 nodes, ", scene[[1]])
      )
  }
  expect_gt(decided, 0)
})

test_that("routed layers that share a scene and fix their cuts cut no chord at a square", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  withr::local_options(
    ggdag.edge_engine = "ggarrow",
    ggdag.edge_route = "orthogonal",
    ggdag.edge_cap = NULL,
    ggdag.node_size = NULL
  )

  # Routed layers that draw the edges of one orthogonal scene hand the
  # router the same edges, so none says how it cuts its own; but where no
  # layer of the scene follows the nodes at an end, every layer cuts that
  # end by a length, and none cuts it at the square. The two layers of
  # ggdag_adjustment_set(edge_cap = 8), which draw the blocked and the open
  # edges, kept v01 -> v04 of the 12-node scene of seed 4 on a route through
  # a node in two of its panels, though the layers leave 3.08 mm of its chord,
  # and two layers that each draw half the edges at `resect = 7.32` kept five
  # such routes in three of the survey's scenes
  dag <- fallback_random_dag(12, 4)
  dagitty::exposures(dag) <- "v06"
  dagitty::outcomes(dag) <- "v12"
  adjustment_set <- ggdag_adjustment_set(dag, edge_cap = 8)
  decided <- expect_fallback_cuts(
    fallback_cut_decisions(adjustment_set, 7, 5),
    "ggdag_adjustment_set(edge_cap = 8), 12 nodes from seed 4"
  )

  for (scene in list(c(16, 2), c(20, 3), c(12, 4))) {
    label <- sprintf(
      "two layers at resect = 7.32, %s nodes from seed %s",
      scene[[1]],
      scene[[2]]
    )
    plot <- fallback_two_layer_plot(scene[[1]], scene[[2]], resect = 7.32)
    decided <- decided +
      expect_fallback_cuts(fallback_cut_decisions(plot, 5, 3.5), label)
    # each layer still hands the router the same scene
    inputs <- routed_router_inputs(plot, 5, 3.5)
    for (input in inputs[-1]) {
      expect_identical(input, inputs[[1]], label = label)
    }
  }
  expect_gt(decided, 0)
})

test_that("the labels hand the router the cuts the routed layers hand it", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  withr::local_options(
    ggdag.edge_engine = "ggarrow",
    ggdag.edge_route = NULL,
    ggdag.edge_cap = NULL,
    ggdag.node_size = NULL
  )
  traced <- function(plot) {
    withCallingHandlers(
      traced_router_input_mismatches(
        drawn_and_traced_router_inputs(plot, 5, 3.5)
      ),
      ggdag_label_unresolved_warning = function(cnd) rlang::cnd_muffle(cnd)
    )
  }

  # Two layers of one scene that fix the cut at the heads, or at both ends,
  # cut no chord at a square there, and the labels trace them alike
  for (args in list(list(resect = 7.32), list(resect_head = 7.32))) {
    plot <- do.call(
      fallback_two_layer_plot,
      c(list(16, 2, labels = TRUE), args)
    )
    expect_identical(traced(plot), character(), label = names(args))
  }

  # A layer that pins some of its edges, to an arc or to the straight line,
  # hands the router those edges with no cut, since it never draws them as
  # their chords, and the labels do the same
  tdy <- dplyr::mutate(
    tidy_dagitty(fallback_random_dag(18, 41)),
    cv = c(NA, NA, 0.3, NA, 0, NA, NA)[
      1 + as.integer(factor(paste(name, to))) %% 7
    ]
  )
  for (route in c("orthogonal", "spline")) {
    for (resect in list(NULL, 7.32)) {
      plot <- ggplot2::ggplot(tdy, aes_dag()) +
        geom_dag_routed_arrows(
          ggplot2::aes(edge_curvature = cv),
          route = route,
          resect = resect
        ) +
        geom_dag_point(shape = 22, size = 16) +
        geom_dag_text_auto(colour = "black", size = 3)
      expect_identical(
        traced(plot),
        character(),
        label = paste(route, "with pinned edges, resect", resect %||% "follows")
      )
    }
  }
})

test_that("the labels trace the chords a layer with a fixed resection draws", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  withr::local_options(
    ggdag.edge_engine = "ggarrow",
    ggdag.edge_route = "orthogonal",
    ggdag.edge_cap = NULL,
    ggdag.node_size = NULL
  )

  # The label engine routes the scene again to trace the edges, and its
  # router must cut back each end as the layer does to draw the same chords:
  # cut as squares, the 18-node scenes of seeds 41 and 42 traced two edges on
  # routes the layer draws as chords, up to 8.3 mm away
  for (seed in c(41, 42)) {
    plot <- ggplot2::ggplot(
      tidy_dagitty(fallback_random_dag(18, seed)),
      aes_dag()
    ) +
      geom_dag_routed_arrows(route = "orthogonal", resect = 7.32) +
      geom_dag_point(shape = 22, size = 16) +
      geom_dag_text_auto(colour = "black", size = 3)
    # the scene is crowded, and the labels it cannot place clear are beside
    # the point here
    found <- withCallingHandlers(
      label_route_deviations(plot, 5, 3.5),
      ggdag_label_unresolved_warning = function(cnd) rlang::cnd_muffle(cnd)
    )
    label <- paste("18 nodes from seed", seed)
    expect_equal(found$traced_points, found$drawn_points, label = label)
    expect_equal(
      found$deviation,
      rep(0, nrow(found)),
      tolerance = 1e-10,
      label = label
    )
  }
})

test_that("a chord's depth into a square node is measured within the square", {
  # `m` is a square of half side 6 at (20, 0), its corner radius 6 sqrt(2).
  # The chord from `a` to `c` runs 6.5 mm off its centre, half a millimetre
  # outside its side, though 1.99 mm inside the circle about its corners,
  # and the route passes 1 mm inside its side, so the chord passes less deep
  nodes <- data.frame(
    x = c(0, 40, 20),
    y = c(6.5, 6.5, 0),
    r = c(6, 6, 6 * sqrt(2)),
    face = 6,
    cap = 8,
    square = c(FALSE, FALSE, TRUE)
  )
  expect_true(chord_fallback_edges(
    nodes,
    1L,
    2L,
    list(data.frame(x = c(0, 20, 40), y = c(6.5, 5, 6.5))),
    FALSE,
    "orthogonal"
  ))
})

test_that("an edge keeps its route where its chord is no better", {
  # three nodes in a row: the edge from the first to the last is blocked by
  # the middle node, so its chord passes through the middle disc and the
  # route is kept whatever it passes
  nodes <- data.frame(
    name = c("a", "b", "c"),
    x = c(10, 30, 50),
    y = c(20, 20, 20),
    r = 6
  )
  edges <- data.frame(from = c("a", "b", "a"), to = c("b", "c", "c"))
  opts <- route_constants(6, chord_fallback = TRUE)
  for (mode in c("spline", "orthogonal")) {
    res <- route_edges_mm(
      nodes,
      edges,
      c(0, 0, 60, 40),
      mode = mode,
      opts = opts
    )
    expect_false(any(res$meta$chord_fallback), label = mode)
    expect_true(res$meta$routed[[3]], label = mode)
  }

  # every edge of a straight scene is its chord already
  res <- route_edges_mm(
    nodes,
    edges,
    c(0, 0, 60, 40),
    mode = "straight",
    opts = opts
  )
  expect_equal(res$meta$chord_fallback, c(FALSE, FALSE, FALSE))
})
