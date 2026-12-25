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
      expect_lt(scene$chord_depth[[e]], scene$raw_depth[[e]])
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
})

test_that("the README's adjustment sets draw w1 -> z1 and z2 -> y as their chords", {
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
    # a route as deep as the chord keeps its route
    expect_false(fallback(c(0, 20, 40), c(0, 0, 0)), label = label)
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
