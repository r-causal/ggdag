# A routed edge that cannot be kept clear of the nodes and is drawn into the
# disc of a node its straight chord stays out of is drawn as that chord.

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

# How far a polyline passes inside the disc of every node of `nodes` but
# `ends`, in mm, negative where it stays out.
fallback_disc_depths <- function(nodes, ends, x, y) {
  others <- setdiff(seq_len(nrow(nodes)), ends)
  n <- length(x)
  vapply(
    others,
    \(k) {
      nodes$r[[k]] -
        min(point_segment_distance(
          nodes$x[[k]],
          nodes$y[[k]],
          x[-n],
          y[-n],
          x[-1],
          y[-1]
        ))
    },
    numeric(1)
  )
}

# What the router draws for the routed layer of a random DAG at the package
# defaults on a 7 by 5 inch device, with each edge's deepest pass into a disc
# other than its ends, along its drawn path and along its chord.
fallback_scene <- function(n, seed, route) {
  p <- withr::with_options(
    list(ggdag.edge_engine = "ggarrow", ggdag.edge_route = route),
    ggdag(tidy_dagitty(fallback_random_dag(n, seed)))
  )
  call <- routed_router_inputs(p, 7, 5)[[1]]
  res <- do.call(route_edges_mm, call)
  nodes <- call$nodes
  from <- match(call$edges$from, nodes$name)
  to <- match(call$edges$to, nodes$name)
  depth <- function(e, x, y) {
    max(fallback_disc_depths(nodes, c(from[[e]], to[[e]]), x, y), -Inf)
  }
  edges <- seq_len(nrow(call$edges))
  list(
    call = call,
    res = res,
    from = from,
    to = to,
    route_depth = vapply(
      edges,
      \(e) depth(e, res$paths[[e]]$x, res$paths[[e]]$y),
      numeric(1)
    ),
    chord_depth = vapply(
      edges,
      \(e) {
        depth(e, nodes$x[c(from[[e]], to[[e]])], nodes$y[c(from[[e]], to[[e]])])
      },
      numeric(1)
    )
  )
}

# The scenes the routing survey draws: 12, 16, and 20 nodes from the first
# five seeds, and for spline routing two 30 node scenes whose routes went
# into a disc their chords clear.
fallback_survey <- rbind(
  expand.grid(
    n = c(12, 16, 20),
    seed = 1:5,
    route = c("spline", "orthogonal"),
    stringsAsFactors = FALSE
  ),
  data.frame(n = 30, seed = c(4, 5), route = "spline")
)

test_that("no routed edge is drawn into a disc its chord stays out of", {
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
  # a node too. Of those, the edges whose straight chord passes no node are
  # drawn as that chord: in these scenes 31 orthogonal routes and 2 spline
  # routes went into a disc their chords clear. A route that only grazes a
  # disc, by 0.05 mm or less, is not read as entering it.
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
    worse <- scene$route_depth > 0.05 & scene$chord_depth <= 0.05
    expect_equal(
      scene$res$meta$edge[worse],
      character(),
      label = paste("the edges drawn into a disc their chord clears in", label)
    )

    # an edge drawn as its chord is one that lost its clearance, it runs
    # from centre to centre, and it says so
    fb <- which(meta$chord_fallback)
    expect_true(!any(meta$routed[fb]), label = label)
    expect_true(all(meta$mode[fb] == "straight"), label = label)
    expect_true(all(meta$n_waypoints[fb] == 0L), label = label)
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
      expect_lte(scene$chord_depth[[e]], 0.05)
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
  expect_equal(fallbacks, c(spline = 2, orthogonal = 31))
})

test_that("the chord replaces only the routes that went into a disc it clears", {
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
