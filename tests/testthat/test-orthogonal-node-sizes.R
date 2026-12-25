# Orthogonal routing of scenes whose nodes are drawn at different sizes: each
# end of a gap keeps the stub, the stub floor, the cap, and the soft band of
# the largest node of the layer on that side, and a channel or a detour keeps
# the stub of the larger of its two nodes.
#
# Every scene below is routed at the constants of a 4 mm reference node,
# under which the corner radius is 1.4, the separation 2.4, the tightest
# separation 1.5, the soft band 4 + 1.2 = 5.2, and the head margin 1.2. A
# node of face 4 and the scene's cap of 8 has the nominal stub
# 4 + 8 + 1.4 = 13.4 and the stub floor 8 + 2 + 1.4 = 11.4. A node of face
# 10 and cap 14 has the stub 10 + 14 + 1.4 = 25.4, the floor
# 14 + 2 + 1.4 = 17.4, and the soft band 10 + 1.2 = 11.2.

mixed_size_opts <- function(...) {
  route_constants(4, corners = "sharp", ...)
}

# The ends of a gap whose left layer holds a node of face 10 and cap 14 and
# whose right layer holds only nodes of face 4, in the form
# `ortho_slot_positions()` reads them.
mixed_size_ends <- list(
  stub = c(25.4, 13.4),
  cap = c(14, 8),
  soft = c(11.2, 5.2)
)

# Two segments whose y-intervals overlap, so they take two ranks: the first
# runs from 50 to 65 and takes rank 1, the second from 20 to 55 and takes
# rank 2.
two_rank_segs <- function() {
  list(
    lo = c(50, 20),
    hi = c(65, 55),
    lefts = list(50, 20),
    rights = list(65, 55),
    degenerate = c(FALSE, FALSE)
  )
}

slots_at <- function(width, direction = c(1L, 1L), ends = mixed_size_ends) {
  ortho_slot_positions(
    two_rank_segs(),
    c(0, width),
    mixed_size_opts(),
    ends,
    direction
  )
}

test_that("the two segments of the slot tests take two ranks", {
  segs <- two_rank_segs()
  expect_identical(
    ortho_slot_ranks(segs$lo, segs$hi, segs$lefts, segs$rights, 16, 2.4),
    c(1L, 2L)
  )
})

test_that("rung 0 spreads the slots between two unequal stubs", {
  # an 80 mm gap leaves 80 - 25.4 - 13.4 = 41.2 mm between the stubs, which
  # the two ranks share in thirds of 13.733 from the left stub at 25.4
  pos <- slots_at(80)
  expect_equal(pos$x, 25.4 + c(1, 2) * 41.2 / 3)
  expect_equal(pos$ladder$rung, 0)
  expect_equal(pos$ladder$stub, (25.4 + 13.4) / 2)
  expect_equal(pos$ladder$spacing, 41.2 / 3)

  # a 45 mm gap leaves 6.2 mm, too little for thirds of 2.4, so the slots are
  # centred 2.4 apart on the midpoint between the stubs,
  # 22.5 + (25.4 - 13.4) / 2 = 28.5
  pos <- slots_at(45)
  expect_equal(pos$x, 28.5 + c(-1.2, 1.2))
  expect_equal(pos$ladder$rung, 0)
  expect_false(pos$narrow)
})

test_that("rung 1 shrinks two unequal stubs by the same share of their slack", {
  # a 40 mm gap needs 2.4 for the spacing and 17.4 + 11.4 for the floors,
  # which leaves 8.8 of the 8 + 2 the stubs hold above their floors: each
  # keeps 88% of its slack, so the stubs are 17.4 + 7.04 = 24.44 and
  # 11.4 + 1.76 = 13.16, and the slots sit at 24.44 and 40 - 13.16 = 26.84
  pos <- slots_at(40)
  expect_equal(pos$x, c(24.44, 26.84))
  expect_equal(pos$ladder$rung, 1)
  expect_equal(pos$ladder$stub, (40 - 2.4) / 2)
  expect_equal(pos$ladder$spacing, 2.4)
})

test_that("rung 2 holds two unequal stub floors and tightens the spacing", {
  # a 31 mm gap holds the floors 17.4 and 11.4 with 2.2 mm between them
  pos <- slots_at(31)
  expect_equal(pos$x, c(17.4, 19.6))
  expect_equal(pos$ladder$rung, 2)
  expect_equal(pos$ladder$stub, (17.4 + 11.4) / 2)
  expect_equal(pos$ladder$spacing, 2.2)
})

test_that("rung 3 shrinks the corner radius under two unequal caps", {
  # a 30 mm gap affords (30 - 1.5) / 2 - (14 + 8) / 2 = 3.25 mm of stub past
  # the mean cap, which holds the 2 mm head and a radius of 1.25, so the
  # floors are 14 + 2 + 1.25 = 17.25 and 8 + 2 + 1.25 = 11.25
  pos <- slots_at(30)
  expect_equal(pos$x, c(17.25, 18.75))
  expect_equal(pos$rc, 1.25)
  expect_equal(pos$ladder$rung, 3)
  expect_equal(pos$ladder$spacing, 1.5)
})

test_that("rung 4 reads the soft band at the source and the head run at the target", {
  # rightwards across a 29 mm gap: the band runs from the source's soft band
  # of 11.2 to 29 - (8 + 2 + 1.2) = 17.8 before the target, and the two
  # slots are centred 2.4 apart in it, at 14.5 -+ 1.2
  pos <- slots_at(29)
  expect_true(pos$narrow)
  expect_equal(pos$x, c(13.3, 15.7))
  expect_equal(pos$ladder$rung, 4)
  # the slot nearest the target leaves 29 - 15.7 = 13.3 mm, a whole head run
  # of 10
  expect_true(pos$floored)

  # leftwards: the source is the right layer, whose soft band is 5.2, and the
  # head run is the left layer's cap of 14 plus the head, so the band runs
  # 5.2 to 29 - (16 + 1.2) = 11.8 from the right layer and the slots are at
  # 29 - (8.5 -+ 1.2), rank 1 still on the left
  pos <- slots_at(29, c(-1L, -1L))
  expect_equal(pos$x, c(19.3, 21.7))
  expect_true(pos$floored)

  # crossed both ways: the slots are centred between the two soft bands, at
  # 9.2 + (11.2 - 5.2) / 2 = 12.2, and spaced to fill the 18.4 - 16.4 = 2 mm
  # between them
  pos <- slots_at(18.4, c(1L, -1L))
  expect_equal(pos$x, c(11.2, 13.2))
  expect_equal(pos$ladder$spacing, 2)
  expect_false(pos$floored)
})

# Two layers `width` apart. The left layer holds a1, drawn at face 4, and
# a2, drawn at face 10 with a cap of 14; the right layer holds b1 and b2 at
# face 4. a1 -> b1 runs from 20 to 55 and a2 -> b2 from 50 to 65, so the two
# take two ranks. With `mirror`, the face 10 node is b1 in the right layer
# instead.
two_size_layer_scene <- function(width, mirror = FALSE) {
  face <- if (mirror) c(4, 4, 10, 4) else c(4, 10, 4, 4)
  cap <- if (mirror) c(NA, NA, 14, NA) else c(NA, 14, NA, NA)
  list(
    nodes = data.frame(
      name = c("a1", "a2", "b1", "b2"),
      x = c(20, 20, 20 + width, 20 + width),
      y = c(20, 50, 55, 65),
      r = face,
      face = face,
      cap = cap
    ),
    edges = data.frame(
      from = c("a1", "a2"),
      to = c("b1", "b2"),
      direction = "->",
      curvature = NA_real_
    ),
    bounds = c(0, 0, 40 + width, 90)
  )
}

route_mixed <- function(scene, opts = mixed_size_opts()) {
  route_edges_mm(
    scene$nodes,
    scene$edges,
    scene$bounds,
    cap = 8,
    mode = "orthogonal",
    opts = opts
  )
}

# The x of each path's vertical run, measured from the left layer's line.
vertical_run_x <- function(res, left = 20) {
  vapply(
    res$paths,
    function(path) {
      vertical <- abs(diff(path$x)) < 1e-9 & abs(diff(path$y)) > 1e-9
      unique(round(path$x[which(vertical)] - left, 9))
    },
    numeric(1)
  )
}

test_that("a gap beside a layer of two node sizes keeps the larger node's stub on every rung", {
  # The left layer's end of the gap is read from a2, the larger of its two
  # nodes, and the right layer's from the face 4 nodes. On each rung the
  # slots are those `ortho_slot_positions()` places between those two ends:
  # a2 -> b2 takes rank 1 and a1 -> b1 rank 2.
  expected <- list(
    "80" = list(rung = 0, x = 25.4 + c(2, 1) * 41.2 / 3),
    "45" = list(rung = 0, x = c(29.7, 27.3)),
    "40" = list(rung = 1, x = c(26.84, 24.44)),
    "31" = list(rung = 2, x = c(19.6, 17.4)),
    "29" = list(rung = 4, x = c(15.7, 13.3))
  )
  for (width in names(expected)) {
    res <- route_mixed(two_size_layer_scene(as.numeric(width)))
    label <- sprintf("the slots of a %s mm gap", width)
    expect_equal(res$ortho$gaps$rung, expected[[width]]$rung, label = label)
    expect_equal(
      vertical_run_x(res),
      expected[[width]]$x,
      tolerance = 1e-9,
      label = label
    )
  }
})

test_that("a gap beside a layer of two node sizes reads that layer's end whichever side it is", {
  # With the face 10 node in the right layer the two ends trade places: an
  # 80 mm gap spreads the slots in thirds of 41.2 from the left stub of 13.4,
  # and a 29 mm gap keeps the 14 + 2 head run of the target b1 and the soft
  # band of 5.2 at the source, so its band runs from 5.2 to 11.8 and the
  # slots are at 8.5 -+ 1.2
  res <- route_mixed(two_size_layer_scene(80, mirror = TRUE))
  expect_equal(vertical_run_x(res), 13.4 + c(2, 1) * 41.2 / 3)
  res <- route_mixed(two_size_layer_scene(29, mirror = TRUE))
  expect_equal(res$ortho$gaps$rung, 4)
  expect_equal(vertical_run_x(res), c(9.7, 7.3))
})

test_that("an S/N channel between nodes of two sizes keeps the larger node's stub", {
  # a -> b spans the layer of m1 and m2, which blocks its chord, and a and b
  # are alone in their layers, so it may leave and arrive through S/N
  # ports. At a bend penalty of 10 the channel's two bends cost less than
  # the four of a route through the slots.
  sn_scene <- function(face_b, bottom = -20) {
    list(
      nodes = data.frame(
        name = c("a", "m1", "m2", "b"),
        x = c(20, 60, 60, 100),
        y = c(30, 30, 45, 30),
        r = c(4, 4, 4, face_b),
        face = c(4, 4, 4, face_b),
        cap = c(NA, NA, NA, if (face_b > 4) 14 else NA)
      ),
      edges = data.frame(
        from = "a",
        to = "b",
        direction = "->",
        curvature = NA_real_
      ),
      bounds = c(0, bottom, 120, 90)
    )
  }
  channel_y <- function(res) {
    path <- res$paths[[1]]
    level <- abs(diff(path$y)) < 1e-9 & abs(diff(path$x)) > 1e-9
    unique(path$y[which(level)])
  }
  opts <- mixed_size_opts(bend_penalty = 10)

  # between two face 4 nodes the channel stands the stub of 13.4 off their
  # line, below the blocked layer, at 30 - 13.4
  res <- route_mixed(sn_scene(4), opts)
  expect_equal(channel_y(res), 16.6)
  expect_identical(res$meta$mode, "orthogonal")

  # with b drawn at face 10 and cap 14 the channel stands b's stub of 25.4
  # off, which is as far below as above, and it takes the side above, at
  # 30 + 25.4
  res <- route_mixed(sn_scene(10), opts)
  expect_equal(channel_y(res), 55.4)
  expect_true(res$meta$clearance_ok)

  # where the panel stops 4 mm below, the run below at 30 - 25.4 leaves the
  # panel's margin and is retried at b's stub floor of 17.4, at 12.6, which
  # costs less than the nominal run above
  res <- route_mixed(sn_scene(10, bottom = 4), opts)
  expect_equal(channel_y(res), 12.6)
  expect_true(res$meta$clearance_ok)
})

test_that("a detour between nodes of two sizes keeps the larger node's stub", {
  # a -> b and b -> a join a face 4 node to a face 10 node with a cap of 14
  # in the next layer, so each runs on a line of its own and detours off it
  # between two stubs of b's 25.4: its bends are at 20 + 25.4 and
  # 80 - 25.4 whichever way it is drawn
  scene <- list(
    nodes = data.frame(
      name = c("a", "b"),
      x = c(20, 80),
      y = c(30, 30),
      r = c(4, 10),
      face = c(4, 10),
      cap = c(NA, 14)
    ),
    edges = data.frame(
      from = c("a", "b"),
      to = c("b", "a"),
      direction = "->",
      curvature = NA_real_
    ),
    bounds = c(0, 0, 100, 60)
  )
  res <- route_mixed(scene)
  for (i in 1:2) {
    path <- res$paths[[i]]
    vertical <- abs(diff(path$x)) < 1e-9 & abs(diff(path$y)) > 1e-9
    expect_equal(
      sort(unique(path$x[which(vertical)])),
      c(45.4, 54.6),
      label = res$meta$edge[[i]]
    )
  }
})
