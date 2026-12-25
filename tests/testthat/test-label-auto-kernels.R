# The compiled kernels must return exactly what the R kernels in
# helper-label-kernels.R return, and count exactly the same work, on this
# platform: the placements and the budget's stopping points depend on every
# bit of them. The inputs put points and box edges on cell and row
# boundaries, repeat values, and include flat, vertical and zero-length
# segments, where an off-by-one or a rounding difference would show.

kernel_points <- function(n, seed) {
  withr::with_seed(seed, {
    x <- stats::runif(n, 0, 120)
    y <- stats::runif(n, 0, 90)
    on_grid <- stats::runif(n) < 0.3
    x[on_grid] <- round(x[on_grid] / 5) * 5
    y[on_grid] <- round(y[on_grid] / 5) * 5
    list(x = x, y = y)
  })
}

kernel_boxes <- function(n, seed) {
  withr::with_seed(seed, {
    x <- stats::runif(n, -10, 130)
    y <- stats::runif(n, -10, 100)
    w <- stats::runif(n, 0, 30)
    h <- stats::runif(n, 0, 12)
    on_grid <- stats::runif(n) < 0.3
    x[on_grid] <- round(x[on_grid] / 5) * 5
    y[on_grid] <- round(y[on_grid] / 5) * 5
    list(xmin = x, ymin = y, xmax = x + w, ymax = y + h)
  })
}

kernel_segments <- function(n, seed) {
  withr::with_seed(seed, {
    x0 <- stats::runif(n, 0, 120)
    y0 <- stats::runif(n, 0, 90)
    x1 <- x0 + stats::rnorm(n, 0, 20)
    y1 <- y0 + stats::rnorm(n, 0, 20)
    kind <- sample(4, n, replace = TRUE)
    y1[kind == 1] <- y0[kind == 1]
    x1[kind == 2] <- x0[kind == 2]
    x1[kind == 3] <- x0[kind == 3]
    y1[kind == 3] <- y0[kind == 3]
    list(x0 = x0, y0 = y0, x1 = x1, y1 = y1)
  })
}

expect_same_kernel <- function(package, reference) {
  expect_identical(package$value, reference$value)
  expect_identical(package$work, reference$work)
}

test_that("the compiled cell walk pairs the same boxes and points", {
  for (seed in 1:5) {
    p <- kernel_points(400, seed)
    index <- label_cell_index(p$x, p$y, 5)
    b <- kernel_boxes(60, seed + 100)
    expect_same_kernel(
      package_call(label_cell_pairs(index, b$xmin, b$ymin, b$xmax, b$ymax)),
      reference_call(
        reference_kernels$label_cell_pairs(
          index,
          b$xmin,
          b$ymin,
          b$xmax,
          b$ymax
        )
      )
    )
  }
  empty <- label_cell_index(numeric(), numeric(), 5)
  b <- kernel_boxes(3, 1)
  expect_same_kernel(
    package_call(label_cell_pairs(empty, b$xmin, b$ymin, b$xmax, b$ymax)),
    reference_call(
      reference_kernels$label_cell_pairs(empty, b$xmin, b$ymin, b$xmax, b$ymax)
    )
  )
})

test_that("the compiled sparse sums equal rowSums() of the dense matrix", {
  for (seed in 1:5) {
    withr::with_seed(seed, {
      n <- 200
      m <- 600
      cell <- sample(n * 30, m)
      row <- as.integer((cell - 1) %% n + 1)
      col <- as.integer((cell - 1) %/% n + 1)
      value <- stats::runif(m) * 10^stats::runif(m, -8, 8)
    })
    expect_identical(
      sparse_row_sums(row, col, value, n),
      reference_kernels$sparse_row_sums(row, col, value, n)
    )
    single <- !duplicated(row)
    expect_identical(
      sparse_row_sums(row[single], col[single], value[single], n),
      reference_kernels$sparse_row_sums(
        row[single],
        col[single],
        value[single],
        n
      )
    )
  }
  expect_identical(
    sparse_row_sums(integer(), integer(), numeric(), 4L),
    numeric(4)
  )
})

test_that("the compiled ink counts count the same points", {
  for (seed in 1:5) {
    p <- kernel_points(500, seed)
    rows <- label_row_index(p$x, p$y, 2)
    b <- kernel_boxes(80, seed + 200)
    for (margin in c(0.5, 1.2)) {
      expect_same_kernel(
        package_call(
          row_box_counts(rows, b$xmin, b$ymin, b$xmax, b$ymax, margin, p$x, p$y)
        ),
        reference_call(reference_kernels$row_box_counts(
          rows,
          b$xmin,
          b$ymin,
          b$xmax,
          b$ymax,
          margin,
          p$x,
          p$y
        ))
      )
    }
    s <- kernel_segments(80, seed + 300)
    expect_same_kernel(
      package_call(
        row_segment_counts(rows, s$x0, s$y0, s$x1, s$y1, 1.2, p$x, p$y)
      ),
      reference_call(
        reference_kernels$row_segment_counts(
          rows,
          s$x0,
          s$y0,
          s$x1,
          s$y1,
          1.2,
          p$x,
          p$y
        )
      )
    )
  }
  rows <- label_row_index(numeric(), numeric(), 2)
  b <- kernel_boxes(3, 1)
  expect_identical(
    row_box_counts(
      rows,
      b$xmin,
      b$ymin,
      b$xmax,
      b$ymax,
      1,
      numeric(),
      numeric()
    ),
    integer(3)
  )
})

test_that("the compiled distances and areas are the R ones", {
  for (seed in 1:5) {
    a <- kernel_boxes(300, seed)
    b <- kernel_boxes(300, seed + 400)
    p <- kernel_points(300, seed + 500)
    s <- kernel_segments(300, seed + 600)
    expect_same_kernel(
      package_call(rect_point_dist(a$xmin, a$ymin, a$xmax, a$ymax, p$x, p$y)),
      reference_call(
        reference_kernels$rect_point_dist(
          a$xmin,
          a$ymin,
          a$xmax,
          a$ymax,
          p$x,
          p$y
        )
      )
    )
    # a scalar point recycled against every box, as the engine passes its node
    expect_same_kernel(
      package_call(rect_point_dist(a$xmin, a$ymin, a$xmax, a$ymax, 50, 40)),
      reference_call(
        reference_kernels$rect_point_dist(
          a$xmin,
          a$ymin,
          a$xmax,
          a$ymax,
          50,
          40
        )
      )
    )
    expect_same_kernel(
      package_call(rect_overlap_area(
        a$xmin,
        a$ymin,
        a$xmax,
        a$ymax,
        b$xmin,
        b$ymin,
        b$xmax,
        b$ymax
      )),
      reference_call(reference_kernels$rect_overlap_area(
        a$xmin,
        a$ymin,
        a$xmax,
        a$ymax,
        b$xmin,
        b$ymin,
        b$xmax,
        b$ymax
      ))
    )
    expect_same_kernel(
      package_call(rect_overlap_area(
        a$xmin[[1]],
        a$ymin[[1]],
        a$xmax[[1]],
        a$ymax[[1]],
        b$xmin,
        b$ymin,
        b$xmax,
        b$ymax
      )),
      reference_call(reference_kernels$rect_overlap_area(
        a$xmin[[1]],
        a$ymin[[1]],
        a$xmax[[1]],
        a$ymax[[1]],
        b$xmin,
        b$ymin,
        b$xmax,
        b$ymax
      ))
    )
    expect_same_kernel(
      package_call(rect_segment_dist(
        a$xmin,
        a$ymin,
        a$xmax,
        a$ymax,
        s$x0,
        s$y0,
        s$x1,
        s$y1
      )),
      reference_call(reference_kernels$rect_segment_dist(
        a$xmin,
        a$ymin,
        a$xmax,
        a$ymax,
        s$x0,
        s$y0,
        s$x1,
        s$y1
      ))
    )
    expect_identical(
      label_dist_to_edge(p$x, p$y, s$x0, s$y0, s$x1, s$y1),
      dist_to_edge(p$x, p$y, s$x0, s$y0, s$x1, s$y1)
    )
  }
})

test_that("the compiled overlap entries, crossings and refresh are the R ones", {
  for (seed in 1:5) {
    cand <- kernel_boxes(500, seed)
    cand$x <- (cand$xmin + cand$xmax) / 2
    cand$y <- (cand$ymin + cand$ymax) / 2
    index <- label_cell_index(cand$x, cand$y, label_candidate_cell)
    box <- kernel_boxes(40, seed + 700)
    js <- sort(withr::with_seed(seed, sample(40, 25)))
    package <- package_call(lk_overlap_entries(
      index$start,
      index$order,
      index$cell,
      index$col0,
      index$row0,
      index$n_cols,
      index$n_rows,
      cand$xmin,
      cand$ymin,
      cand$xmax,
      cand$ymax,
      15,
      6,
      js,
      box$xmin,
      box$ymin,
      box$xmax,
      box$ymax
    ))
    reference <- reference_call(
      reference_kernels$overlap_entries(index, cand, 15, 6, js, box)
    )
    expect_identical(package$value[c("k", "j", "area")], reference$value)
    expect_identical(package$value$work, reference$work)

    segment <- kernel_segments(500, seed + 800)
    angle <- atan2(segment$y1 - 45, segment$x1 - 60)
    o <- order(angle)
    rays <- list(
      k = seq_len(500)[o],
      angle = angle[o],
      length = sqrt((segment$x1 - 60)^2 + (segment$y1 - 45)^2)[o]
    )
    bbox <- list(
      xmin = pmin(segment$x0, segment$x1) - label_edge_clearance,
      xmax = pmax(segment$x0, segment$x1) + label_edge_clearance,
      ymin = pmin(segment$y0, segment$y1) - label_edge_clearance,
      ymax = pmax(segment$y0, segment$y1) + label_edge_clearance
    )
    from <- withr::with_seed(seed, stats::runif(25, -pi, pi))
    to <- pmin(from + withr::with_seed(seed + 1, stats::runif(25, 0, 1.5)), pi)
    q <- seq_along(js)
    reach <- withr::with_seed(seed, stats::runif(25, 0, 40))
    package <- package_call(lk_crossing_pairs(
      rays$k,
      rays$angle,
      rays$length,
      from,
      to,
      q,
      reach,
      js,
      bbox$xmin,
      bbox$xmax,
      bbox$ymin,
      bbox$ymax,
      box$xmin,
      box$ymin,
      box$xmax,
      box$ymax,
      segment$x0,
      segment$y0,
      segment$x1,
      segment$y1,
      label_edge_clearance
    ))
    reference <- reference_call(
      reference_kernels$crossing_pairs(
        rays,
        from,
        to,
        q,
        reach,
        js,
        bbox,
        box,
        segment
      )
    )
    expect_identical(package$value[c("k", "j")], reference$value)
    expect_identical(package$value$work, reference$work)

    withr::with_seed(seed, {
      old <- list(
        ov_k = sample(500L, 300, replace = TRUE),
        ov_j = sample(40L, 300, replace = TRUE),
        ov_area = stats::runif(300),
        cr_k = sample(500L, 200, replace = TRUE),
        cr_j = sample(40L, 200, replace = TRUE)
      )
      moved <- stats::runif(40) < 0.3
      overlaps <- list(
        k = sample(500L, 50, replace = TRUE),
        j = sample(40L, 50, replace = TRUE),
        area = stats::runif(50)
      )
      crossings <- list(
        k = sample(500L, 30, replace = TRUE),
        j = sample(40L, 30, replace = TRUE)
      )
    })
    expect_identical(
      lk_refresh_entries(
        old$ov_k,
        old$ov_j,
        old$ov_area,
        old$cr_k,
        old$cr_j,
        moved,
        overlaps$k,
        overlaps$j,
        overlaps$area,
        crossings$k,
        crossings$j
      ),
      reference_kernels$refresh_entries(old, moved, overlaps, crossings)
    )
  }
})

test_that("the compiled candidate scores are the R ones", {
  for (seed in 1:5) {
    withr::with_seed(seed, {
      n <- 800
      within <- stats::runif(n, 0, 50) * 10^stats::runif(n, -3, 3)
      band <- as.double(sample(0:9, n, replace = TRUE))
      violating <- stats::runif(n) < 0.3
      hard <- ifelse(violating, stats::runif(n, 0, 500), 0)
      overlap <- ifelse(stats::runif(n) < 0.2, stats::runif(n, 0, 40), 0)
      crossings <- as.integer(ifelse(
        stats::runif(n) < 0.2,
        sample(1:3, n, replace = TRUE),
        0
      ))
    })
    for (dist_weight in c(0, 0.2, 1.7)) {
      expect_identical(
        lk_score_candidates(
          within,
          crossings,
          band,
          violating,
          hard,
          overlap,
          dist_weight * label_leader_box_cost,
          label_crossing_band,
          30
        ),
        reference_kernels$score_candidates(
          within,
          band,
          violating,
          hard,
          overlap,
          crossings,
          dist_weight,
          30
        )
      )
    }
  }
})

test_that("the compiled sparse sums accumulate as rowSums() does on any R build", {
  # rows whose sum depends on the accumulator: in double, 1 + 2^-60 is 1 and
  # 2^53 + 1 is 2^53, which a long double with a 64-bit mantissa keeps apart
  row <- c(1L, 1L, 1L, 2L, 2L, 2L, 3L, 3L)
  col <- c(1L, 2L, 3L, 3L, 1L, 2L, 2L, 1L)
  value <- c(1, 2^-60, -1, -2^53, 2^53, 1, 0.1, 0.2)
  n <- 4L
  in_double <- vapply(
    seq_len(n),
    function(r) {
      sum <- 0
      for (v in value[row == r][order(col[row == r])]) {
        sum <- sum + v
      }
      sum
    },
    numeric(1)
  )
  dense <- matrix(0, n, 3)
  dense[cbind(row, col)] <- value
  expect_identical(lk_sparse_row_sums(row, col, value, n, FALSE), in_double)
  if (capabilities("long.double")) {
    expect_identical(
      lk_sparse_row_sums(row, col, value, n, TRUE),
      rowSums(dense)
    )
  }
  # the engine's sums take the accumulator rowSums() takes on this build
  expect_identical(sparse_row_sums(row, col, value, n), rowSums(dense))
  expect_identical(
    sparse_row_sums(row, col, value, n),
    reference_kernels$sparse_row_sums(row, col, value, n)
  )
})

# Inputs that sit exactly on the kernels' comparisons, where a `<` written
# as `<=`, a slack dropped, or a sum taken in another order would show.
test_that("the compiled ink counts agree on points exactly at the margin", {
  slack <- label_index_slack
  # a point whose key equals the lower end of a box's wide run, one exactly
  # `margin` beside a box in a row the box covers whole, and one exactly
  # `margin` above it
  px <- c(10 - 1 - slack, 21, 15, 3, 40, 12)
  py <- c(9, 9, 21, 9, 15, 9)
  rows <- label_row_index(px, py, 2)
  expect_same_kernel(
    package_call(row_box_counts(rows, 10, 0, 20, 20, 1, px, py)),
    reference_call(
      reference_kernels$row_box_counts(rows, 10, 0, 20, 20, 1, px, py)
    )
  )
  # points exactly `margin` from a flat, a vertical and a sloping segment
  sx <- c(0, 30, 40)
  sy <- c(10, 0, 0)
  ex <- c(20, 30, 43)
  ey <- c(10, 20, 4)
  qx <- c(5, 31, 40 + 0.8, 5, 29)
  qy <- c(11, 5, 0 - 0.6, 9, 7)
  rows <- label_row_index(qx, qy, 2)
  expect_same_kernel(
    package_call(row_segment_counts(rows, sx, sy, ex, ey, 1, qx, qy)),
    reference_call(
      reference_kernels$row_segment_counts(rows, sx, sy, ex, ey, 1, qx, qy)
    )
  )
})

test_that("the compiled crossings agree on leaders exactly at their limits", {
  clearance <- label_edge_clearance
  # leaders whose direction equals a range's end, whose length equals the
  # reach, whose bounding box only touches the box, and that pass exactly
  # the clearance from the box
  segment <- list(
    x0 = rep(0, 6),
    y0 = rep(0, 6),
    x1 = c(10, 0, -10, 10, 30, 6),
    y1 = c(0, 10, 0, 10, 26, -8)
  )
  angle <- label_pseudo_angle(segment$y1, segment$x1)
  o <- order(angle)
  rays <- list(
    k = seq_along(angle)[o],
    angle = angle[o],
    length = sqrt(segment$x1^2 + segment$y1^2)[o]
  )
  bbox <- list(
    xmin = pmin(segment$x0, segment$x1) - clearance,
    xmax = pmax(segment$x0, segment$x1) + clearance,
    ymin = pmin(segment$y0, segment$y1) - clearance,
    ymax = pmax(segment$y0, segment$y1) + clearance
  )
  box <- list(
    xmin = c(11, -5, 4, 2),
    ymin = c(-3, 11, 10 + clearance, 1),
    xmax = c(15, 5, 9, 8),
    ymax = c(3, 15, 14, 3)
  )
  js <- 1:4
  from <- c(angle[1], angle[2], angle[4], -2)
  to <- c(angle[1], angle[2], angle[4], 2)
  reach <- c(10, 10, sqrt(200), 0)
  package <- package_call(lk_crossing_pairs(
    rays$k,
    rays$angle,
    rays$length,
    from,
    to,
    js,
    reach,
    js,
    bbox$xmin,
    bbox$xmax,
    bbox$ymin,
    bbox$ymax,
    box$xmin,
    box$ymin,
    box$xmax,
    box$ymax,
    segment$x0,
    segment$y0,
    segment$x1,
    segment$y1,
    clearance
  ))
  reference <- reference_call(
    reference_kernels$crossing_pairs(
      rays,
      from,
      to,
      js,
      reach,
      js,
      bbox,
      box,
      segment
    )
  )
  expect_identical(package$value[c("k", "j")], reference$value)
  expect_identical(package$value$work, reference$work)
  expect_gt(length(reference$value$k), 0)
})

test_that("the compiled scores agree on terms that are arbitrary doubles", {
  # terms that are not multiples of a power of two, so that summing them in
  # another order rounds differently
  withr::with_seed(11, {
    n <- 4000
    within <- stats::runif(n, 0, 50) * 10^stats::runif(n, -3, 3)
    band <- as.double(sample(0:9, n, replace = TRUE))
    violating <- stats::runif(n) < 0.3
    hard <- ifelse(
      violating,
      stats::runif(n, 0, 500) * exp(stats::runif(n, -3, 0)),
      0
    )
    overlap <- ifelse(
      stats::runif(n) < 0.2,
      stats::runif(n, 0, 6) * stats::runif(n, 0, 7),
      0
    )
    crossings <- as.integer(ifelse(
      stats::runif(n) < 0.2,
      sample(1:3, n, replace = TRUE),
      0
    ))
  })
  expect_identical(
    lk_score_candidates(
      within,
      crossings,
      band,
      violating,
      hard,
      overlap,
      0.2 * label_leader_box_cost,
      label_crossing_band,
      30
    ),
    reference_kernels$score_candidates(
      within,
      band,
      violating,
      hard,
      overlap,
      crossings,
      0.2,
      30
    )
  )
})

test_that("the compiled areas and distances carry a NaN through as R does", {
  expect_identical(
    rect_overlap_area(c(0, NaN), 0, c(1, 1), 1, 0, 0, 1, c(NaN, 1)),
    reference_kernels$rect_overlap_area(
      c(0, NaN),
      0,
      c(1, 1),
      1,
      0,
      0,
      1,
      c(NaN, 1)
    )
  )
  expect_identical(
    rect_point_dist(0, 0, 1, 1, c(NaN, 3), c(2, NaN)),
    reference_kernels$rect_point_dist(0, 0, 1, 1, c(NaN, 3), c(2, NaN))
  )
})
