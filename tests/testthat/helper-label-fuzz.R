# Synthetic placement problems unlike the drawn scenes, built in millimetres
# for `place_dag_labels()` itself, so they place the same way on every
# platform and with every font: nodes on and off a lattice that falls on the
# spatial index's cell borders, panels offset from the origin or into
# negative coordinates, wide and tiny panels, nodes at the same position,
# square nodes, labels larger than the panel, labels without edges, and odd
# weights. Each seed draws one problem from its own RNG stream, so the
# caller's stream is untouched.
label_fuzz_scene <- function(seed) {
  withr::with_seed(seed, label_fuzz_draw())
}

label_fuzz_draw <- function() {
  panel <- list(
    c(100, 70),
    c(160, 110),
    c(60, 40),
    c(480, 60),
    c(50, 300),
    c(300, 220),
    c(25, 18)
  )[[sample(7, 1)]]
  origin <- list(
    c(0, 0),
    c(-137.5, -80),
    c(-panel[1], -panel[2]),
    c(1000, 2000),
    c(-5, -10),
    c(0.3, 0.7)
  )[[sample(6, 1)]]
  n <- sample(c(1:6, 8, 10, 12, 14), 1)
  step <- sample(c(0, 2.5, 5, 10), 1)
  px <- stats::runif(n, 0.08, 0.92) * panel[1]
  py <- stats::runif(n, 0.08, 0.92) * panel[2]
  if (step > 0) {
    px <- round(px / step) * step
    py <- round(py / step) * step
  }
  if (n > 2 && stats::runif(1) < 0.25) {
    px[2] <- px[1]
    py[2] <- py[1]
  }
  x <- origin[1] + px
  y <- origin[2] + py
  rad <- if (stats::runif(1) < 0.5) {
    rep(sample(c(1, 2.5, 4, 6, 9), 1), n)
  } else {
    stats::runif(n, 0.5, 8)
  }
  nodes <- data.frame(x = x, y = y, radius = rad)
  if (stats::runif(1) < 0.3) {
    nodes$square <- stats::runif(n) < 0.5
    nodes$outline <- ifelse(stats::runif(n) < 0.5, rad * 1.1, NA_real_)
  }
  wide <- stats::runif(1) < 0.15
  w <- if (wide) {
    stats::runif(n, 0.6, 1.4) * panel[1]
  } else {
    stats::runif(n, 6, 45)
  }
  h <- sample(c(4.5, 6, 9, 14, 22), n, replace = TRUE)
  if (step > 0 && stats::runif(1) < 0.5) {
    w <- round(w / 5) * 5 + 5
    h <- round(h / 5) * 5 + 5
  }
  keep <- if (n > 1 && stats::runif(1) < 0.3) {
    sort(sample(n, max(1, n - 1 - (n > 3))))
  } else {
    seq_len(n)
  }
  labels <- data.frame(
    id = paste0("L", keep),
    x = x[keep],
    y = y[keep],
    width = w[keep],
    height = h[keep],
    stringsAsFactors = FALSE
  )
  m <- if (n < 2 || stats::runif(1) < 0.1) {
    0
  } else {
    sample(seq_len(min(2 * n, choose(n, 2))), 1)
  }
  edges <- data.frame(
    edge_id = character(),
    x = numeric(),
    y = numeric(),
    stringsAsFactors = FALSE
  )
  if (m > 0) {
    pairs <- t(utils::combn(n, 2))
    pairs <- pairs[sample(nrow(pairs), m), , drop = FALSE]
    parts <- lapply(seq_len(m), function(e) {
      i <- pairs[e, 1]
      j <- pairs[e, 2]
      d <- sqrt((x[j] - x[i])^2 + (y[j] - y[i])^2)
      if (d <= rad[i] + rad[j] + 1) {
        return(NULL)
      }
      t <- seq(rad[i], d - rad[j], by = 0.5) / d
      if (length(t) < 2) {
        return(NULL)
      }
      data.frame(
        edge_id = paste0("e", e),
        x = x[i] + t * (x[j] - x[i]),
        y = y[i] + t * (y[j] - y[i]),
        stringsAsFactors = FALSE
      )
    })
    parts <- parts[!vapply(parts, is.null, logical(1))]
    if (length(parts)) {
      edges <- do.call(rbind, parts)
    }
  }
  r0 <- stats::median(rad)
  inset <- min(0.5 * r0, 0.25 * min(panel))
  bounds <- c(
    origin[1] + inset,
    origin[2] + inset,
    origin[1] + panel[1] - inset,
    origin[2] + panel[2] - inset
  )
  args <- list(
    labels = labels,
    nodes = nodes,
    edges = edges,
    bounds = bounds,
    gap = sample(c(2, 1.5, 0.5, 4), 1, prob = c(0.6, 0.2, 0.1, 0.1)),
    reach = sample(c(1.5 * r0, Inf, 3 * r0), 1, prob = c(0.75, 0.1, 0.15)),
    leader = sample(c(5, 0, 2, 12, Inf), 1, prob = c(0.6, 0.1, 0.1, 0.1, 0.1))
  )
  u <- stats::runif(1)
  default <- c(
    node = 100,
    edge = 12,
    arrow = 40,
    label = 30,
    bounds = 60,
    prefer = 0.01,
    dist = 0.2,
    soft = 1,
    own = 1
  )
  if (u < 0.08) {
    args$weights <- replace(default, "dist", 0)
  } else if (u < 0.16) {
    args$weights <- default[1:6]
  } else if (u < 0.22) {
    args$weights <- replace(default, "prefer", -0.01)
  } else if (u < 0.28) {
    args$weights <- replace(default, c("edge", "label", "soft", "own"), 0)
  }
  if (stats::runif(1) < 0.1) {
    args$n_angles <- sample(c(1L, 4L, 8L), 1)
    args$n_rings <- sample(c(1L, 2L, 5L), 1)
    args$n_rays <- sample(c(4L, 12L, 72L), 1)
  }
  args
}

# Place one fuzz problem, with any further engine arguments.
place_fuzz_scene <- function(scene, ...) {
  do.call(place_dag_labels, c(scene, list(...)))
}

# What each label of a placement still hits, as `makeContent()` counts it
# after placement, with the boxes and the leader segments the counts were
# formed from.
label_fuzz_faults <- function(scene, placed) {
  labels <- scene$labels
  boxes <- data.frame(
    xmin = placed$x - labels$width / 2,
    ymin = placed$y - labels$height / 2,
    xmax = placed$x + labels$width / 2,
    ymax = placed$y + labels$height / 2
  )
  radius <- nearest_node_radius(labels$x, labels$y, scene$nodes)
  leaders <- label_leader_segments(
    boxes,
    labels$x,
    labels$y,
    radius,
    scene$leader %||% Inf
  )
  leaders$node <- nearest_node_index(labels$x, labels$y, scene$nodes)
  list(
    counts = label_box_overlap_counts(
      boxes,
      scene$nodes,
      scene$edges,
      scene$bounds,
      leaders
    ),
    boxes = boxes,
    leaders = leaders
  )
}
