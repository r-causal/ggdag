# The label placer's geometric kernels as they were written in R, before
# they were compiled, kept to check the compiled kernels against. Each one
# counts its work into `reference_kernels$counter` rather than `label_work`.
reference_kernels <- local({
  counter <- new.env(parent = emptyenv())
  counter$work <- 0
  count_label_work <- function(pairs) {
    counter$work <- counter$work + pairs
    invisible()
  }

  label_cell_pairs <- function(index, xmin, ymin, xmax, ymax) {
    cell <- index$cell
    col_from <- pmax(floor(xmin / cell) - index$col0, 0)
    col_to <- pmin(floor(xmax / cell) - index$col0, index$n_cols - 1)
    row_from <- pmax(floor(ymin / cell) - index$row0, 0)
    row_to <- pmin(floor(ymax / cell) - index$row0, index$n_rows - 1)
    n_col <- pmax(0, col_to - col_from + 1)
    n_row <- pmax(0, row_to - row_from + 1)
    n_cell <- n_col * n_row

    # Every (box, cell) pair, walking each box's cell rectangle column-major.
    box <- rep(seq_along(xmin), n_cell)
    k <- sequence(n_cell) - 1
    id <- (col_from[box] + k %/% n_row[box]) *
      index$n_rows +
      row_from[box] +
      k %% n_row[box]

    count_label_work(length(id))
    first <- findInterval(id, index$sorted_cell, left.open = TRUE) + 1L
    last <- findInterval(id, index$sorted_cell)
    count <- pmax(0L, last - first + 1L)
    list(
      box = rep(box, count),
      point = index$order[sequence(count, from = first)]
    )
  }

  sparse_row_sums <- function(row, col, value, n) {
    out <- numeric(n)
    if (length(row) == 0) {
      return(out)
    }
    o <- order(row, col)
    row <- row[o]
    value <- value[o]
    start <- c(TRUE, row[-1L] != row[-length(row)])
    if (all(start)) {
      out[row] <- value
      return(out)
    }
    group <- cumsum(start)
    first <- which(start)
    slot <- seq_along(row) - first[group] + 1L
    sums <- matrix(0, nrow = length(first), ncol = max(slot))
    sums[cbind(group, slot)] <- value
    out[row[first]] <- rowSums(sums)
    out
  }

  label_row_run <- function(index, row, lo, hi) {
    base <- row * index$span
    span <- index$span
    count_label_work(2 * length(row))
    list(
      first = findInterval(
        base + pmin(pmax(lo - index$x0, 0), span),
        index$key,
        left.open = TRUE
      ) +
        1L,
      last = findInterval(base + pmin(pmax(hi - index$x0, 0), span), index$key)
    )
  }

  label_row_pairs <- function(index, lo, hi) {
    height <- index$height
    from <- pmax(floor(lo / height) - index$row0, 0)
    to <- pmin(floor(hi / height) - index$row0, index$n_rows - 1)
    n_row <- pmax(0, to - from + 1)
    query <- rep(seq_along(lo), n_row)
    list(query = query, row = from[query] + sequence(n_row) - 1)
  }

  label_run_points <- function(index, query, first, last) {
    count <- pmax(0L, last - first + 1L)
    list(
      query = rep(query, count),
      point = index$order[sequence(count, from = first)]
    )
  }

  row_box_counts <- function(index, xmin, ymin, xmax, ymax, margin, px, py) {
    n <- length(xmin)
    counts <- integer(n)
    if (n == 0 || length(index$key) == 0) {
      return(counts)
    }
    slack <- label_index_slack
    rows <- label_row_pairs(index, ymin - margin - slack, ymax + margin + slack)
    box <- rows$query
    row <- rows$row
    bottom <- (row + index$row0) * index$height
    interior <- bottom - slack >= ymin[box] &
      bottom + index$height + slack <= ymax[box]
    wide <- label_row_run(
      index,
      row,
      xmin[box] - margin - slack,
      xmax[box] + margin + slack
    )
    measure_from <- wide$first
    measure_to <- wide$last
    inner <- which(interior)
    if (length(inner) > 0) {
      narrow <- label_row_run(
        index,
        row[inner],
        xmin[box[inner]] - margin + slack,
        xmax[box[inner]] + margin - slack
      )
      run <- pmax(0L, narrow$last - narrow$first + 1L)
      counts <- counts + tabulate(rep(box[inner], run), nbins = n)
      # the points between the wide and the narrow ends of a run are measured
      # where they lie, below the narrow run and above it
      held <- run > 0L
      measure_to[inner[held]] <- narrow$first[held] - 1L
      above <- inner[held]
      box <- c(box, box[above])
      measure_from <- c(measure_from, narrow$last[held] + 1L)
      measure_to <- c(measure_to, wide$last[above])
    }
    points <- label_run_points(index, box, measure_from, measure_to)
    b <- points$query
    p <- points$point
    dist <- rect_point_dist(xmin[b], ymin[b], xmax[b], ymax[b], px[p], py[p])
    counts + tabulate(b[dist < margin], nbins = n)
  }

  row_segment_counts <- function(index, x0, y0, x1, y1, margin, px, py) {
    n <- length(x0)
    if (n == 0 || length(index$key) == 0) {
      return(integer(n))
    }
    slack <- label_index_slack
    rows <- label_row_pairs(
      index,
      pmin(y0, y1) - margin - slack,
      pmax(y0, y1) + margin + slack
    )
    s <- rows$query
    bottom <- (rows$row + index$row0) * index$height
    slab_lo <- bottom - margin - slack
    slab_hi <- bottom + index$height + margin + slack
    # the part of each segment within its row's slab, by its parameter
    dy <- y1[s] - y0[s]
    flat <- dy == 0
    t_a <- (slab_lo - y0[s]) / dy
    t_b <- (slab_hi - y0[s]) / dy
    t_from <- pmax(pmin(t_a, t_b), 0)
    t_to <- pmin(pmax(t_a, t_b), 1)
    t_from[flat] <- 0
    t_to[flat] <- 1
    dx <- x1[s] - x0[s]
    x_a <- x0[s] + t_from * dx
    x_b <- x0[s] + t_to * dx
    lo <- pmin(x_a, x_b) - margin - slack
    hi <- pmax(x_a, x_b) + margin + slack
    # a slab the segment does not reach, a flat segment's included, is empty
    lo[t_from > t_to] <- Inf
    run <- label_row_run(index, rows$row, lo, hi)
    points <- label_run_points(index, s, run$first, run$last)
    q <- points$query
    p <- points$point
    count_label_work(length(p))
    dist <- dist_to_edge(px[p], py[p], x0[q], y0[q], x1[q], y1[q])
    tabulate(q[dist < margin], nbins = n)
  }

  rect_point_dist <- function(xmin, ymin, xmax, ymax, px, py) {
    count_label_work(max(length(xmin), length(px)))
    dx <- pmax.int(xmin - px, px - xmax, 0)
    dy <- pmax.int(ymin - py, py - ymax, 0)
    sqrt(dx^2 + dy^2)
  }

  rect_overlap_area <- function(
    axmin,
    aymin,
    axmax,
    aymax,
    bxmin,
    bymin,
    bxmax,
    bymax
  ) {
    count_label_work(max(length(axmin), length(bxmin)))
    overlap_w <- pmax.int(0, pmin.int(axmax, bxmax) - pmax.int(axmin, bxmin))
    overlap_h <- pmax.int(0, pmin.int(aymax, bymax) - pmax.int(aymin, bymin))
    overlap_w * overlap_h
  }

  rect_segment_dist <- function(xmin, ymin, xmax, ymax, x1, y1, x2, y2) {
    n <- length(xmin)
    # the clipping and the four corner distances; the two endpoint distances
    # count themselves
    count_label_work(5 * n)

    p <- list(x1 - x2, x2 - x1, y1 - y2, y2 - y1)
    q <- list(x1 - xmin, xmax - x1, y1 - ymin, ymax - y1)
    enter <- numeric(n)
    exit <- rep(1, n)
    outside <- logical(n)
    for (k in 1:4) {
      zero <- p[[k]] == 0
      # A segment running parallel to this rectangle side lies entirely
      # beyond it when q < 0.
      outside <- outside | (zero & q[[k]] < 0)
      t_hit <- q[[k]] / p[[k]]
      entering <- !zero & p[[k]] < 0
      leaving <- !zero & p[[k]] > 0
      enter[entering] <- pmax.int(enter[entering], t_hit[entering])
      exit[leaving] <- pmin.int(exit[leaving], t_hit[leaving])
    }
    intersects <- !outside & enter <= exit

    dist <- pmin.int(
      rect_point_dist(xmin, ymin, xmax, ymax, x1, y1),
      rect_point_dist(xmin, ymin, xmax, ymax, x2, y2),
      dist_to_edge(xmin, ymin, x1, y1, x2, y2),
      dist_to_edge(xmin, ymax, x1, y1, x2, y2),
      dist_to_edge(xmax, ymin, x1, y1, x2, y2),
      dist_to_edge(xmax, ymax, x1, y1, x2, y2)
    )
    dist[intersects] <- 0
    dist
  }

  # The parts of the engine's closure that the compiled kernels replace, with
  # the closure's state passed in.

  # overlap_entries(): the candidates of a label that overlap each placed box
  # in `js`, with the area of each overlap.
  overlap_entries <- function(index, cand, half_w, half_h, js, box) {
    pairs <- label_cell_pairs(
      index,
      box$xmin[js] - half_w,
      box$ymin[js] - half_h,
      box$xmax[js] + half_w,
      box$ymax[js] + half_h
    )
    k <- pairs$point
    j <- js[pairs$box]
    area <- rect_overlap_area(
      cand$xmin[k],
      cand$ymin[k],
      cand$xmax[k],
      cand$ymax[k],
      box$xmin[j],
      box$ymin[j],
      box$xmax[j],
      box$ymax[j]
    )
    hit <- area > 0
    list(k = k[hit], j = j[hit], area = area[hit])
  }

  # The tail of crossing_entries(), from the angle ranges on.
  crossing_pairs <- function(rays, from, to, q, reach, js, bbox, box, segment) {
    first <- findInterval(from, rays$angle, left.open = TRUE) + 1L
    last <- findInterval(to, rays$angle)
    count <- pmax(0L, last - first + 1L)
    pos <- sequence(count, from = first)
    jq <- rep(q, count)
    near <- rays$length[pos] >= reach[jq]
    pos <- pos[near]
    jq <- jq[near]
    k <- rays$k[pos]
    j <- js[jq]
    near <- bbox$xmin[k] <= box$xmax[j] &
      bbox$xmax[k] >= box$xmin[j] &
      bbox$ymin[k] <= box$ymax[j] &
      bbox$ymax[k] >= box$ymin[j]
    k <- k[near]
    j <- j[near]
    if (length(k) == 0) {
      return(list(k = integer(), j = integer()))
    }
    dist <- rect_segment_dist(
      box$xmin[j],
      box$ymin[j],
      box$xmax[j],
      box$ymax[j],
      segment$x0[k],
      segment$y0[k],
      segment$x1[k],
      segment$y1[k]
    )
    hit <- dist < label_edge_clearance
    list(k = k[hit], j = j[hit])
  }

  # The entries refresh_columns() keeps: those of the boxes that did not
  # move, followed by the new ones.
  refresh_entries <- function(old, moved, overlaps, crossings) {
    keep <- !moved[old$ov_j]
    keep_cr <- !moved[old$cr_j]
    list(
      ov_k = c(old$ov_k[keep], overlaps$k),
      ov_j = c(old$ov_j[keep], overlaps$j),
      ov_area = c(old$ov_area[keep], overlaps$area),
      cr_k = c(old$cr_k[keep_cr], crossings$k),
      cr_j = c(old$cr_j[keep_cr], crossings$j)
    )
  }

  # score_candidates() of one label, with its static tables passed in.
  score_candidates <- function(
    within_static,
    band_static,
    violating_static,
    hard_static,
    overlap,
    crossings,
    dist_weight,
    label_weight
  ) {
    within <- within_static + dist_weight * label_leader_box_cost * crossings
    band <- band_static
    crossed <- crossings > 0 & band < label_crossing_band
    band[crossed] <- band[crossed] + label_crossing_band
    soft <- band * (max(within) + 1) + within
    violating <- violating_static | overlap > 0
    hard <- hard_static + label_weight * overlap
    list(
      total = tiered_score(soft, hard, violating),
      violating = violating,
      within = within,
      band = band,
      crossings = crossings
    )
  }

  environment()
})

# The work a reference kernel call counts, with its value.
reference_call <- function(expr) {
  reference_kernels$counter$work <- 0
  value <- expr
  list(value = value, work = reference_kernels$counter$work)
}

# The work a package kernel call adds to `label_work`, with its value.
package_call <- function(expr) {
  start <- label_work$pairs
  value <- expr
  list(value = value, work = label_work$pairs - start)
}
