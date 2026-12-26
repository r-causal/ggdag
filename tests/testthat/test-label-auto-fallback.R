# Where the automatic label placer leaves a label it cannot place clear.
#
# A label with no admissible spot is left on its least-bad one, and a box
# over a node hides the node, where one over an edge or another label leaves
# the node to be read. So a label left violating sits clear of the nodes and
# inside the panel whenever it has such a spot that leaves every resolved
# label as it is and overlaps no more labels than its spot over the node,
# and the resolved labels keep every property.

# The number of pairs of `boxes`, a data frame with columns `xmin`, `ymin`,
# `xmax`, and `ymax`, that overlap.
box_overlap_pairs <- function(boxes) {
  pairs <- which(upper.tri(diag(nrow(boxes))), arr.ind = TRUE)
  a <- boxes[pairs[, 1], ]
  b <- boxes[pairs[, 2], ]
  sum(
    rect_overlap_area(
      a$xmin,
      a$ymin,
      a$xmax,
      a$ymax,
      b$xmin,
      b$ymin,
      b$xmax,
      b$ymax
    ) >
      0
  )
}

test_that("a label left unresolved is drawn off the nodes when it can be", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  # long labels at 4 x 3 leave every one of these labels unresolved, and
  # there is room off the nodes for only some of them: moved off the nodes
  # all together, they lie over one another. Labels move off the nodes as
  # long as each overlaps no more labels where it goes than where it was.
  placer <- place_dag_labels
  scenes <- list(
    list(seed = 6, n = 10),
    list(seed = 5, n = 14)
  )
  for (scene in scenes) {
    dag <- random_label_dag(scene$seed, scene$n, style = "long")
    name <- sprintf("%d long labels, seed %d", scene$n, scene$seed)
    plot <- ggdag(dag, use_labels = TRUE) + theme_dag()
    drawn <- label_property_draw(plot, c(4, 3))
    expect_label_properties(
      drawn,
      name,
      unname(label_property_expected(label(dag)))
    )
    kept <- local({
      local_mocked_bindings(
        place_dag_labels = function(...) placer(..., fallback = FALSE)
      )
      label_property_draw(plot, c(4, 3))
    })

    panel <- drawn$panels[[1]]
    faults <- label_property_faults(panel)
    unresolved <- panel$counts > 0
    expect_gt(sum(unresolved), 0)
    expect_false(any(faults$any & !unresolved), label = name)

    kept_panel <- kept$panels[[1]]
    kept_faults <- label_property_faults(kept_panel)
    expect_lt(
      sum(faults$box_node & unresolved),
      sum(kept_faults$box_node & kept_panel$counts > 0),
      label = paste(name, "unresolved labels over a node")
    )
    expect_lte(
      box_overlap_pairs(label_property_boxes(panel)),
      box_overlap_pairs(label_property_boxes(kept_panel)),
      label = paste(name, "overlapping pairs")
    )
  }
})

# The least distance from the leaders of the labels `from` to the boxes of the
# labels `onto`, a label's own box aside, in what `label_fuzz_faults()`
# returns.
fuzz_leader_box_dist <- function(faults, from, onto) {
  from <- from[!is.na(faults$leaders$x0[from])]
  pairs <- expand.grid(leader = from, box = onto)
  pairs <- pairs[pairs$leader != pairs$box, , drop = FALSE]
  if (nrow(pairs) == 0) {
    return(Inf)
  }
  boxes <- faults$boxes[pairs$box, ]
  leaders <- faults$leaders[pairs$leader, ]
  min(rect_segment_dist(
    boxes$xmin,
    boxes$ymin,
    boxes$xmax,
    boxes$ymax,
    leaders$x0,
    leaders$y0,
    leaders$x1,
    leaders$y1
  ))
}

test_that("moving a label off the nodes leaves every resolved label as it is", {
  # synthetic problems that leave labels over nodes beside labels placed
  # clear, where a move of the first could disturb the second; in some the
  # fallback finds no spot that disturbs nothing, and moves nothing
  skip_if_slow()
  no_edges <- data.frame(edge_id = character(), x = numeric(), y = numeric())
  for (seed in c(16, 29, 39, 122, 980)) {
    scene <- label_fuzz_scene(seed)
    name <- sprintf("fuzz seed %d", seed)
    kept <- place_fuzz_scene(scene, budget = Inf, fallback = FALSE)
    placed <- place_fuzz_scene(scene, budget = Inf)
    before <- label_fuzz_faults(scene, kept)
    after <- label_fuzz_faults(scene, placed)
    resolved <- before$counts == 0
    moved <- which(placed$x != kept$x | placed$y != kept$y)
    expect_true(any(resolved) && !all(resolved), label = name)

    # the resolved labels stay where they were, and still hit nothing
    expect_identical(placed[resolved, ], kept[resolved, ], label = name)
    expect_identical(after$counts[resolved], before$counts[resolved])

    # each moved label covers no node and stays inside the panel, which a box
    # slid against the panel edge and rebuilt from its center may miss by a
    # rounding error
    bounds <- scene$bounds + c(-1, -1, 1, 1) * 1e-9
    for (k in moved) {
      expect_identical(
        label_box_overlap_counts(
          after$boxes[k, ],
          scene$nodes,
          no_edges,
          bounds
        ),
        0L,
        label = paste(name, "label", placed$id[k])
      )
    }

    # no moved label's leader runs through a resolved box, and no moved box
    # comes within the edge clearance of a resolved leader
    expect_gt(fuzz_leader_box_dist(after, moved, which(resolved)), 0)
    expect_gte(
      fuzz_leader_box_dist(after, which(resolved), moved),
      label_edge_clearance
    )
  }
})

test_that("moving labels off the nodes makes no more labels overlap", {
  # synthetic problems in which several labels are left over nodes and the
  # spots off the nodes they can take lie over one another or over other
  # unresolved labels; a label moves only to a spot that overlaps no more
  # boxes than its spot over the node does, so the moves never add an
  # overlapping pair, while labels still move off the nodes
  skip_if_slow()
  moved <- 0
  for (seed in c(4, 9, 10, 13, 122, 980)) {
    scene <- label_fuzz_scene(seed)
    name <- sprintf("fuzz seed %d", seed)
    kept <- place_fuzz_scene(scene, budget = Inf, fallback = FALSE)
    placed <- place_fuzz_scene(scene, budget = Inf)
    expect_lte(
      box_overlap_pairs(label_fuzz_faults(scene, placed)$boxes),
      box_overlap_pairs(label_fuzz_faults(scene, kept)$boxes),
      label = paste(name, "overlapping pairs after the moves")
    )
    moved <- moved + sum(placed$x != kept$x | placed$y != kept$y)
  }
  expect_gt(moved, 0)
})

test_that("the fallback moves each label to its best spot off the nodes", {
  # the placements of the same problems, which each move a label to the
  # least-bad of the spots it may take
  expected <- readRDS(test_path("fixtures", "label-fuzz-fallback.rds"))
  for (seed in names(expected)) {
    placed <- place_fuzz_scene(label_fuzz_scene(as.numeric(seed)))
    expect_identical(placed$id, expected[[seed]]$id, label = seed)
    expect_identical(placed$anchor, expected[[seed]]$anchor, label = seed)
    expect_equal(placed$x, expected[[seed]]$x, tolerance = 1e-9, label = seed)
    expect_equal(placed$y, expected[[seed]]$y, tolerance = 1e-9, label = seed)
  }
})
