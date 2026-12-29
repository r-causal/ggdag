# ggdag 0.3.0

ggdag 0.3.0 is a large release. DAGs are now laid out in time order by
default, labels are placed deterministically, the plotting functions are
rebuilt on the new `geom_dag()` and `aes_dag()`, defaults can be set once for
a session with `ggdag_options_set()`, edges can be drawn with ggarrow and
routed around nodes, and there are new families of `is_*()` and `query_*()`
functions. Several defaults have changed, so plots made with ggdag 0.2.13 can
look different. Where a default changed, the entry says how to get the 0.2.13
behavior back.

## Breaking changes

### Layout

* DAGs without coordinates of their own are now laid out in time order. The
  default `layout` of `tidy_dagitty()` and `as_tidy_dagitty()` is now the
  `layout` option, which defaults to `"time_ordered"` rather than `"nicely"`,
  so `ggdag(dag)` and every quick plotting function draw causes before their
  effects and draw the same picture every time without a seed.
  `node_equivalent_dags()` and `node_equivalent_class()` follow the same
  option rather than defaulting to `"auto"`. Coordinates are now on the scale
  of the time points (1, 2, 3, ...), so code that nudges labels or annotations
  by a fixed amount in data units may need new values. To get the 0.2.13
  layout back, pass `layout = "nicely"` or set it once with
  `ggdag_options_set(layout = "nicely")`; with a `seed` this reproduces the
  coordinates ggdag 0.2.13 gave. For their 0.2.13 layout, pass
  `layout = "auto"` to `node_equivalent_dags()` and `node_equivalent_class()`.

* The automatic time-ordered layout, `time_ordered_coords()` with no `.vars`
  (also reached through `layout = "time_ordered"`), is a new layout engine.
  In ggdag 0.2.13 it assigned each node a time point and spaced the nodes of
  each time point evenly in name order. It now:

  - orders the nodes within each time point to reduce edge crossings;
  - moves nodes off edges that would pass through them (`force_y = TRUE`);
  - moves the outcome one time point later when it shares a time point with
    the exposure (`adjust_exposure_outcome = TRUE`), unless the outcome has
    a `fixed_time` pin, a pinned descendant would end up at the same time
    point as one of its causes, or the exposure would have to move with it;
  - keeps nodes joined by a bidirected edge on one time point, rather than
    treating the edge as directed;
  - places each node that has children as close as possible to its
    earliest child under the default `auto_sort_direction = "right"`, as
    documented (0.2.13 could leave a node several time points before its
    only child).

  Use `time_ordered_coords(force_y = FALSE, adjust_exposure_outcome = FALSE)`
  for nodes spaced evenly within each time point, closest to the 0.2.13
  picture.

* `time_ordered_coords(.vars)`, with the time periods given, still returns
  the evenly spread tibble of coordinates ggdag 0.2.13 returned. It now
  checks its input: a data frame whose time column is not numeric (or a
  `Date` or `difftime`), or that holds a missing or infinite time, is an
  error naming the affected variables; `time_points` given alongside a data
  frame is an error rather than being ignored; and a `time_points` of the
  wrong length is an error rather than a recycling failure or a silent
  misplacement.

* `tidy_dagitty()` no longer writes the layout it computes into the
  `dagitty` object of a DAG that came without coordinates. ggdag 0.2.13 did
  when `layout = "time_ordered"` was named, so `pull_dag()` on such a tidy
  DAG returned a DAG with positions; it now returns the DAG as it was given,
  and the tidy data holds the layout. To keep coordinates in the `dagitty`
  object, give them when the DAG is built, as in
  `dagify(..., coords = time_ordered_coords())`, which `tidy_dagitty()` then
  keeps; rebuild the object from the tidy data with `update_dag()`; or read
  them from the `x` and `y` columns of `pull_dag_data()`, which
  `coords2list()` turns into the list `dagitty::coordinates<-` takes.
  Coordinates a DAG came with, from `dagify(coords = )` or the DAG text, are
  still kept in step with the tidy data.

* `node_canonical()` and `ggdag_canonical()` lay out the canonical DAG
  afresh, so that the latent variables it adds get positions; coordinates
  the input DAG carried are not kept.

* The `"dendrogram"` layout is now rejected, as the `"dendogram"`
  misspelling already was. The dendrogram layout places each node once per
  branch, so a node reachable by more than one path was drawn more than once.

### Labels and text

* `use_labels` is now a logical, and the column to draw is given with the new
  `label` argument. `ggdag(dag, use_labels = "label")` still works with a
  deprecation warning; write `ggdag(dag, use_labels = TRUE)` for the DAG's
  labels, or `use_labels = TRUE, label = my_column` for another column.
  `use_labels` still defaults to `FALSE`.

* Labels are drawn by the new `geom_dag_label_auto()` rather than by
  `geom_dag_label_repel()`. The new geom places labels deterministically,
  clear of nodes, edges, and one another. Labels in `ggdag()` and the quick
  plotting functions are now drawn in black text in a white box with a thin
  border (`label_col` now defaults to `"black"` everywhere; most quick
  plotting functions used `text_col`, white), and their boxes are no longer
  filled with the color of each node's status, adjustment, or path. To
  return to repelled labels, pass `label_geom = geom_dag_label_repel` or set
  `ggdag_options_set(label_geom = geom_dag_label_repel)`.

* `text` now names the column or expression to draw as node text. A logical
  `text = FALSE` still works with a deprecation warning; use
  `use_text = FALSE` instead.

* `geom_dag_text_repel()` and `geom_dag_label_repel()` have new defaults:
  `box.padding = 0.5` (was 0.35), `point.padding = 0.5` (was 1.5),
  `max.iter = 3000` (was 2000), `min.segment.length = 1`, `force_pull = 2`,
  `max.time = 30`, `max.overlaps = Inf`, and `seed = 1234` (these five were
  left to ggrepel's defaults of 0.5, 1, 0.5, 10, and `NA`). Labels now settle
  next to their nodes, every label is drawn, and a plot drawn at the same size
  places its labels the same way every time. Labels are also pushed away from
  the whole drawn node and from invisible points along each drawn edge; set
  `n_edge_points = 0` and `n_node_points = 0` to turn the edge and node
  points off. The 0.2.13 behavior is
  `geom_dag_text_repel(box.padding = 0.35, point.padding = 1.5,
  min.segment.length = 0.5, force_pull = 1, max.time = 0.5, max.iter = 2000,
  max.overlaps = 10, seed = NA, n_edge_points = 0, n_node_points = 0,
  point.size = 1)`, and the same for `geom_dag_label_repel()`.

* `geom_dag_text_repel()` and `geom_dag_label_repel()` gain `stat` and
  `position` arguments before `parse`, so a `parse` passed by position must
  now be named.

* `geom_dag_label()` no longer takes `check_overlap`, which
  `ggplot2::geom_label()` does not support and which had no effect; passing
  it now gives ggplot2's unknown-parameter warning.

### Edges

* Edges stop 2 mm outside the outline of the node at each end, following the
  node's size and shape, rather than a fixed 8 mm from its center (10 mm in
  `ggdag_adjust()`, the d-relationship plots, and
  `ggdag_adjustment_set(shadow = TRUE)`). At the default node size
  `ggdag()` draws as before; larger or smaller nodes no longer have arrowheads
  running into them or floating far from them. A number restores a fixed cap,
  for example `edge_cap = 8` or `ggdag_options_set(edge_cap = 8)`.

* `edge_type = "arc"` in `ggdag()` and the quick plotting functions now bends
  edges by the `curvature` option, 0.3, rather than 0.5, so arcs are
  shallower. `geom_dag_edges_arc()` called directly keeps its default of 0.5.
  Use `ggdag_options_set(curvature = 0.5)` for the 0.2.13 bow.

* Bidirected edges now get an arrowhead at both ends under the `"link"`,
  `"arc"`, and `"diagonal"` edge types, as they already did under the default
  `"link_arc"`. These types drew every edge with one layer and a single head,
  so a bidirected edge looked like a directed one. Such plots now have one
  more layer. Under the ggarrow engine with `edge_route`, the `"link"` type
  routes only its directed edges and draws the bidirected ones as arcs
  beside them, as `"link_arc"` does.

* `geom_dag()`, and so `ggdag()` and the quick plotting functions, now adds
  the node layer before the edge layers. Code that picks layers out of
  `p$layers` by position needs updating.

### Plotting functions

* `ggdag_adjustment_set()`, `ggdag_paths()`, and `ggdag_paths_fan()` now
  default to `shadow = TRUE`, drawing the edges that are blocked or not on an
  open path in light gray rather than leaving them out. Pass `shadow = FALSE`
  for the 0.2.13 picture.

* `ggdag_paths()` colors paths by their new `path_type` (`"direct"`,
  `"backdoor"`, or `"other"`) rather than marking every open path the same
  way, and `ggdag_adjustment_set()` and `ggdag_paths()` list only the levels
  the plot has rows for in their legends.

* `ggdag_equivalent_class()` no longer takes `expand_x`, `expand_y`, or
  `breaks`.

* `scale_adjusted()` now also adds a color scale for the adjustment status,
  as well as the linetype, shape, alpha, and edge alpha scales it added in
  ggdag 0.2.13, and sets an explicit legend `order` on each scale so the
  legends appear in the same order in every session. A plot that maps color
  to something other than the adjustment status alongside `scale_adjusted()`
  should use `scale_adjusted(include_color = FALSE)`. Overriding the shape or
  color scale now needs `guide = guide_legend(order = 1)` as well to keep
  the two in one legend.

### Data returned

* The tidy DAG data no longer has a `circular` column unless a circular
  layout is used (#119).

* `node_dconnected()`, `node_dseparated()`, and `node_drelationship()` add
  the `collider_line` and `adjusted` columns only when `controlling_for` is
  set, as `control_for()` does; ggdag 0.2.13 added them to every result.
  Code that maps `shape = adjusted` on unadjusted output needs to set
  `controlling_for` or drop the mapping. `node_instrumental()` likewise adds
  `adjusted` only when an instrument is conditional on other variables, so
  a DAG with no instrument, or with only unconditional instruments, no
  longer has the column.

* `dag_paths()` and `ggdag_paths()` add a `path_type` column (#137).

* `dag_adjustment_sets()` has new labels in the `set` column for the two
  cases with no variables to list: a DAG with no valid adjustment set and an
  empty adjustment set. `ggdag_adjustment_set()` uses these labels as panel
  titles. A DAG whose backdoor paths no adjustment
  set closes is now labeled "No adjustment set closes every backdoor path"
  (was "{(No Way to Block Backdoor Paths)}"), and the empty adjustment set is
  labeled "{} (no adjustment needed)" (was
  "{(Backdoor Paths Unconditionally Closed)}"). Code that matches on these
  labels needs updating.

* `node_equivalent_dags()` now identifies each equivalent DAG with an
  integer rather than a string, so `ggdag_equivalent_dags()` orders its
  panels 1, 2, ..., 10 rather than 1, 10, 2, ....

* `node_dconnected()`, `node_dseparated()`, and `node_drelationship()` label
  each node of `from` and `to` with its own d-relationship to the other set,
  rather than writing the set-level answer onto every endpoint.

### Analysis results

* `is_confounder()` now requires `z` to be a common cause of `x` and `y`,
  reaching each by a directed path that does not run through the other. It
  previously tested only whether `x` and `y` descended from `z`, so every
  upstream cause of the exposure was reported as a confounder.

* `is_collider()`, `is_downstream_collider()`, `node_collider()`, and
  `ggdag_collider()` count the arrowheads that bidirected edges contribute,
  so a variable with a directed parent and a bidirected partner, or two
  bidirected partners, is now a collider. `control_for()` and
  `activate_collider_paths()` add the path that conditioning on such a
  collider opens, and `ggdag_adjust()` draws it.

* A `dagify()` formula that mixes arrow types now keeps each term's arrow:
  `y ~ x + ~z` gives `x -> y` and `y <-> z`. Previously every term of such a
  formula became bidirected, which changed d-separation and adjustment sets.
  R's parser lets a unary `~` take in the rest of the right-hand side, so
  every term after the tilde is bidirected.

* `activate_collider_paths()`, and with it `control_for()` and
  `ggdag_adjust()`, connects a pair of variables only when adjusting for the
  collider opens a path between them that is otherwise closed, taking all of
  `adjust_for` into account. It adds one row per activated pair. It
  previously connected every pair of the collider's
  ancestors, including a cause and its own descendant, and duplicated rows.

* `as_tidy_dagitty()` on a data frame and `update_dag()` now build the
  `dagitty` object with each edge running from `name` to `to`, as the tidy
  data shows it. ggdag 0.2.13 reversed every directed edge in the rebuilt
  DAG, so adjustment sets, paths, and the other analyses run on it answered
  for the reversed DAG.

### Inputs and errors

* A label naming a variable the DAG does not hold is now an error from
  `dagify()`, `dag_label()`, and `label<-`, rather than being dropped. Labels
  must be a named character vector naming each node at most once.

* `as_tidy_dagitty()` on a data frame gains `exposure`, `outcome`, `latent`,
  `labels`, and `coords` before `seed`, and `saturate` after `layout`, so a
  `seed` or `layout` passed by position must now be named. Its `direction`
  column must hold `"->"`, `"<->"`, or `"--"`.

* `update_dag()` now errors when given arguments other than the DAG, which
  it ignored. Use `update_dag(x) <- value` to install a different `dagitty`
  object.

* `dagify()` errors informatively for anything other than a two-sided
  formula, such as `~x` or `"y ~ x"`, and rejects a node name ending in a
  backslash, which dagitty cannot read.

* Errors, warnings, and messages now use cli and carry ggdag condition
  classes (`ggdag_error`, `ggdag_warning`, and more specific classes such as
  `ggdag_missing_error`) that `tryCatch()` can catch (#191). Their wording
  has changed, so code that matches on message text may need updating.

* The misspelled export `tbl_df.tidy_daggity()` is now
  `tbl_df.tidy_dagitty()`, and the `as.tbl()` and `as_tibble()` methods are
  registered for the `tidy_dagitty` class rather than the misspelled one.

## Deprecations

* `dag()` is deprecated in favor of `dagitty::dagitty()` or `dagify()`. It
  still works and returns the same `dagitty` object, and it will be removed
  in ggdag 0.4.0.

* The `node` and `stylized` arguments of `ggdag()`, `geom_dag()`, and the
  quick plotting functions are deprecated in favor of `use_nodes` and
  `use_stylized`.

* A logical `text` argument is deprecated in favor of `use_text`, and a
  character `use_labels` is deprecated in favor of `use_labels = TRUE` with
  `label` naming the column (see Breaking changes).

## New features

### Building plots

* New `aes_dag()` and `geom_dag()` assemble the edge, node, text, and label
  layers of a DAG plot in one call, and `ggdag()` and the quick plotting
  functions are now built on them (#121). They take `size`, which scales
  nodes, text, labels, and edges together, plus `edge_width`, `edge_cap`,
  `arrow_length`, `use_edges`, `use_nodes`, `use_stylized`, `use_text`,
  `use_labels`, `label_geom` (#133), `label_wrap`, `unified_legend`, and
  `key_glyph`. `geom_dag()` gives an error naming any DAG aesthetic the plot
  doesn't map.
  `ggdag_classic()` gains `use_edges`.

* New options API: `ggdag_options_set()`, `ggdag_options_get()`,
  `ggdag_options_reset()`, and `ggdag_option()` set the defaults of every
  plotting function for a session, including `layout`, `node_size`,
  `text_size`, `label_size`, `text_col`, `label_col`, `edge_width`,
  `edge_cap`, `arrow_length`, `use_*`, `label_geom`, `label_wrap`,
  `edge_type`, `edge_engine`, `edge_route`, `edge_route_options`,
  `curvature`, and the ggarrow ornaments `arrow_head`, `arrow_fins`, and
  `arrow_mid`. `ggdag_defaults` lists them and their built-in values.
  `ggdag_option_proportional()` returns a numeric option rescaled for a
  function whose own default differs from the built-in one. For example, the
  plots that draw adjusted nodes as squares multiply an `edge_cap` option you
  set by 10/8.

* New legend key functions `draw_key_dag_point()`, `draw_key_dag_edge()`,
  `draw_key_dag_collider()`, and `draw_key_dag_combined()` draw compact
  legend keys, including one key showing two nodes joined by an edge. The
  plotting functions use them by default, and `unified_legend = TRUE` (the
  default) merges the node and edge keys into one legend, so legends are
  smaller than in ggdag 0.2.13.

### Layout

* `time_ordered_coords()` gains `fixed_time`, to pin nodes to time points,
  `adjust_exposure_outcome`, `force_y`, and `optimize`. With `.vars` and
  `optimize = TRUE` it returns a layout function that keeps the time periods
  you gave and orders and spaces the nodes within them with the automatic
  layout's engine. A DAG so large that refining the layout would take more
  than a few seconds is spaced evenly with a message.

* `tidy_dagitty()` accepts the result of `time_ordered_coords()` as its
  `layout`, either the coordinates or the layout function, and passes
  arguments named after `time_ordered_coords()` arguments on to it, so
  `ggdag(dag, adjust_exposure_outcome = FALSE)` works. It gains
  `use_existing_coords`.

* The time-ordered layout lays out graphs with a feedback loop across time
  points, still warning that a cyclic graph is not a valid DAG, and reads the
  `node_size`, `curvature`, `edge_type`, and `edge_engine` options so that
  nodes clear the edges as they will be drawn.

* `as_tidy_dagitty()` gains a method for a list of character vectors, one
  per time point, which builds a saturated, time-ordered DAG.

* DAGs given coordinates for only some of their nodes get positions for the
  rest, with a message naming them, rather than missing coordinates.

### Labels

* New `geom_dag_label_auto()`, `geom_dag_label_auto2()` (without a border),
  and `geom_dag_text_auto()` place node labels deterministically, measured on
  the device when the plot is drawn, clear of node discs and squares, drawn
  edges, arrowheads, other labels, and the panel edge, with a leader line
  when a label has to move away from its node. They take `wrap`,
  `max.overlaps`, `min.segment.length`, `gap`, and `parse`, warn when a label
  could not be placed clear, and fall back to the node names when nothing
  maps `label`.

* New `geom_dag_label_repel2()` and `geom_dag_text_repel2()` leave more room
  around each label (`box.padding = 0.75`), and the label version draws no
  border (#132).

* `geom_dag_text_repel()` and `geom_dag_label_repel()` support all current
  ggrepel parameters (#172): `stat`, `position`, `min.segment.length`,
  `force_pull`, `max.time`, `max.overlaps`, `xlim`, `ylim`, `direction`,
  `seed`, and `verbose`, `segment.*` and `point.*` parameters through `...`,
  and `ggrepel::position_nudge_repel()` as well as `nudge_x` and `nudge_y`.
  They also take `node_size`, `n_edge_points`, and `n_node_points`.

* Plots drawn with the automatic label geoms now leave room in the panel for
  the labels, so a label for a node at the edge of the panel is less likely
  to be pushed far from its node or drawn on top of other nodes and edges.

### Edges

* `edge_engine = "ggarrow"` (on `ggdag()`, `geom_dag()`, the quick plotting
  functions, or as an option) draws edges with ggarrow through the new
  `geom_dag_arrow()`, `geom_dag_arrow_arc()`, and `geom_dag_arrows()`. The
  default engine is still ggraph.

* New edge routing under the ggarrow engine: `geom_dag_routed_arrows()`,
  the `edge_route` argument and option (`"straight"`, the default,
  `"spline"`, or `"orthogonal"`), and `edge_route_options()` for the
  routing parameters. Edges are routed around the nodes in their way when the
  plot is drawn, and the automatic label geoms place labels to avoid the
  routed paths.

* Per-edge curvature under the ggarrow engine: `curved()` in a `dagify()`
  formula, `curve_edge()`, and `set_curve_edges()`.

* `geom_dag_edges()` gains `edge_engine`, `edge_route`, and
  `edge_route_options`, and its bidirected arc follows the `curvature`
  option.

* Edge geoms accept `color` and `colour` as aliases for `edge_colour`
  (#166).

* `ggdag_adjustment_set()` gains `collider_lines`, which draws the paths that
  adjusting for a collider activates. By default they are drawn only when no
  adjustment set closes the backdoor paths, since then they help show why no
  set works.
  `ggdag_adjust()` and `ggdag_equivalent_dags()` gain `edge_engine`.

### DAG tools and analysis

* New `dag_saturate()` adds every edge consistent with a DAG's time order,
  and `dag_prune()` removes edges, given as a named character vector or a
  data frame of `name`, `to`, and optionally `direction`.

* New `is_*()` functions test DAG properties: `is_acyclic()`,
  `is_adjustment_set()`, `is_d_separated()`, `is_d_connected()`,
  `is_exogenous()`, `is_instrumental()`, `is_exposure()`, `is_outcome()`,
  `is_latent()`, `is_parent()`, `is_child()`, `is_ancestor()`,
  `is_descendant()`, and `is_adjacent()`.

* New `query_*()` functions return analysis results as tibbles rather than
  tidy DAGs (#185): `query_adjustment_sets()`, `query_paths()`,
  `query_instrumental()`, `query_dseparated()`, `query_dconnected()`,
  `query_colliders()`, `query_exogenous()`, `query_parents()`,
  `query_children()`, `query_ancestors()`, `query_descendants()`,
  `query_markov_blanket()`, and `query_status()`.

* New `edge_backdoor()` classifies each edge by the paths it lies on:
  direct causal paths, backdoor paths, other paths, or `"both"` for an edge
  shared by paths of more than one kind (#137).

* New `query_conditional_independence()`, `test_conditional_independence()`,
  and `ggdag_conditional_independence()` find, test against data, and plot
  the conditional independencies a DAG implies (#139, #170).

* New causal quartet DAGs `quartet_collider()`, `quartet_confounder()`,
  `quartet_mediator()`, `quartet_m_bias()`, and `quartet_time_collider()`,
  with their `ggdag_quartet_*()` plots, from D'Agostino McGowan, Gerke, and
  Barrett (2023) (#171).

* `scale_adjusted()` gains `include_linetype`, `include_shape`,
  `include_color`, and `include_alpha`, each `TRUE` by default, to leave out
  the scale it names, and `breaks`.

* `tidy_dagitty` objects gain a `rename()` method, print through pillar, and
  keep grouping added with `group_by()` when their data is rebuilt.

## Minor improvements and bug fixes

* Nodes with no edges are kept by `tidy_dagitty()`, `as_tidy_dagitty()`, the
  layouts, and `as_tbl_graph()`. `tidy_dagitty()` no longer fails on a DAG
  with no edges (#159), and `dag_paths()` no longer fails when no open path
  exists (#180). The `geom_dag_edges_*()` layers draw an empty layer for a
  DAG with no edges.

* `tidy_dagitty()` warns, naming the cycle, when a graph has one.

* The `seed` argument of `tidy_dagitty()` and `as_tidy_dagitty()` no longer
  changes the session's random numbers: the generator is restored when the
  call returns.

* `dagify()` and the tidying functions quote node names that dagitty cannot
  read unquoted, such as names with spaces or accents, so they round-trip.

* `dag()` accepts a character vector of statements, as documented.

* `coords2df()` reads the names of the coordinate list rather than assuming
  `x` comes first.

* Building a node-only DAG from a data frame whose `to` column is logical, as
  in `data.frame(name = c("a", "b"), to = NA)`, no longer fails.

* `update_dag()`, and every function that rebuilds a DAG from its data, such
  as a dplyr verb on a tidy DAG, keeps the DAG's labels.

* Node layers draw each variable once per panel. A node with several edges
  has a row per edge, and where an edge-level column such as `path` was
  mapped to a color, an unmarked copy could hide the marked one, so a node
  on an open path in `ggdag_paths()` could be drawn in the shadow color.

* `ggdag_adjustment_set()` keeps the adjustment the DAG carries when no
  adjustment set closes the backdoor paths, rather than drawing every node
  as unadjusted. `geom_dag_collider_edges()` no longer takes its color from
  the plot's color mapping.

* `geom_dag_node()` draws a shape given by name, such as
  `shape = "circle filled"`, as the shape it names. It handed the name to
  grid, which drew its first letter.

* `ggdag_markov_blanket()` draws node text once, so `use_text = FALSE` hides
  it.

* `ggdag_status()`, `ggdag_instrumental()`, `ggdag_equivalent_dags()`,
  `ggdag_equivalent_class()`, `ggdag_canonical()`, `ggdag_drelationship()`,
  `ggdag_dseparated()`, and `ggdag_dconnected()` pass `...` on to
  `tidy_dagitty()` as documented. `node_dseparated()`,
  `node_drelationship()`, and `node_equivalent_class()` gain `...`.

* `node_canonical()` and `ggdag_canonical()` no longer lay out the input DAG
  before laying out its canonical form, and they keep the input's labels.
  `ggdag_canonical()` draws labels in black like the other plotting
  functions.

* `node_parents()`, `node_children()`, `node_ancestors()`,
  `node_descendants()`, `node_markov_blanket()`, and `node_adjacent()` handle
  a `.var` with more than one variable, as documented.

* `is_collider()` and `is_downstream_collider()` no longer recurse, which
  made `node_collider()`, `ggdag_collider()`, and `control_for()` hang on
  chain-like DAGs, and the collider functions read the DAG's edges once
  rather than querying dagitty per variable.

* `node_collider()`, `node_equivalent_dags()`, `node_equivalent_class()`,
  and `dag_paths()` return the same result when applied to their own
  output.

* `node_equivalent_dags()` no longer duplicates rows when its input carries
  extra columns such as `label`, and `node_equivalent_class()` works on DAGs
  with no edges, no longer marks a bidirected edge reversible, and matches
  edges on their endpoints rather than on pasted names.

* `activate_collider_paths()` warns when `dagitty::paths()` reaches its
  enumeration limit, no longer fails when the two variables are in
  disconnected parts of the DAG, and rejects `...` when its input is already
  tidy, where it was silently ignored.

* `ggdag_adjust()` errors when no adjusting variable is set, as it intended.
  `dag_adjustment_sets()` and `ggdag_adjustment_set()` raise
  `ggdag_missing_error` when the exposure or outcome is not set.

* `dag_paths()` no longer adds a duplicate row for the exposure or outcome,
  which drew nodes and labels twice in `ggdag_paths()`; matches path edges by
  edge type as well as by node pair, so a directed and a bidirected edge
  between the same nodes are kept apart; and errors when the exposure or
  outcome has more than one element.

* `geom_dag_edges_fan()` fans only edges that join the same pair of nodes.
  Edges with no node in common could be curved apart, depending on the
  spelling of the node names.

* `geom_dag_text()` and `geom_dag_label()` use a `stat` supplied by the
  caller and honor a `label` mapping made at the plot level.

* `geom_dag_text_repel()` and `geom_dag_label_repel()` honor
  `segment.colour`, avoid nodes whose label is missing, and accept `xend`
  and `yend` without an unknown-aesthetic warning.

* `theme_dag()`, `theme_dag_blank()`, `theme_dag_grid()`, `theme_dag_grey()`,
  `theme_dag_grey_grid()`, and their `gray` aliases let `...` override an
  element the theme sets, which failed with a duplicate-argument error, and
  facet labels are no longer clipped (#173).

* A pair of nodes level to within floating-point noise, such as two nodes of
  a circle layout, is drawn level rather than at opposite ends of the
  panel.

* Corrected documentation: the `time_points` default of
  `time_ordered_coords()`, the Colliders, Variable Status, and Equivalent
  DAGs and Classes help pages, and the `pull_dag()` example.

* When a `tidy_dagitty` is printed, the summary above its rows labels latent
  variables "Latent" (was "Latent Variable"), and its header line now reads
  `` A `dagitty` DAG with: 2 nodes and 1 edge `` (was "A DAG with 2 nodes and
  1 edges"). After `dag_adjustment_sets()`, the summary also lists the
  adjustment sets, as in "1 set: {} (no adjustment needed)", or prints "none
  (no set closes every backdoor path)" when there is no such set. After
  `dag_paths()` on a DAG with an exposure and an outcome, it lists the open
  paths between them, as in "1 open path: {x -> y}", or prints "0 open paths"
  when every path between them is closed.

* `ggdag_instrumental()` titles its panel "No instrumental variables" (was
  "{No instrumental variables present}") when the DAG has no instrumental
  variable.

## Dependencies

* ggdag now contains compiled code: the label placement engine of the
  automatic label geoms is C++ compiled through cpp11, so installing ggdag
  from source needs a C++ compiler.

* ggdag now requires R >= 4.1.0 (was 3.4.0) and imports cli (>= 3.4.0),
  lifecycle (>= 1.0.3), and ggarrow (>= 0.2.1). It requires
  ggplot2 >= 3.5.0 (was 3.0.0), dplyr >= 1.1.1, and ggrepel >= 0.9.7. bench
  and ragg are new suggested packages, and testthat >= 3.2.0 is suggested.

# ggdag 0.2.13

# ggdag 0.2.12
* Patch tests for false positives in new ggraph version

# ggdag 0.2.11

* Internal update to address upcoming changes in ggplot2 (#125, thanks @teunbrand)
* Implemented automatic time-ordered coordinates for `time_ordered_coords()` and `layout` (#115)
* Added `geom_dag_label()` to complement `geom_dag_text()` and the repel functions (#116)
* Added `pull_dag()` and `pull_dag_data()` to extract DAG components, `update_dag()` and `update_dag_data()` to update DAG components, and `as_tidy_dagitty()` to construct DAGs from data frames (#117). Thanks to @lorenzoFabbri for inspiring some of the data-to-dag code in #90.

# ggdag 0.2.10
* Fixed bug where ggdag was using wrong `left_join()` interface with dplyr 1.1.0 (#110)

# ggdag 0.2.9
* Fixed bugs in instrumental functions for complex and non-existent IVs (#99)
* Updated URLs to new r-causal GitHub repository (#94)

# ggdag 0.2.8
* Added new function `time_ordered_coords()` for calculating time-ordered coordinates (#88)
* Addressed changes requested by CRAN, other changes in tidyverse (#87, #86, #85)

# ggdag 0.2.7
* Fixed various bugs in calculating and visualizing paths (#75)
* Fixed breaking changes from the upcoming release of ggplot2 3.4.0 (#79)
* `size` is now deprecated for `geom_dag_collider_edges()` in favor of `linewidth`, related to #79.

# ggdag 0.2.6
* Fixed CRAN errors

# ggdag 0.2.5
* Fixed issue with `dag_adjustment_sets()` when `width` option was low by extracting adjustment sets directly (#70)
* Fixed issue with `tidy_dagitty()` that missed nodes with no edges attached. May cause minor breaking changes in randomized layouts. (#68)
* Added the `limit` argument to `dag_paths`, `ggdag_paths`, and `ggdag_paths_fan` (see `dagitty::paths`) (#65).

# ggdag 0.2.4
* `tidy_dagitty()` no longer allows the dendogram layout type (#62)
* `scale_adjusted()` now correctly aligns legend types (#61)
* ggdag no longer loads ggplot2 via `Depends`, instead importing it internally (#57).

# ggdag 0.2.3
* Update vdiffr to be explicitly conditional (#51)
* Fixed bug in `activate_collider_paths()` that causes an error where a collider had a high number of ancestors (#49)
* Fixed bug in `node_equivalent_dags()` where extra columns did not get joined to new tidy DAG (#40)

# ggdag 0.2.2
* Added vdiffr tests, as well as a basic test file for every `.R` file. (#27)
* Updated roxygen2 version (#29)
* Fixed bugs in `dag_paths()` and `geom_dag_edges_fan()` (#31)
* Removed use of `use_defaults()` `ggproto` method in `GeomDAGEdge` (#33)
* Use `ggplot2::expansion()` instead of `expand_scale()` when ggplot2 version is at least `3.3.0` and removed local version of `expand_scale()` (#34)

# ggdag 0.2.1
* Fixed bug in `ggdag_collider()` where the aesthetics were flipped for the colors but not the labels (issue #15, b72e34b)
* Used `as.character.default()` directly for working with characters to avoid dispatch error when the formula.tools package is attached (issue #17, 0f32bb4)

# ggdag 0.2.0
* Fixed compatibility issue with ggraph 2.0.0 by changing to `strength` parameter in curved geoms
* Fixed join bug in `node_equivalent_class()` that didn't account for the way dagitty returns DAGs with no direction
* Fixed join bug in `node_equivalent_class()` that didn't check `to` node
* Implemented `is_false()` to avoid dependency on R 3.5.0
* improved edge lengths
* add `{}` to adjustment set names to reflect convention
* Set nodes to be unstyled by default
* Changed default themes and scales to be more like base ggplot2
* Added a `NEWS.md` file to track changes to the package.


# ggdag 0.1.0
* Initial release
