# jarl-ignore-file undesirable_operator: place_dag_labels() keeps its search state in closures that update it with `<<-`

# Deterministic placement engine for DAG node labels. All functions are pure:
# they take plain coordinate data frames in mm and return values without
# touching tidy_dagitty objects, graphics devices, or the RNG.

# Clearance margins in mm between a candidate label box and each obstacle
# class. A box closer than the margin to an obstacle counts as violating even
# when it does not overlap it, so labels keep a visible gap from drawn ink.
# The node margin is the hard minimum between an admissible box and any
# node, and the `gap` of place_dag_labels() only the clearance candidates are
# generated at: a slid or off-grid box may sit nearer its node than `gap`,
# down to this margin. A label with no admissible box is left on its
# least-bad one, which can be nearer, and is reported. The margin stays
# below the default `gap` so a ring 1 candidate, whose clearance from its
# own node disc is exactly `gap`, is never penalized against that disc; a
# node drawn as a square is measured as the square, whose corners reach past
# the disc, so a diagonal ring 1 candidate can violate against its own
# square node. The edge margin stays small so labels can settle beside
# edges in tight layouts; the arrow margin is larger because arrowheads are
# drawn wider than the edge stroke.
label_node_clearance <- 0.5
label_edge_clearance <- 1
label_arrow_clearance <- 2

# Length in mm of the arrowhead zone at the end of every edge polyline. The
# points of a path within this distance of its last point are measured with
# the arrow margin rather than the edge margin, so a box keeps further from
# the drawn head than from the stroke leading up to it. This is a millimetre
# calibration of where the wider margin applies; the drawn head itself is
# shorter.
label_arrow_zone <- 5

# Soft comfort zone in mm around node discs other than a label's own node.
# A box inside this zone is not violating, but its penetration depth is
# penalized (per the `soft` weight) so labels drift away from foreign discs
# when an equally near spot is free of them.
label_soft_margin <- 8

# Off-grid candidates fill the space between the disc and each reach
# threshold at this many clearance steps per threshold, on evenly spaced rays.
# Beyond the reach itself, a few sparser levels at these multiples of the
# reach give a label somewhere to go when nothing nearer is admissible.
label_reach_steps <- 8L
label_far_reach <- c(1.5, 2, 3)

# A leader is priced at its own length, from the disc edge to the box, and a
# leader that crosses drawn ink, a node disc, or another label's box is
# priced as though it were longer still: each ink point within the edge
# margin of the leader adds this many mm to its length, each disc it crosses
# adds this multiple of that disc's radius, and each box it crosses adds this
# many mm. The ink points are sampled every 0.5 mm, so an edge crossing puts
# about four of them within the margin and costs about 16 mm of leader. At
# 2 mm per point a short leader over an edge still beat a longer one over
# open space often enough to leave the very big scene with a third more
# crossings and leaders a fifth longer on average.
label_leader_ink_cost <- 4
label_leader_disc_cost <- 4
label_leader_box_cost <- 20

# A leader that runs through another node or within the edge margin of
# another label's box makes the label read as that node's, or hides behind
# that label, so beyond its price such a candidate is raised this many
# proximity bands: past every band a candidate can otherwise reach (an
# occluding candidate beyond the occlusion gate that also pays the
# ownership demotion sits in band 6), so it is taken only when the label has
# no admissible spot whose leader crosses nothing.
label_crossing_band <- 7

# A box that covers only the mid-run of drawn edges, touching no node disc,
# no arrowhead zone, no other label's box, and no panel border, is
# admissible in a tier of its own: below every clear spot within this many
# reaches of the label's own disc and above every clear spot beyond that.
# At the default node size a reach is 9 mm, so the gate sits at 45 mm. The
# accepted pictures carry no clear leader over 36 mm, and the flights the
# tier ends were 46 to 82 mm, so five reaches separates the two. Four
# reaches (36 mm) moves a pinned ten-node 4 x 3 leader of 36.1 mm, and
# three (27 mm, the local grid's own extent) gives the shortest leaders at
# 7 x 5 but puts two boxes on edges at 10 x 6 where clear 17 and 27 mm
# leaders were accepted. The price of a box in the tier is the leader's own
# price for the same ink, `label_leader_ink_cost` per sampled point within
# the box's margin, so a box crossing one edge beats a box lying along it.
label_occlusion_reach <- 5

# A box slid back inside the panel stops this far, in mm, inside the border
# rather than exactly on it. A slide computes the box limit as
# xmin + (bound - xmin), which floating-point addition need not return as
# exactly bound, and the box is later rebuilt from its centre and width, so
# a box slid exactly to the border can read as a hair outside it. The nudge
# is invisible on the page and far larger than that rounding.
label_slide_nudge <- 1e-9

# The local-improvement sweeps stop as soon as one changes nothing; this caps
# them so placement always terminates in bounded time. The repair rounds
# that follow are capped the same way, as is the number of blocked spots one
# label tries to take over from another.
label_max_sweeps <- 10L
label_max_repairs <- 5L
label_max_ejections <- 50L

# The work the placement engine does is counted as the elementwise pair
# evaluations of its geometric primitives (a box against a point, a box
# against a box, a segment against a point or a box, and a cell probe of a
# spatial index), each weighted by its cost: a segment against a box costs
# seven. The count depends on the inputs alone, so stopping at a budget of it
# is deterministic. It follows the engine's time on a scene of a given size
# closely, but not at one rate across sizes: about a twentieth of a
# microsecond per evaluation on scenes of up to about 80 labels, and about
# 0.3 microseconds on a scene of 1000, where the work done for each label
# outside the counted comparisons comes to dominate.
label_work <- new.env(parent = emptyenv())
label_work$pairs <- 0

count_label_work <- function(pairs) {
  label_work$pairs <- label_work$pairs + pairs
  invisible()
}

# The budget grows with the label count as `label_work_rate * n^1.43`, the rate
# the work of the saturated scenes grows at, rounded down to a whole multiple of
# 1024 pairs so that a math library's power function, which may be a unit in the
# last place off, gives the same budget on every platform. It is never more than
# the cap, which holds the engine on a 1000-node scene drawn at 7 x 5 inches to
# a little over the 30-second time limit geom_dag_label_repel() sets on ggrepel
# by default: about 39 seconds of CPU time on a loaded machine. The cap is
# reached from about 200 labels. Nor is it less than the floor, seven times the
# most work any calibration scene in helper-label-budget.R needs (the pinned
# fixture scenes, the canonical DAGs, and the labeled quick plots, at 7 x 5 and
# 4 x 3 inches) but one, the 30-node spline scene at 4 x 3, which needs twice
# the work of any other. The floor is set that high so that crowded plots of up
# to 50 labels are searched in full: the random DAG of 50 nodes of the recorded
# corpus, drawn at 7 x 5 inches, needs 90 percent of it, and the dense DAG of 80
# nodes at that size needs a third more than it.
label_work_fixture <- 1.35e7
label_work_floor <- 7 * label_work_fixture
label_work_rate <- 6e4
label_work_power <- 1.43
label_work_cap <- 1.2e8

#' The work budget of the label placement engine
#'
#' @param n Number of labels.
#' @return Numeric, the budget for each `n`, in the pair evaluations
#'   `label_work` counts.
#' @noRd
label_work_budget <- function(n) {
  pmin(
    pmax(
      label_work_floor,
      1024 * floor(label_work_rate * n^label_work_power / 1024)
    ),
    label_work_cap
  )
}

# Spacing in mm of the fallback candidate grid over the panel, built only
# for a label whose rays all end on obstacles or other labels.
label_grid_spacing <- 2

# The local grid built around the node of a label with no admissible
# candidate within reach: box centers every `label_local_grid_spacing` mm,
# out to `label_local_reach` times the reach. Beyond the reach the rays
# offer only a few sparse levels, so a pocket between two of them is found
# by no ray, and the panel grid is a repair device for a label left on the
# ink. A 2 mm spacing found the same spots on the scenes measured and cost
# a fifth more time and allocation on the very big spline scene, which
# brought it within a few percent of that scene's performance pins; 3 mm
# keeps the same pictures with room to spare.
#
# The grid is phased from the near edge of the square it covers, not from
# the node center: the first center sits at the edge of the search extent,
# clipped to the panel, and the rest follow at the spacing. Either phase is
# a convention, and this one is the one the placements were measured
# against. Phasing about the node instead moved the very big spline scene
# at 7 x 5 from 1126 to 1504 ms and its mean leader from 25.1 to 26.8 mm,
# and left a third label unresolved on the saturated scene at 4 x 3.
label_local_grid_spacing <- 3
label_local_reach <- 3

# Side in mm of the square cells the sampled edge points are bucketed into,
# so a candidate box is compared only with the points in the cells around it.
# The cell size only sets how large that superset of points is, never which
# of them pass the distance tests, so it is free to tune: 5 mm measured best
# on small scenes, where cells smaller than that cost more bookkeeping over
# the cell rectangle than they save in distances.
label_ink_cell <- 5

# Side in mm of the cells the node centres are bucketed into, and of those
# each label's candidate centres are bucketed into, for the same reason: a
# box or a leader is compared only with the nodes and the candidates in the
# cells around it. Like the ink cell, either size only sets how large that
# superset is, never which of its members pass the exact tests.
label_node_cell <- 10
label_candidate_cell <- 5

# Height in mm of the rows the sampled edge points are also sorted into, by
# row and then along x, so that the points near a box or a segment are found
# as runs of one row with `findInterval()`. Within the rows a box covers
# whole, the points within the margin are a single run counted without
# measuring any of them; only the rows its margin band straddles are
# measured. Like the cell size, the row height sets how much is measured,
# never what is counted.
label_ink_row <- 2

# How far in mm a spatial query is grown beyond the reach its exact test
# needs. The cells a query touches are found with floating-point arithmetic
# that need not agree with the exact test in the last place, so the slack,
# far larger than that rounding and far smaller than anything drawn, keeps
# every member the exact test could pass. It only ever adds members, and the
# exact test drops them again.
label_index_slack <- 1e-6

# The same slack in the units of `label_pseudo_angle()`, for the directions
# a box spans as seen from a node.
label_ray_slack <- 1e-9

# The directions of the 36 rays the off-grid candidates are placed on, at the
# angles `seq(0, 2 * pi, length.out = 37)[-37]`: the cosine and sine of each,
# correctly rounded. A math library's cos() and sin() may be a unit in the
# last place off, and differently on each platform (those of macOS are, for
# three of these), and every candidate and leader, and so the placement,
# would follow. Written out, they are the same on every platform.
# test-label-auto-rays.R checks them against the values worked out to 90
# digits by fixtures/make-label-ray-directions.py.
label_ray_cos <- c(
  0x1.0000000000000p+0,
  0x1.f838b8c811c17p-1,
  0x1.e11f642522d1cp-1,
  0x1.bb67ae8584cabp-1,
  0x1.8836fa2cf5039p-1,
  0x1.491b7523c161dp-1,
  0x1.0000000000001p-1,
  0x1.5e3a8748a0bf7p-2,
  0x1.63a1a7e0b738cp-3,
  0x1.1a62633145c07p-54,
  -0x1.63a1a7e0b7388p-3,
  -0x1.5e3a8748a0bf5p-2,
  -0x1.ffffffffffffcp-2,
  -0x1.491b7523c161dp-1,
  -0x1.8836fa2cf5038p-1,
  -0x1.bb67ae8584cabp-1,
  -0x1.e11f642522d1bp-1,
  -0x1.f838b8c811c17p-1,
  -0x1.0000000000000p+0,
  -0x1.f838b8c811c18p-1,
  -0x1.e11f642522d1cp-1,
  -0x1.bb67ae8584cacp-1,
  -0x1.8836fa2cf5039p-1,
  -0x1.491b7523c161ep-1,
  -0x1.0000000000004p-1,
  -0x1.5e3a8748a0c01p-2,
  -0x1.63a1a7e0b7389p-3,
  -0x1.a79394c9e8a0ap-53,
  0x1.63a1a7e0b737cp-3,
  0x1.5e3a8748a0bebp-2,
  0x1.0000000000001p-1,
  0x1.491b7523c161cp-1,
  0x1.8836fa2cf5037p-1,
  0x1.bb67ae8584ca8p-1,
  0x1.e11f642522d19p-1,
  0x1.f838b8c811c17p-1
)
label_ray_sin <- c(
  0x0.0p+0,
  0x1.63a1a7e0b7389p-3,
  0x1.5e3a8748a0bf5p-2,
  0x1.fffffffffffffp-2,
  0x1.491b7523c161cp-1,
  0x1.8836fa2cf5039p-1,
  0x1.bb67ae8584caap-1,
  0x1.e11f642522d1bp-1,
  0x1.f838b8c811c17p-1,
  0x1.0000000000000p+0,
  0x1.f838b8c811c17p-1,
  0x1.e11f642522d1cp-1,
  0x1.bb67ae8584cabp-1,
  0x1.8836fa2cf5039p-1,
  0x1.491b7523c161ep-1,
  0x1.fffffffffffffp-2,
  0x1.5e3a8748a0bf8p-2,
  0x1.63a1a7e0b7396p-3,
  0x1.1a62633145c07p-53,
  -0x1.63a1a7e0b737ep-3,
  -0x1.5e3a8748a0bf4p-2,
  -0x1.ffffffffffffbp-2,
  -0x1.491b7523c161cp-1,
  -0x1.8836fa2cf5038p-1,
  -0x1.bb67ae8584ca8p-1,
  -0x1.e11f642522d1ap-1,
  -0x1.f838b8c811c17p-1,
  -0x1.0000000000000p+0,
  -0x1.f838b8c811c18p-1,
  -0x1.e11f642522d1dp-1,
  -0x1.bb67ae8584caap-1,
  -0x1.8836fa2cf503ap-1,
  -0x1.491b7523c161fp-1,
  -0x1.0000000000004p-1,
  -0x1.5e3a8748a0c02p-2,
  -0x1.63a1a7e0b738bp-3
)

# The pseudo-angles that bound the eight compass sectors, at 22.5 and 67.5
# degrees from the x axis and their mirror images about the y axis.
label_sector_bounds <- c(
  1 - 1 / sqrt(2),
  1 / sqrt(2),
  2 - 1 / sqrt(2),
  1 + 1 / sqrt(2)
)

# How many evaluations of one label the placement engine keeps cached. The
# cache only ever returns what a recomputation would, so its size sets the
# memory the engine holds, not where any label goes.
label_cache_size <- 16L

# How many deferred leaders of one band the engine prices first when none of
# that band is priced yet; each further batch doubles. Only the work done
# depends on it: pricing goes on until the winner is certain.
label_pricing_batch <- 8L

# Anchors in preference order, with the sign of the offset each one takes
# along x and y.
label_anchor_names <- c("ne", "nw", "se", "sw", "n", "s", "e", "w")
label_anchor_sign_x <- c(1, -1, 1, -1, 0, 0, 1, -1)
label_anchor_sign_y <- c(1, 1, -1, -1, 1, -1, 0, 0)

#' Place DAG node labels deterministically
#'
#' Chooses a position for each label so that label boxes avoid node discs,
#' edge polylines, arrowhead zones, other labels, and the panel boundary.
#' Placement is fully deterministic: no random numbers are used and equal
#' inputs always produce equal outputs.
#'
#' Candidate positions per label are anchors in the fixed preference order
#' NE, NW, SE, SW, N, S, E, W (45, 135, 315, 225, 90, 270, 0, and 180
#' degrees) at `n_rings` distances from the node. `n_angles` keeps the first
#' `n_angles` anchors of that preference order rather than spacing
#' `n_angles` rays evenly around the node, so small values favor the diagonal
#' anchors: `n_angles = 4` gives the four diagonals, not the four cardinal
#' directions. At ring 1 the box's nearest point to the node center sits at
#' distance `radius + gap` along the anchor ray: the facing box corner for a
#' diagonal anchor, the facing side midpoint for a cardinal anchor. Each
#' further ring steps that distance outward by half the box diagonal.
#' Candidates are ordered ring-major (every anchor at ring 1 precedes any
#' anchor at ring 2), and the `prefer` weight breaks score ties in that
#' order. The radius used for a label's own rings is the radius of the node
#' disc nearest to the label's node center.
#'
#' A finite `reach` adds off-grid candidates that fill the space between the
#' disc and the reach: on `n_rays` evenly spaced rays around the node, at
#' `label_reach_steps` clearances from `gap` up to `reach` (and up to
#' `leader` when that is finite), a box is placed both with its facing
#' corner on the ray and with its center on the ray, and kept when its
#' clearance from the disc is at least `gap`. A few sparser levels beyond the
#' reach, at `label_far_reach` times `reach`, give a label somewhere to go
#' when nothing nearer is admissible. Off-grid candidates are named after
#' the anchor whose 45 degree sector their ray falls in, and only the sectors
#' of the anchors `n_angles` keeps are used; they share the preference rank
#' range just past the last anchor, so the `prefer` term still favors an
#' anchor over an off-grid spot of equal score.
#'
#' A label none of whose admissible candidates lies within `reach` (or that
#' has none at all) gains, before any label is assigned, a grid of
#' candidates every `label_local_grid_spacing` mm around its own node,
#' phased from the near edge of the square search extent the grid covers
#' rather than from the node center, and kept where the box clears the disc
#' by at least `gap` and by at most `label_local_reach` times `reach`, so it
#' can settle in a pocket the sparse levels beyond the reach step over. Grid
#' candidates are named after the sector their center lies in and share the
#' rank range just past the last anchor. Like the off-grid candidates, this
#' grid is built only when `reach` is finite.
#'
#' A candidate whose box spills the panel additionally spawns a slid variant
#' translated by the minimal offset that brings it fully inside `bounds`
#' (per axis, and only when the box fits along that axis), at preference
#' rank + 0.5 and with a `*` suffix on its anchor, so a barely spilling spot
#' can slide inside instead of losing to a farther anchor.
#'
#' Scoring has two tiers. A candidate violates a hard constraint when its box
#' penetrates a node's clearance margin (measured from the node's disc, or
#' from the square a node marked `square` is drawn as, whose corners reach
#' past the disc), comes within the edge margin of
#' a sampled edge point, comes within the arrow margin of a point in an
#' arrowhead zone (the last `label_arrow_zone` mm of each `edge_id`),
#' overlaps another placed label, or lies partly outside `bounds`. Every
#' violating candidate scores above every admissible one, whatever the
#' weights; among violating candidates the weighted sum of node penetration
#' depth, edge point count, arrowhead point count, overlap area, and outside
#' area decides, so that when nothing is admissible the least-bad candidate
#' is still returned and there is always one row per label. Among admissible
#' candidates the proximity bands come first: a candidate whose clearance
#' from the disc exceeds `leader` needs a leader line and loses to any
#' admissible candidate that does not, and one whose clearance exceeds
#' `reach` loses to any admissible candidate within reach. Within a band the
#' score is the distance in mm from the box center to the label's own node
#' center (the `dist` proximity pull), plus for a candidate past `leader`
#' the length of its leader and the extra length it is priced at for the
#' ink and discs it crosses (so a longer leader over open space beats a
#' shorter one over ink), the total penetration depth in mm into the soft
#' zone extending `label_soft_margin` beyond every other node's disc (the
#' `soft` term), the ownership term, and the preference rank as a pure
#' tiebreak.
#'
#' The ownership term keeps a label from reading as another node's. With
#' `d_own` a candidate's clearance from its own disc and `d_other` its
#' clearance from the nearest other disc, the term is
#' `max(0, min(d_own, reach) - d_other)` at the `own` weight: a box nearer a
#' foreign disc than its own pays the difference, a foreign disc farther
#' away than `reach` claims nothing, and with `reach` infinite the term is
#' off. A candidate that pays it and would be drawn without a leader
#' (clearance no more than `leader`) is also raised one band, so a
#' leaderless label beside the wrong node loses to any owned spot, with a
#' leader if need be. An `own` weight of 0 switches both parts off.
#'
#' A label whose every clear spot lies beyond `label_occlusion_reach` times
#' `reach` from its disc sits on the drawn edges near its node instead. A
#' candidate whose only fault is that its box covers the mid-run of edges,
#' never a node disc, an arrowhead zone, another label's box, or the panel
#' border, is occluding rather than violating when `reach` is finite: it is
#' admissible in band 3, below every clear spot within that distance and
#' above every clear spot beyond it, which is raised two bands (to 4 clear,
#' 5 occluding). Among occluding candidates the box covering the least ink
#' and nearest its node wins, with a leader if it is past `leader`: each
#' sampled ink point within the box's edge margin is priced at
#' `label_leader_ink_cost` mm of leader, the price a leader pays for the
#' same ink, so a box crossing one edge beats a box lying along it. The
#' ownership demotion applies in every band. An occluding candidate counts
#' as neither clear for the placement order and the local grid nor
#' violating for the repair stage's ejections, and a label placed on one is
#' still reported by `label_box_overlap_counts()` as a box on the ink.
#'
#' A candidate whose leader runs through another node, or comes within the
#' edge margin of another label's placed box, is raised
#' `label_crossing_band` bands, past every band above, so it is taken only
#' when every candidate of the label whose leader crosses nothing violates
#' a constraint. Whether a leader crosses a node is known up front; whether
#' it crosses a box depends on where the other labels sit, so that part of
#' the band is formed against the current placement, like the overlap term.
#' A label placed on such a candidate is reported by
#' `label_box_overlap_counts()` when its drawn leader runs through a node or
#' a box.
#'
#' Labels are assigned in order of the lowest band any of their admissible
#' candidates falls in, so a label that can sit beside its node claims its
#' spot before a label that has to go far; ties go to the most constrained
#' label (fewest violation-free candidates), then to input order. Each label
#' takes its best candidate given the labels placed so far, and
#' local-improvement sweeps then re-evaluate every label with the others
#' fixed, moving it only when its score strictly improves, until a sweep
#' moves nothing (at most `label_max_sweeps`). A repair stage follows for
#' any label still on a violating candidate, when `reach` is finite: the
#' label first gains a grid of candidates every `label_grid_spacing` mm over
#' the whole panel and takes the best admissible one if any exists; failing
#' that, it tries its statically admissible spots that only one other
#' label's box blocks, best first and at most `label_max_ejections` of
#' them, and takes the first one whose blocker can itself move to an
#' admissible candidate. A label sitting on an occluding candidate is
#' offered the panel grid the same way, once, and settles on its best
#' admissible candidate, a clear spot when the grid holds one within the
#' gate; being admissible already, it neither ejects another label nor is
#' moved to a least-bad spot. A label whose leader crosses another node or
#' box tries the ejection instead, among the blocked spots whose leader
#' crosses no node, keeping one only when its leader then crosses no box
#' either; its blocker settles among the candidates it already holds. Each
#' repair round ends with another set of
#' sweeps, and repair stops after a round that changes nothing or after
#' `label_max_repairs` rounds. A label no repair can clear keeps its
#' least-bad candidate.
#'
#' @param labels Data frame with columns `id` (unique character), `x`, `y`
#'   (node centers in mm), and `width`, `height` (label box extent in mm,
#'   positive and finite).
#' @param nodes Data frame with columns `x`, `y`, and `radius` (positive and
#'   finite), one row per drawn node, and optionally `square` (whether the
#'   node is drawn as an axis-aligned square) and `outline` (the half side of
#'   that square in mm; the radius stands in where it is missing).
#' @param edges Data frame with columns `edge_id`, `x`, and `y`: ordered
#'   sampled points along each drawn edge, at least two per `edge_id`. The
#'   points within `label_arrow_zone` mm of the last point of each `edge_id`
#'   are its arrowhead zone. Zero rows means no edges.
#' @param bounds Numeric of length 4, `c(xmin, ymin, xmax, ymax)`, the panel
#'   extent in mm; must be strictly ordered in each dimension.
#' @param gap Clearance in mm between the node disc edge and the label box
#'   edge at ring 1, and the least clearance an off-grid or local grid
#'   candidate is generated at. It is a preference, not a floor: a slid
#'   candidate or one from the panel grid may sit nearer, down to
#'   `label_node_clearance`, the hard minimum every admissible candidate
#'   keeps from every node. A label with no admissible candidate is placed
#'   on its least-bad one, which can sit nearer a node or over it, and is
#'   reported as unresolved.
#' @param n_angles Number of anchors to use, taken from the front of the
#'   preference order above.
#' @param n_rings Number of rings of candidates per anchor.
#' @param weights Named numeric vector weighting the score terms `node`,
#'   `edge`, `arrow`, `label`, and `bounds`, plus the `prefer` tiebreak, the
#'   `dist` proximity pull, the `soft` clearance-zone term, and the `own`
#'   ownership term. `dist`, `soft`, and `own` default to 0 when absent, so
#'   a weights vector from before those terms existed still works.
#' @param reach Clearance in mm from the disc within which a label should
#'   sit when it can: off-grid candidates fill the space up to it, and an
#'   admissible candidate within it always beats one beyond it. `Inf`, the
#'   default, adds no off-grid candidates and no such preference.
#' @param leader Clearance in mm from the disc past which a label is drawn
#'   with a leader line: an admissible candidate within it always beats one
#'   beyond it. `Inf`, the default, adds no such preference.
#' @param n_rays Number of evenly spaced rays the off-grid candidates are
#'   placed on when `reach` is finite.
#' @param budget The work budget, in the pair evaluations `label_work`
#'   counts, or `NULL`, the default, for `label_work_budget()` of the label
#'   count. Once the engine has done this much work it stops searching at the
#'   next point it can: a label whose candidates are not yet scored is given
#'   only its first anchor, and its slid variant, a label not yet placed
#'   takes its statically best candidate, a sweep ends with its pass, repair
#'   builds no further panel grid and tries no further ejection, and no
#'   further label is moved off the nodes. `Inf` never stops it.
#' @param stats `NULL`, or an environment the engine sets `work` (the work
#'   it did), `budget`, and `budget_reached` in.
#' @param fallback Whether a label left violating over a node or past the
#'   panel is moved to its best candidate that is neither, when one leaves
#'   every resolved label as it is: on no resolved box, clear of every
#'   resolved leader, and with its own leader crossing no resolved box, and
#'   when it overlaps no more of the other boxes than the label does where it
#'   is. `FALSE` leaves every label where repair left it.
#' @param detect_cycles Whether a sweep that ends a pass on a placement an
#'   earlier pass ended on goes straight to the placement the pass cap would
#'   stop it on; `FALSE` runs the passes in between, to the same placement.
#' @return A data frame with one row per label in input order and columns
#'   `id`, `x`, `y` (box centers), and `anchor` (a `*` suffix marks a slid
#'   variant).
#' @noRd
place_dag_labels <- function(
  labels,
  nodes,
  edges,
  bounds,
  gap = 1.5,
  n_angles = 8L,
  n_rings = 3L,
  weights = c(
    node = 100,
    edge = 12,
    arrow = 40,
    label = 30,
    bounds = 60,
    prefer = 0.01,
    dist = 0.2,
    soft = 1,
    own = 1
  ),
  reach = Inf,
  leader = Inf,
  n_rays = 36L,
  budget = NULL,
  stats = NULL,
  fallback = TRUE,
  detect_cycles = TRUE
) {
  validate_label_placement_inputs(
    labels,
    nodes,
    edges,
    bounds,
    gap,
    n_angles,
    n_rings,
    weights,
    reach,
    leader,
    n_rays
  )
  if (
    !is.null(budget) &&
      !(length(budget) == 1 &&
        is.numeric(budget) &&
        !is.na(budget) &&
        budget >= 0)
  ) {
    abort(
      "{.arg budget} must be a single non-negative number or {.code Inf}.",
      error_class = "ggdag_type_error"
    )
  }
  if (!is.null(stats) && !is.environment(stats)) {
    abort(
      "{.arg stats} must be an environment.",
      error_class = "ggdag_type_error"
    )
  }
  if (!rlang::is_bool(fallback) || !rlang::is_bool(detect_cycles)) {
    abort(
      "{.arg fallback} and {.arg detect_cycles} must each be `TRUE` or `FALSE`.",
      error_class = "ggdag_type_error"
    )
  }

  nodes <- label_node_shapes(nodes)
  ink <- label_ink_points(edges)
  radius <- nearest_node_radius(labels$x, labels$y, nodes)
  n <- nrow(labels)

  # The work budget, in the pair evaluations `label_work` counts. Once it is
  # spent the search stops at the next point it can stop at: a label whose
  # candidates are not yet scored is scored at its first anchor alone, a
  # label not yet placed takes its statically best candidate, a sweep ends
  # with the pass it is in, repair builds no further panel grid and tries no
  # further ejection, and no further label is moved off the nodes. Every
  # label still gets a candidate and a row, and what is done after the
  # budget is spent costs a few boxes per label.
  budget <- budget %||% label_work_budget(n)
  work_start <- label_work$pairs
  budget_reached <- FALSE
  spent <- function() {
    if (label_work$pairs - work_start < budget) {
      return(FALSE)
    }
    budget_reached <<- TRUE
    TRUE
  }

  # Per-label candidate state, kept as plain vectors so the assignment loops
  # avoid data frame subsetting: the candidates themselves, their static
  # scores, and whether each one violates a static hard constraint. The
  # proximity pull, the soft penalty, and the ownership penalty are kept
  # apart from `within_static` so a leader priced later folds into the
  # score with the same arithmetic as one priced up front.
  candidates <- vector("list", n)
  hard_static <- vector("list", n)
  violating_static <- vector("list", n)
  band_static <- vector("list", n)
  within_static <- vector("list", n)
  leader_static <- vector("list", n)
  leader_bbox_static <- vector("list", n)
  center_static <- vector("list", n)
  soft_static <- vector("list", n)
  own_static <- vector("list", n)
  unpriced_static <- vector("list", n)
  occluding_static <- vector("list", n)
  occlusion_static <- vector("list", n)
  on_node_static <- vector("list", n)
  unpriced_counts <- integer(n)
  clean_counts <- integer(n)
  best_bands <- numeric(n)

  # Pricing a leader against the ink is the most expensive score term, and
  # the price of a candidate that violates a static hard constraint only
  # ever matters when no admissible candidate is left. Those leaders are
  # priced on demand, in `ensure_priced()`; `evaluate()` says when the
  # deferral is safe. It relies on every score term being non-negative, so a
  # negative weight prices everything up front.
  dist_weight <- if ("dist" %in% names(weights)) weights[["dist"]] else 0
  price_lazily <- isTRUE(all(weights >= 0))
  # A leader's own length and the ownership term are computed for every
  # candidate up front, so full pricing adds only the crossings, and no
  # leader can cross more than every ink point and every disc: this bounds
  # how far full pricing could raise any `within` score.
  price_bound <- dist_weight *
    (label_leader_ink_cost *
      length(ink$x) +
      label_leader_disc_cost * sum(nodes$radius))

  # The chosen candidate of each label and its box, once placed.
  chosen <- integer(n)
  box_xmin <- box_ymin <- box_xmax <- box_ymax <- rep(NA_real_, n)

  # The terms of each label's candidates against the other labels' placed
  # boxes, kept per placed box so that moving one box replaces that box's
  # entries rather than rebuilding every pair. Only the pairs that are not
  # zero are kept: `overlap_k[[i]]` and `overlap_j[[i]]` name a candidate of
  # label `i` and a placed box it overlaps, `overlap_area[[i]]` the area of
  # that overlap, and `crossing_k[[i]]`, `crossing_j[[i]]` a candidate whose
  # leader crosses a placed box. Integer counts are exact under any order of
  # addition, so the crossings are counted afresh whenever they are read; the
  # overlap areas are summed per candidate in label order, as `rowSums()` of
  # the dense columns of every pair would sum them, so that sum is
  # bit-identical to the dense one.
  #
  # Entries are refreshed when a label is scored, not when a box moves:
  # every move advances the version of its box, and the entries of a box
  # whose version is ahead of the one recorded are recomputed before they are
  # read. A box moved and moved back, as a failed ejection does, therefore
  # costs nothing for the labels not scored in between, and the entries
  # recomputed for a restored box are the ones it had before. A placed box is
  # compared only with the candidates of label `i` whose centres lie in the
  # cells around it, for the overlaps, and with those whose leaders point
  # toward it, for the crossings, so a refresh costs the pairs that can be
  # non-zero rather than every candidate against every box.
  overlap_k <- overlap_j <- overlap_area <- vector("list", n)
  crossing_k <- crossing_j <- vector("list", n)
  box_version <- integer(n)
  col_version <- vector("list", n)
  # Lookups per label, rebuilt when its candidate set grows: the cell index
  # of its candidate centres, its leaders sorted by direction from its node,
  # and the extent its candidates and their leaders cover, grown by the edge
  # margin, outside which a placed box can neither overlap a candidate nor
  # come within the margin of a leader.
  candidate_cells <- vector("list", n)
  leader_rays <- vector("list", n)
  label_extent <- vector("list", n)
  node_index <- label_node_index(nodes)

  own_node <- function(i) {
    list(x = labels$x[i], y = labels$y[i], radius = radius[i])
  }

  # The bounding box of each leader segment, grown by the edge margin, as
  # the crossing test checks it: computed once per candidate rather than
  # once per placed box.
  leader_bbox <- function(segment) {
    list(
      xmin = pmin(segment$x0, segment$x1) - label_edge_clearance,
      xmax = pmax(segment$x0, segment$x1) + label_edge_clearance,
      ymin = pmin(segment$y0, segment$y1) - label_edge_clearance,
      ymax = pmax(segment$y0, segment$y1) + label_edge_clearance
    )
  }

  candidate_lookup <- function(i) {
    if (is.null(candidate_cells[[i]])) {
      cand <- candidates[[i]]
      candidate_cells[[i]] <<- label_cell_index(
        cand$x,
        cand$y,
        label_candidate_cell
      )
    }
    candidate_cells[[i]]
  }

  # A leader runs from the disc edge to the box along the ray from the node
  # centre through the nearest point of the box, so its direction and its
  # far end place it: a leader can come within the margin of a box only if
  # its ray meets the box grown by the margin, at a distance no further than
  # its far end.
  ray_lookup <- function(i) {
    if (is.null(leader_rays[[i]])) {
      segment <- leader_static[[i]]
      k <- which(!is.na(segment$x0))
      dx <- segment$x1[k] - labels$x[i]
      dy <- segment$y1[k] - labels$y[i]
      angle <- label_pseudo_angle(dy, dx)
      o <- order(angle)
      leader_rays[[i]] <<- list(
        k = k[o],
        angle = angle[o],
        length = sqrt(dx^2 + dy^2)[o]
      )
    }
    leader_rays[[i]]
  }

  # The candidates of label `i` that overlap each placed box in `js`, with
  # the area of each overlap. All of a label's boxes share its width and
  # height, so a candidate overlaps a box only when its centre lies within
  # the box grown by half of them.
  overlap_entries <- function(i, js) {
    cand <- candidates[[i]]
    index <- candidate_lookup(i)
    out <- lk_overlap_entries(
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
      labels$width[i] / 2 + label_index_slack,
      labels$height[i] / 2 + label_index_slack,
      as.integer(js),
      box_xmin,
      box_ymin,
      box_xmax,
      box_ymax
    )
    count_label_work(out$work)
    list(k = out$k, j = out$j, area = out$area)
  }

  # The candidates of label `i` whose leader crosses each placed box in
  # `js`: whose leader comes within the edge margin of it. A leader is
  # compared with a box only when its direction falls in the angle the box,
  # grown by the margin, spans from the node and its far end reaches the
  # grown box; the pairs left take the bounding-box test and the exact
  # distance a scan of every leader would.
  crossing_entries <- function(i, js) {
    none <- list(k = integer(), j = integer())
    rays <- ray_lookup(i)
    if (length(rays$k) == 0) {
      return(none)
    }
    ox <- labels$x[i]
    oy <- labels$y[i]
    grow <- label_edge_clearance + label_index_slack
    gx0 <- box_xmin[js] - grow
    gy0 <- box_ymin[js] - grow
    gx1 <- box_xmax[js] + grow
    gy1 <- box_ymax[js] + grow
    inside <- gx0 <= ox & gx1 >= ox & gy0 <= oy & gy1 >= oy
    reach <- rect_point_dist(gx0, gy0, gx1, gy1, ox, oy) - label_index_slack
    centre <- label_pseudo_angle((gy0 + gy1) / 2 - oy, (gx0 + gx1) / 2 - ox)
    turn <- function(cx, cy) {
      t <- label_pseudo_angle(cy - oy, cx - ox) - centre
      t + 4 * ((t < -2) - (t >= 2))
    }
    t1 <- turn(gx0, gy0)
    t2 <- turn(gx1, gy0)
    t3 <- turn(gx0, gy1)
    t4 <- turn(gx1, gy1)
    lo <- centre + pmin(t1, t2, t3, t4) - label_ray_slack
    hi <- centre + pmax(t1, t2, t3, t4) + label_ray_slack
    lo[inside] <- -Inf
    hi[inside] <- Inf
    # a range that runs past -2 or 2 continues from the other end
    wrap_lo <- which(lo < -2 & !inside)
    wrap_hi <- which(hi > 2 & !inside)
    q <- c(seq_along(js), wrap_lo, wrap_hi)
    from <- c(pmax(lo, -2), lo[wrap_lo] + 4, rep(-2, length(wrap_hi)))
    to <- c(pmin(hi, 2), rep(2, length(wrap_lo)), hi[wrap_hi] - 4)
    bbox <- leader_bbox_static[[i]]
    segment <- leader_static[[i]]
    out <- lk_crossing_pairs(
      rays$k,
      rays$angle,
      rays$length,
      from,
      to,
      as.integer(q),
      reach,
      as.integer(js),
      bbox$xmin,
      bbox$xmax,
      bbox$ymin,
      bbox$ymax,
      box_xmin,
      box_ymin,
      box_xmax,
      box_ymax,
      segment$x0,
      segment$y0,
      segment$x1,
      segment$y1,
      label_edge_clearance
    )
    count_label_work(out$work)
    list(k = out$k, j = out$j)
  }

  add_candidates <- function(i, cand) {
    scored <- score_label_candidates(
      cand,
      nodes,
      ink,
      bounds,
      weights,
      own = own_node(i),
      reach = reach,
      leader = leader,
      price_violating = !price_lazily,
      price_clear = !price_lazily,
      node_index = node_index
    )
    if (is.null(candidates[[i]])) {
      candidates[[i]] <<- cand
      hard_static[[i]] <<- scored$hard
      violating_static[[i]] <<- scored$violating
      band_static[[i]] <<- scored$band
      within_static[[i]] <<- scored$within
      leader_static[[i]] <<- scored$leader
      leader_bbox_static[[i]] <<- leader_bbox(scored$leader)
      center_static[[i]] <<- scored$center_dist
      soft_static[[i]] <<- scored$soft_penalty
      own_static[[i]] <<- scored$own_penalty
      unpriced_static[[i]] <<- scored$unpriced
      occluding_static[[i]] <<- scored$occluding
      occlusion_static[[i]] <<- scored$occlusion
      on_node_static[[i]] <<- scored$on_node
    } else {
      candidates[[i]] <<- Map(c, candidates[[i]], cand)
      hard_static[[i]] <<- c(hard_static[[i]], scored$hard)
      violating_static[[i]] <<- c(violating_static[[i]], scored$violating)
      band_static[[i]] <<- c(band_static[[i]], scored$band)
      within_static[[i]] <<- c(within_static[[i]], scored$within)
      leader_static[[i]] <<- Map(c, leader_static[[i]], scored$leader)
      leader_bbox_static[[i]] <<- Map(
        c,
        leader_bbox_static[[i]],
        leader_bbox(scored$leader)
      )
      center_static[[i]] <<- c(center_static[[i]], scored$center_dist)
      soft_static[[i]] <<- c(soft_static[[i]], scored$soft_penalty)
      own_static[[i]] <<- c(own_static[[i]], scored$own_penalty)
      unpriced_static[[i]] <<- c(unpriced_static[[i]], scored$unpriced)
      occluding_static[[i]] <<- c(occluding_static[[i]], scored$occluding)
      occlusion_static[[i]] <<- c(occlusion_static[[i]], scored$occlusion)
      on_node_static[[i]] <<- c(on_node_static[[i]], scored$on_node)
    }
    unpriced_counts[i] <<- sum(unpriced_static[[i]])
    # An occluding candidate is admissible but not clear: it counts for
    # neither the placement order nor the local grid trigger, so a label
    # whose near field is ink still searches around its node and still
    # waits its turn behind the labels that can sit clear.
    clear <- !violating_static[[i]] & !occluding_static[[i]]
    clean_counts[i] <<- sum(clear)
    best_bands[i] <<- if (clean_counts[i] > 0) {
      min(band_static[[i]][clear])
    } else {
      Inf
    }
    # The candidate set has grown, so every entry of the label is recomputed
    # against the new set when the label is next scored, from lookups
    # rebuilt for it.
    overlap_k[i] <<- list(integer())
    overlap_j[i] <<- list(integer())
    overlap_area[i] <<- list(numeric())
    crossing_k[i] <<- list(integer())
    crossing_j[i] <<- list(integer())
    col_version[[i]] <<- integer(n)
    candidate_cells[i] <<- list(NULL)
    leader_rays[i] <<- list(NULL)
    all_cand <- candidates[[i]]
    segment <- leader_static[[i]]
    grow <- label_edge_clearance + label_index_slack
    label_extent[[i]] <<- c(
      min(all_cand$xmin, segment$x0, segment$x1, na.rm = TRUE) - grow,
      min(all_cand$ymin, segment$y0, segment$y1, na.rm = TRUE) - grow,
      max(all_cand$xmax, segment$x0, segment$x1, na.rm = TRUE) + grow,
      max(all_cand$ymax, segment$y0, segment$y1, na.rm = TRUE) + grow
    )
  }

  # Price the deferred leaders of label `i` in `idx`, every deferred one by
  # default, with exactly the arithmetic up-front pricing uses: the extra
  # length is computed per candidate, and `within_score()` combines it per
  # candidate, so the result does not depend on which other candidates were
  # priced alongside. Any cached evaluation of the label is stale afterwards.
  ensure_priced <- function(i, idx = NULL) {
    if (unpriced_counts[i] == 0L) {
      return(invisible())
    }
    if (is.null(idx)) {
      idx <- which(unpriced_static[[i]])
    }
    cand <- candidates[[i]]
    price <- logical(length(cand$x))
    price[idx] <- TRUE
    extra <- leader_crossing_length(
      cand,
      price,
      own_node(i),
      nodes,
      ink,
      node_index = node_index
    )$extra
    within_static[[i]][idx] <<- within_score(
      center_static[[i]][idx],
      extra[idx] + occlusion_static[[i]][idx],
      soft_static[[i]][idx],
      own_static[[i]][idx],
      cand$rank[idx],
      weights
    )
    unpriced_static[[i]][idx] <<- FALSE
    unpriced_counts[i] <<- unpriced_counts[i] - length(idx)
    reset_cache(i)
    invisible()
  }

  # Once the budget is spent, a label whose candidates are still to be
  # scored is given its first anchor alone, with the slid variant of that
  # anchor when it has one: the spot the preference order puts first, at
  # the cost of scoring a box or two rather than every candidate.
  for (i in seq_len(n)) {
    cand <- label_candidates(
      labels$x[i],
      labels$y[i],
      radius[i],
      gap,
      labels$width[i],
      labels$height[i],
      n_angles,
      n_rings,
      bounds,
      reach = reach,
      leader = leader,
      n_rays = n_rays
    )
    if (spent()) {
      cand <- lapply(cand, `[`, cand$rank < 1)
    }
    add_candidates(i, cand)
  }

  # A label with no admissible candidate within reach has only the sparse
  # far levels of its rays to go to, which step straight over a pocket
  # between two rays, so it gains a grid of candidates around its own node
  # before anything is assigned. Like the ray candidates, the grid fills the
  # space around the anchors, so an infinite `reach` builds none.
  if (is.finite(reach)) {
    for (i in which(best_bands >= 2)) {
      if (spent()) {
        break
      }
      local <- label_local_grid_candidates(
        labels$x[i],
        labels$y[i],
        radius[i],
        gap,
        labels$width[i],
        labels$height[i],
        bounds,
        reach,
        rank_from = n_angles * n_rings + 1
      )
      if (length(local$x) > 0) {
        add_candidates(i, local)
      }
    }
  }

  # Labels that can sit beside their node claim their spots before labels
  # that have to go far, so a far label never takes the spot beside another
  # label's node; within a band the most constrained labels go first, and
  # ties fall back to input order, keeping the order deterministic.
  placement_order <- order(best_bands, clean_counts, seq_len(n))

  # Record the box label `j` now sits on.
  record_box <- function(j) {
    cand <- candidates[[j]]
    box_xmin[j] <<- cand$xmin[chosen[j]]
    box_ymin[j] <<- cand$ymin[chosen[j]]
    box_xmax[j] <<- cand$xmax[chosen[j]]
    box_ymax[j] <<- cand$ymax[chosen[j]]
    box_version[j] <<- box_version[j] + 1L
  }

  # The placed boxes of the other labels that can touch label `i`'s
  # candidates or their leaders: those that meet its extent. The test
  # compares the extent with every box.
  relevant_boxes <- function(i) {
    count_label_work(n)
    e <- label_extent[[i]]
    relevant <- which(
      chosen > 0L &
        box_xmin <= e[[3]] &
        box_xmax >= e[[1]] &
        box_ymin <= e[[4]] &
        box_ymax >= e[[2]]
    )
    relevant[relevant != i]
  }

  # Bring every entry of label `i` up to date with the placed boxes: drop
  # the entries of every box that moved since they were computed, and
  # compute afresh those of the boxes among them that meet the label's
  # extent. A box outside it has no entries.
  refresh_columns <- function(i) {
    stale <- which(chosen > 0L & col_version[[i]] != box_version)
    stale <- stale[stale != i]
    if (length(stale) == 0) {
      return(invisible())
    }
    moved <- logical(n)
    moved[stale] <- TRUE
    e <- label_extent[[i]]
    near <- stale[
      box_xmin[stale] <= e[[3]] &
        box_xmax[stale] >= e[[1]] &
        box_ymin[stale] <= e[[4]] &
        box_ymax[stale] >= e[[2]]
    ]
    overlaps <- list(k = integer(), j = integer(), area = numeric())
    crossings <- list(k = integer(), j = integer())
    if (length(near) > 0) {
      overlaps <- overlap_entries(i, near)
      crossings <- crossing_entries(i, near)
    }
    kept <- lk_refresh_entries(
      overlap_k[[i]],
      overlap_j[[i]],
      overlap_area[[i]],
      crossing_k[[i]],
      crossing_j[[i]],
      moved,
      overlaps$k,
      overlaps$j,
      overlaps$area,
      crossings$k,
      crossings$j
    )
    overlap_k[[i]] <<- kept$ov_k
    overlap_j[[i]] <<- kept$ov_j
    overlap_area[[i]] <<- kept$ov_area
    crossing_k[[i]] <<- kept$cr_k
    crossing_j[[i]] <<- kept$cr_j
    col_version[[i]][stale] <<- box_version[stale]
    invisible()
  }

  # Every candidate of label `i` scored against the current placement of the
  # others: the total, and whether it violates a hard constraint. A
  # candidate's leader is priced like the ink and discs it crosses for each
  # other label's placed box it crosses as well.
  #
  # A candidate whose leader crosses a placed box is raised
  # `label_crossing_band` bands, as one whose leader crosses another node
  # already is in `band_static`, and the bands that result are returned
  # with the totals.
  score_against_placed <- function(i) {
    refresh_columns(i)
    n_cand <- length(candidates[[i]]$x)
    score_candidates(
      i,
      sparse_row_sums(
        overlap_k[[i]],
        overlap_j[[i]],
        overlap_area[[i]],
        n_cand
      ),
      tabulate(crossing_k[[i]], nbins = n_cand)
    )
  }
  # The same scores with no other label placed: what label `i` would take
  # alone.
  static_scores <- function(i) {
    n_cand <- length(candidates[[i]]$x)
    score_candidates(i, numeric(n_cand), integer(n_cand))
  }
  # The scores of label `i`'s candidates given the overlap area of each with
  # the other labels' boxes and the number of those boxes each one's leader
  # crosses.
  score_candidates <- function(i, overlap, crossings) {
    lk_score_candidates(
      within_static[[i]],
      crossings,
      as.double(band_static[[i]]),
      violating_static[[i]],
      as.double(hard_static[[i]]),
      overlap,
      dist_weight * label_leader_box_cost,
      label_crossing_band,
      weights[["label"]]
    )
  }

  # How near the `within` score of another admissible candidate of the same
  # band must come to that of `best` before rounding could reorder or tie the
  # two. Under any multiplier the totals of band `b` are below
  # `(b + 1) * m_upper`, so a difference of more than a few units in the last
  # place at that magnitude, taken as at least `3 * m_upper`, survives
  # rounding under both.
  rounding_tolerance <- function(best, scored) {
    m_upper <- max(scored$within) + price_bound + 1
    4 * .Machine$double.eps * max(3, scored$band[best] + 1) * m_upper
  }

  # Whether deferred pricing could change which candidate of label `i` wins
  # when `best`, an admissible and fully priced candidate, has the least
  # total under it, and every deferred candidate of its band is further than
  # the rounding tolerance above it.
  #
  # A deferred candidate's `within` score can only rise when it is priced:
  # pricing adds a non-negative length. One further above `best` than the
  # tolerance therefore stays behind it under full pricing, and the
  # candidates of the band nearer than that have been priced by
  # `evaluate()`. That leaves the band multiplier `M = max(within) + 1`,
  # which alone differs, and it is at most `price_bound` larger under full
  # pricing. A candidate of a higher band than `best` adds at least one more
  # `M` to a non-negative `within`, and `M` exceeds every `within` by at
  # least 1, so it stays behind `best` under either multiplier, exactly and
  # after rounding. A candidate of the same band differs from `best` only in
  # `within`, and rounding `band * M + within` can only reorder two such
  # candidates, or tie them, when their `within` scores differ by less than
  # the tolerance.
  deferred_pricing_unsafe <- function(i, best, scored) {
    band <- scored$band
    if (band[best] == 0) {
      return(FALSE)
    }
    within <- scored$within
    tolerance <- rounding_tolerance(best, scored)
    same_band <- !scored$violating & band == band[best]
    delta <- abs(within[same_band] - within[best])
    any(delta > 0 & delta <= tolerance)
  }

  # `score_against_placed()` with two economies that return exactly what it
  # would under full pricing, in which every leader is priced up front.
  #
  # The first is deferred pricing. While some leaders of label `i` are not
  # priced, its `within` scores are too low on those candidates. The band
  # multiplier `max(within) + 1` and the lift `max(soft) + 1` are then not
  # the ones full pricing would give, so the totals are trusted only when
  # the winner is admissible, where the identity of the winner does not
  # depend on either. Every score term is non-negative (this is what
  # `price_lazily` checks), so a violating candidate, which adds the lift,
  # exceeding every `soft` by at least 1, plus a non-negative `hard`, scores
  # above every admissible candidate under any lift formed this way, in
  # exact arithmetic and after rounding (the rounding of a sum of
  # non-negative terms never falls below either term, and a 1 is far beyond
  # the rounding of any score). Among the admissible candidates the winner
  # is decided by band and then by `within`, and a deferred candidate can
  # only rise when it is priced. So the label's candidates are priced in
  # rounds: while the winner is admissible, the deferred candidates of its
  # band that could still match or beat it are priced and the label scored
  # again, and once none is left, `deferred_pricing_unsafe()` rules out the
  # one way the multiplier could still matter. `which.min` (and the strict
  # comparison in `sweep()`) then picks the candidate full pricing would,
  # having priced only the candidates that could win. When the winner is
  # violating, when the multiplier could matter, or when the totals of the
  # violating candidates are read (in `eject()` and in the move off the
  # nodes), the label is priced in full first and scored again. The winner
  # is always priced, so the candidate a label sits on is too.
  #
  # The second is caching. The refinement asks for the same label in the
  # same surroundings again and again: a sweep pass that moves nothing
  # repeats the pass before it, and the stuck check follows such a pass. The
  # result depends on the label, on its own candidate set, and on where the
  # placed boxes that meet its extent sit, and on nothing else: the static
  # tables are indexed by label and candidate, candidate sets only ever grow
  # by appending, so their length identifies them, and a box outside the
  # extent touches no candidate and no leader. Caching per label on those
  # therefore returns exactly what a recomputation would, and pricing a
  # label discards its cache. `chosen` also carries the ejection state, so
  # backtracking an ejection restores the key along with the placement it
  # names. A label keeps its most recent results only, which bounds the
  # memory the cache holds and changes nothing it returns.
  evaluate_cache <- lapply(seq_len(n), function(i) {
    new.env(parent = emptyenv())
  })
  cache_sizes <- integer(n)
  reset_cache <- function(i) {
    evaluate_cache[[i]] <<- new.env(parent = emptyenv())
    cache_sizes[i] <<- 0L
  }
  evaluate <- function(i) {
    relevant <- relevant_boxes(i)
    key <- paste0(
      c(length(candidates[[i]]$x), relevant, chosen[relevant]),
      collapse = ","
    )
    cached <- evaluate_cache[[i]][[key]]
    if (!is.null(cached)) {
      return(cached)
    }
    scored <- score_against_placed(i)
    if (unpriced_counts[i] > 0L) {
      scored <- certify_pricing(i, scored)
    }
    if (cache_sizes[i] >= label_cache_size) {
      reset_cache(i)
    }
    cache <- evaluate_cache[[i]]
    cache[[key]] <- scored
    cache_sizes[i] <<- cache_sizes[i] + 1L
    scored
  }

  # Price as much of label `i` as its winner under full pricing needs, given
  # `scored`, its candidates scored against the current placement, and
  # return them scored again under the prices that leaves.
  #
  # Whether a candidate is admissible, and its band, do not depend on what
  # its leader is priced at, so with any admissible candidate the winner is
  # the admissible candidate of the lowest band with the least `within`.
  # The deferred candidates of that band are priced in order of their
  # `within`, a lower bound on the priced one, until every one still
  # deferred lies further above the best priced `within` than the rounding
  # tolerance: it can then only stay behind under full pricing. The
  # tolerance is taken under the largest multiplier full pricing could give,
  # so it covers the one `deferred_pricing_unsafe()` applies afterwards.
  certify_pricing <- function(i, scored, rescore = score_against_placed) {
    admissible <- !scored$violating
    if (!any(admissible)) {
      ensure_priced(i)
      return(rescore(i))
    }
    band <- min(scored$band[admissible])
    members <- which(admissible & scored$band == band)
    within <- scored$within[members]
    deferred <- unpriced_static[[i]][members]
    tolerance <- 4 *
      .Machine$double.eps *
      max(3, band + 1) *
      (max(scored$within) + 2 * price_bound + 1)
    batch <- label_pricing_batch
    priced <- FALSE
    repeat {
      best <- if (all(deferred)) Inf else min(within[!deferred])
      due <- which(deferred & within <= best + tolerance)
      if (length(due) == 0) {
        break
      }
      if (!is.finite(best)) {
        # Nothing of the band is priced yet: price the lowest bounds first,
        # in growing batches, until one priced score caps the rest.
        due <- due[order(within[due], due)]
        due <- due[seq_len(min(length(due), batch))]
        batch <- 2L * batch
      }
      rows <- members[due]
      ensure_priced(i, rows)
      within[due] <- within_static[[i]][rows] +
        dist_weight * label_leader_box_cost * scored$crossings[rows]
      deferred[due] <- FALSE
      priced <- TRUE
    }
    if (priced) {
      scored <- rescore(i)
    }
    best <- which.min(scored$total)
    if (deferred_pricing_unsafe(i, best, scored)) {
      ensure_priced(i)
      scored <- rescore(i)
    }
    scored
  }

  # The candidate label `i` would take alone: among its statically
  # admissible candidates the one of the lowest band with the least
  # `within`, priced as far as that needs, and failing any the one of least
  # weighted static violation. Placing a label this way scores it against
  # no other label, so it costs its own candidates and nothing more.
  static_best <- function(i) {
    if (all(violating_static[[i]])) {
      return(which.min(hard_static[[i]]))
    }
    which.min(certify_pricing(i, static_scores(i), static_scores)$total)
  }

  # Whether the candidate label `i` currently sits on violates a hard
  # constraint. This is `evaluate(i)$violating[chosen[i]]` for that one
  # candidate: its static violations, or any overlap with a placed box. The
  # overlap areas are never negative, so their sum is positive exactly when
  # one of them is.
  chosen_violates <- function(i) {
    if (violating_static[[i]][chosen[i]]) {
      return(TRUE)
    }
    placed <- which(chosen > 0L)
    placed <- placed[placed != i]
    if (length(placed) == 0) {
      return(FALSE)
    }
    any(
      rect_overlap_area(
        box_xmin[i],
        box_ymin[i],
        box_xmax[i],
        box_ymax[i],
        box_xmin[placed],
        box_ymin[placed],
        box_xmax[placed],
        box_ymax[placed]
      ) >
        0
    )
  }

  for (i in placement_order) {
    chosen[i] <- if (spent()) static_best(i) else which.min(evaluate(i)$total)
    record_box(i)
  }

  # Local-improvement sweeps: re-evaluate each label with the others fixed
  # and move only on strict improvement, so the refinement is deterministic.
  # A sweep that moves nothing ends the refinement, leaving every label at
  # its best candidate given the others. Strict improvement does not rule
  # out a cycle: two labels whose boxes sit on each other's leaders can each
  # improve by moving in turn, which is why the passes are capped at
  # `label_max_sweeps`.
  #
  # A pass starts from the placement the pass before it ended on and depends
  # on nothing else, since the candidate sets stay fixed through a sweep and
  # `evaluate()` returns what full pricing would whatever has been priced so
  # far. So once a pass ends on a placement an earlier pass ended on, the
  # passes after it repeat the passes in between, and the sweep goes straight
  # to the placement the pass cap would have stopped it on.
  sweep <- function() {
    ended <- list()
    for (pass in seq_len(label_max_sweeps)) {
      if (spent()) {
        break
      }
      moved <- FALSE
      for (i in placement_order) {
        totals <- evaluate(i)$total
        best <- which.min(totals)
        if (totals[best] < totals[chosen[i]]) {
          chosen[i] <<- best
          record_box(i)
          moved <- TRUE
        }
      }
      if (!moved) {
        break
      }
      first <- Position(function(state) identical(state, chosen), ended)
      if (detect_cycles && !is.na(first)) {
        period <- pass - first
        last <- ended[[first + (label_max_sweeps - first) %% period]]
        for (j in which(last != chosen)) {
          chosen[j] <<- last[j]
          record_box(j)
        }
        break
      }
      ended[[pass]] <- chosen
    }
  }
  sweep()

  # Repair: a label left on a violating candidate first gains a grid of
  # candidates over the whole panel, in case its free spot is somewhere no
  # ray reaches, and failing that tries to take an admissible spot one other
  # label is sitting on, when that label can move to an admissible spot of
  # its own. Like the ray candidates, the grid is part of filling the space
  # around the anchors, so an infinite `reach` builds none.
  #
  # `within` asks for the part of the grid whose boxes clear the label's own
  # disc by no more than that distance, and `grid_offered` records how far
  # out each label has been offered: `-Inf` before it has seen any of the
  # grid, `Inf` once it has seen all of it. A label asked for more than it
  # holds gains only the boxes between the two distances, so a grid built in
  # two passes is the same set of candidates as one built in a single pass.
  # It is that set only in the end, not at every sweep: a label offered the
  # near grid first sees the rest of it when the second offer is made, a
  # repair round later.
  grid_offered <- rep(if (is.finite(reach)) -Inf else Inf, n)
  add_grid <- function(i, within = Inf) {
    if (within <= grid_offered[i]) {
      return(FALSE)
    }
    offered <- grid_offered[i]
    grid_offered[i] <<- within
    grid <- label_grid_candidates(
      labels$x[i],
      labels$y[i],
      labels$width[i],
      labels$height[i],
      bounds,
      rank_from = n_angles * n_rings + 1
    )
    if (length(grid$x) > 0 && (is.finite(offered) || is.finite(within))) {
      clearance <- rect_point_dist(
        grid$xmin,
        grid$ymin,
        grid$xmax,
        grid$ymax,
        labels$x[i],
        labels$y[i]
      ) -
        radius[i]
      grid <- lapply(grid, `[`, clearance > offered & clearance <= within)
    }
    if (length(grid$x) == 0) {
      return(FALSE)
    }
    add_candidates(i, grid)
    TRUE
  }
  # How much of the panel grid an occluded label is worth offering. The
  # candidate it sits on occludes an edge, so band 3 says it is within the
  # occlusion gate and carries no ownership demotion, and every grid box
  # clearing the disc by more than both that gate and `leader` is in band 4
  # or above: beyond the gate a clear box is past the reach and past the
  # leader as well, and an occluding one starts at band 3 and is raised two.
  # A band outranks every score inside it, so no box beyond the window could
  # win the settle that follows. An occluding candidate in band 4 or above
  # sits beyond the gate itself or carries the demotion, neither of which
  # that argument covers, so its label is offered the whole grid.
  occlusion_window <- function(i) {
    if (band_static[[i]][chosen[i]] == 3) {
      max(label_occlusion_reach * reach, leader)
    } else {
      Inf
    }
  }
  settle <- function(i) {
    scored <- evaluate(i)
    best <- which.min(scored$total)
    if (scored$violating[best]) {
      return(FALSE)
    }
    chosen[i] <<- best
    record_box(i)
    TRUE
  }
  # `clear_leader` asks for an ejection that leaves label `i` with a leader
  # crossing nothing: only the blocked spots whose leader crosses no other
  # node are tried, one is kept only when, once its blocker has moved, the
  # leader crosses no placed box either, and the blocker settles among the
  # candidates it already holds rather than being offered the panel grid.
  eject <- function(i, clear_leader = FALSE) {
    cand <- candidates[[i]]
    # The blocked spots are ordered by their totals, which are exact only
    # under full pricing.
    ensure_priced(i)
    scored <- evaluate(i)
    # the admissible spots of `i` that only other boxes block, best first
    blocked <- which(!violating_static[[i]] & scored$violating)
    if (clear_leader) {
      blocked <- blocked[band_static[[i]][blocked] < label_crossing_band]
    }
    blocked <- blocked[order(scored$total[blocked])]
    blocked <- blocked[seq_len(min(length(blocked), label_max_ejections))]
    placed <- which(chosen > 0L)
    placed <- placed[placed != i]
    for (k in blocked) {
      if (spent()) {
        break
      }
      overlap <- rect_overlap_area(
        cand$xmin[k],
        cand$ymin[k],
        cand$xmax[k],
        cand$ymax[k],
        box_xmin[placed],
        box_ymin[placed],
        box_xmax[placed],
        box_ymax[placed]
      )
      blockers <- placed[overlap > 0]
      if (length(blockers) != 1) {
        next
      }
      j <- blockers
      previous <- chosen[i]
      chosen[i] <<- k
      record_box(i)
      if (!clear_leader) {
        add_grid(j)
      }
      before <- chosen[j]
      if (settle(j)) {
        if (!clear_leader || !crosses(i)) {
          return(TRUE)
        }
        chosen[j] <<- before
        record_box(j)
      }
      chosen[j] <<- before
      chosen[i] <<- previous
      record_box(i)
    }
    FALSE
  }
  # A label sitting on an occluding candidate is offered the panel grid the
  # same way, once, and settles on its best admissible candidate, which is a
  # clear spot when the grid holds one within the gate; it is admissible
  # already, so it never ejects another label and is never sent to a
  # least-bad spot.
  occluded <- function(i) {
    occluding_static[[i]][chosen[i]]
  }
  # A label whose leader crosses another node or another label's box is
  # admissible too, but sits there only because every candidate of it whose
  # leader crosses nothing violates a constraint. It tries to take one of
  # those that only another label's box blocks from the single label
  # blocking it, as a violating label does, before it is left where it is.
  crosses <- function(i) {
    evaluate(i)$band[chosen[i]] >= label_crossing_band
  }
  for (round in seq_len(label_max_repairs)) {
    if (spent()) {
      break
    }
    stuck <- placement_order[vapply(
      placement_order,
      function(i) chosen_violates(i) || occluded(i) || crosses(i),
      logical(1)
    )]
    if (length(stuck) == 0) {
      break
    }
    changed <- FALSE
    for (i in stuck) {
      if (spent()) {
        break
      }
      if (!chosen_violates(i)) {
        before <- chosen[i]
        if (crosses(i)) {
          eject(i, clear_leader = TRUE)
        } else if (add_grid(i, occlusion_window(i))) {
          settle(i)
        }
        if (chosen[i] != before) {
          changed <- TRUE
        }
        next
      }
      if (add_grid(i) && settle(i)) {
        changed <- TRUE
        next
      }
      if (eject(i)) {
        changed <- TRUE
      }
    }
    if (!changed) {
      break
    }
    sweep()
  }

  # A label still violating a hard constraint after repair sits on its
  # least-bad spot, and the weights can put that over a node: a box there
  # hides the node, where one over an edge or another label leaves it to be
  # read. Such a label, or one spilling the panel, moves to its best spot
  # that keeps the node clearance and stays inside the panel, among those
  # that leave every resolved label as it is: whose box overlaps no resolved
  # box and comes within the edge margin of no resolved label's leader, and
  # whose own leader crosses no resolved box. Nor may the spot overlap more
  # of the other boxes than the label's spot over the node does, so a move
  # never adds an overlapping pair of labels: the labels moved here would
  # otherwise pile onto the same few open spots, and onto the unresolved
  # labels around them. Only labels left violating move, so every resolved
  # label keeps its spot and stays resolved, and a label with no such spot
  # stays where it is.
  # The budget stops this as it stops repair, between labels.
  if (fallback && !spent()) {
    violates <- vapply(seq_len(n), chosen_violates, logical(1))
    resolved <- !violates
    resolved_leader <- which(vapply(
      seq_len(n),
      function(j) resolved[j] && !is.na(leader_static[[j]]$x0[chosen[j]]),
      logical(1)
    ))
    leader_end <- function(field) {
      vapply(
        resolved_leader,
        function(j) leader_static[[j]][[field]][chosen[j]],
        numeric(1)
      )
    }
    lx0 <- leader_end("x0")
    ly0 <- leader_end("y0")
    lx1 <- leader_end("x1")
    ly1 <- leader_end("y1")
    # the candidates of label `i` within the edge margin of a resolved leader
    on_resolved_leader <- function(i) {
      if (length(resolved_leader) == 0) {
        return(integer())
      }
      cand <- candidates[[i]]
      grow_w <- labels$width[i] / 2 + label_edge_clearance + label_index_slack
      grow_h <- labels$height[i] / 2 + label_edge_clearance + label_index_slack
      pairs <- label_cell_pairs(
        candidate_lookup(i),
        pmin(lx0, lx1) - grow_w,
        pmin(ly0, ly1) - grow_h,
        pmax(lx0, lx1) + grow_w,
        pmax(ly0, ly1) + grow_h
      )
      k <- pairs$point
      q <- pairs$box
      dist <- rect_segment_dist(
        cand$xmin[k],
        cand$ymin[k],
        cand$xmax[k],
        cand$ymax[k],
        lx0[q],
        ly0[q],
        lx1[q],
        ly1[q]
      )
      k[dist < label_edge_clearance]
    }
    for (i in placement_order) {
      if (spent()) {
        break
      }
      if (!violates[i] || !on_node_static[[i]][chosen[i]]) {
        next
      }
      # the spots are ordered by their totals, exact only under full pricing
      ensure_priced(i)
      scored <- evaluate(i)
      refresh_columns(i)
      open <- !on_node_static[[i]]
      open[overlap_k[[i]][resolved[overlap_j[[i]]]]] <- FALSE
      open[crossing_k[[i]][resolved[crossing_j[[i]]]]] <- FALSE
      open[on_resolved_leader(i)] <- FALSE
      hits <- tabulate(overlap_k[[i]][overlap_area[[i]] > 0], length(open))
      open[hits > hits[chosen[i]]] <- FALSE
      spots <- which(open)
      if (length(spots) > 0) {
        chosen[i] <- spots[which.min(scored$total[spots])]
        record_box(i)
      }
    }
  }

  pick <- function(column) {
    vapply(
      seq_len(n),
      function(i) candidates[[i]][[column]][chosen[i]],
      numeric(1)
    )
  }
  if (!is.null(stats)) {
    stats$work <- label_work$pairs - work_start
    stats$budget <- budget
    stats$budget_reached <- budget_reached
  }

  data.frame(
    id = labels$id,
    x = pick("x"),
    y = pick("y"),
    anchor = vapply(
      seq_len(n),
      function(i) candidates[[i]]$anchor[chosen[i]],
      character(1)
    )
  )
}

#' Combine the two score tiers of one label's candidates
#'
#' Every violating candidate is lifted past the largest admissible score, so
#' an admissible candidate always wins when one exists, and the weighted
#' violations order the violating candidates among themselves. A violation
#' counts whatever its weight, so a zero weight reorders the violating
#' candidates without admitting one.
#'
#' @param soft Numeric, the admissible-tier score per candidate.
#' @param hard Numeric, the weighted hard violations per candidate.
#' @param violating Logical, whether each candidate violates a hard
#'   constraint.
#' @return Numeric total per candidate.
#' @noRd
tiered_score <- function(soft, hard, violating) {
  lift <- max(soft) + 1
  # `soft + 0` is `soft` itself, so only the violating totals need forming
  total <- soft
  total[violating] <- soft[violating] + (lift + hard[violating])
  total
}

#' Candidate boxes on a grid over the whole panel
#'
#' Box centers every `label_grid_spacing` mm across the part of `bounds` a
#' box of this size fits in, named after the anchor whose sector the center
#' lies in as seen from the node. These are the fallback for a label whose
#' rays all end on obstacles or other labels.
#'
#' @param x,y Node center in mm.
#' @param width,height Label box extent in mm.
#' @param bounds Panel extent `c(xmin, ymin, xmax, ymax)` in mm.
#' @param rank_from Preference rank of the first grid candidate; the grid
#'   shares the unit range starting there.
#' @return A candidate list as `label_candidates()` returns, possibly empty.
#' @noRd
label_grid_candidates <- function(x, y, width, height, bounds, rank_from) {
  if (
    width > bounds[[3]] - bounds[[1]] ||
      height > bounds[[4]] - bounds[[2]]
  ) {
    return(empty_label_candidates())
  }
  center_x <- seq(
    bounds[[1]] + width / 2,
    bounds[[3]] - width / 2,
    by = label_grid_spacing
  )
  center_y <- seq(
    bounds[[2]] + height / 2,
    bounds[[4]] - height / 2,
    by = label_grid_spacing
  )
  grid <- expand.grid(x = center_x, y = center_y)
  grid_label_candidates(grid$x, grid$y, x, y, width, height, rank_from)
}

#' Candidate boxes on a grid around one node
#'
#' Box centers every `label_local_grid_spacing` mm across the square the
#' search covers, phased from that square's near edge on each axis rather
#' than from the node, kept where the box lies inside `bounds` and clears
#' the node disc by at least `gap` and at most `label_local_reach` times
#' `reach`. These are built for a label with no admissible candidate within
#' reach, whose rays offer only a few sparse levels beyond it, so that a
#' pocket between two rays is found.
#'
#' @param x,y Node center in mm.
#' @param radius Node disc radius in mm.
#' @param gap Minimum clearance between the disc edge and the box edge.
#' @param width,height Label box extent in mm.
#' @param bounds Panel extent `c(xmin, ymin, xmax, ymax)` in mm.
#' @param reach As in `place_dag_labels()`, finite.
#' @param rank_from Preference rank of the first grid candidate; the grid
#'   shares the unit range starting there.
#' @return A candidate list as `label_candidates()` returns, possibly empty.
#' @noRd
label_local_grid_candidates <- function(
  x,
  y,
  radius,
  gap,
  width,
  height,
  bounds,
  reach,
  rank_from
) {
  far <- label_local_reach * reach
  # The farthest a box center can sit while its nearest point is within the
  # far clearance: along a diagonal the nearest point is a corner, half the
  # box diagonal from the center.
  half <- radius + far + sqrt(width^2 + height^2) / 2
  # Each axis runs over the search extent narrowed to the centers whose box
  # lies inside the panel, so a node near an edge gets the part of the grid
  # that fits and nothing outside it.
  lo_x <- max(bounds[[1]] + width / 2, x - half)
  hi_x <- min(bounds[[3]] - width / 2, x + half)
  lo_y <- max(bounds[[2]] + height / 2, y - half)
  hi_y <- min(bounds[[4]] - height / 2, y + half)
  if (lo_x > hi_x || lo_y > hi_y) {
    return(empty_label_candidates())
  }
  grid <- expand.grid(
    x = seq(lo_x, hi_x, by = label_local_grid_spacing),
    y = seq(lo_y, hi_y, by = label_local_grid_spacing)
  )
  clearance <- rect_point_dist(
    grid$x - width / 2,
    grid$y - height / 2,
    grid$x + width / 2,
    grid$y + height / 2,
    x,
    y
  ) -
    radius
  keep <- clearance >= gap - 1e-9 & clearance <= far
  if (!any(keep)) {
    return(empty_label_candidates())
  }
  grid_label_candidates(
    grid$x[keep],
    grid$y[keep],
    x,
    y,
    width,
    height,
    rank_from
  )
}

#' The angles and directions of evenly spaced rays
#'
#' @param n_rays Number of rays, counterclockwise from east.
#' @return A list of `angle`, in radians, and the unit vector `x`, `y` of
#'   each ray: the correctly rounded values of `label_ray_cos` and
#'   `label_ray_sin` for the default 36 rays, and the math library's cos()
#'   and sin() for any other number.
#' @noRd
label_ray_directions <- function(n_rays) {
  angle <- seq(0, 2 * pi, length.out = n_rays + 1)[-(n_rays + 1)]
  if (n_rays == length(label_ray_cos)) {
    return(list(angle = angle, x = label_ray_cos, y = label_ray_sin))
  }
  list(angle = angle, x = cos(angle), y = sin(angle))
}

#' The direction of a vector as a pseudo-angle
#'
#' A stand-in for `atan2(dy, dx)` that increases with the angle, counted
#' counterclockwise from east, and is computed with an addition and a
#' division, which every platform rounds the same way, where atan2() is
#' left to the math library. It is 0 to the east, 1 to the north, 2 to the
#' west, and -1 to the south, from -2 to 2 with both ends included, and 0
#' for the zero vector, as atan2() is. It is -2 only for a vector so nearly
#' due west, on its south side, that its difference from 2 rounds away. It
#' never changes faster than the angle, so a range of it
#' widened by some slack covers the angles the range covers widened by at
#' least as much.
#'
#' @param dy,dx Components of each vector.
#' @return Numeric, the pseudo-angle of each vector.
#' @noRd
label_pseudo_angle <- function(dy, dx) {
  ax <- abs(dx)
  ay <- abs(dy)
  extent <- ax + ay
  angle <- ay / extent
  west <- which(dx < 0)
  angle[west] <- 2 - angle[west]
  south <- which(dy < 0)
  angle[south] <- -angle[south]
  angle[which(extent == 0)] <- 0
  angle
}

#' Name and rank grid candidates
#'
#' Names each box center after the anchor whose 45 degree sector it lies in
#' as seen from the node, and spreads the ranks over the unit range from
#' `rank_from` in the order given.
#'
#' @param center_x,center_y Box centers in mm.
#' @param x,y Node center in mm.
#' @param width,height Label box extent in mm.
#' @param rank_from Preference rank of the first candidate.
#' @return A candidate list as `label_candidates()` returns.
#' @noRd
grid_label_candidates <- function(
  center_x,
  center_y,
  x,
  y,
  width,
  height,
  rank_from
) {
  n <- length(center_x)
  compass <- c("e", "ne", "n", "nw", "w", "sw", "s", "se")
  angle <- label_pseudo_angle(center_y - y, center_x - x)
  sector <- sign(angle) *
    rowSums(outer(abs(angle), label_sector_bounds, `>=`))
  list(
    anchor = compass[sector %% 8 + 1],
    rank = rank_from + (seq_len(n) - 1) / n,
    x = center_x,
    y = center_y,
    xmin = center_x - width / 2,
    ymin = center_y - height / 2,
    xmax = center_x + width / 2,
    ymax = center_y + height / 2
  )
}

#' An empty candidate list
#'
#' @return A candidate list as `label_candidates()` returns, with no rows.
#' @noRd
empty_label_candidates <- function() {
  list(
    anchor = character(),
    rank = numeric(),
    x = numeric(),
    y = numeric(),
    xmin = numeric(),
    ymin = numeric(),
    xmax = numeric(),
    ymax = numeric()
  )
}

#' Validate place_dag_labels() inputs
#'
#' Errors with class `ggdag_type_error` on duplicate label ids, non-finite
#' coordinates, non-positive or non-finite label dimensions or node radii, an
#' edge polyline with fewer than two points, unordered bounds, or malformed
#' engine parameters.
#'
#' @inheritParams place_dag_labels
#' @param call Environment reported as the source of the error.
#' @return `NULL`, invisibly.
#' @noRd
validate_label_placement_inputs <- function(
  labels,
  nodes,
  edges,
  bounds,
  gap,
  n_angles,
  n_rings,
  weights,
  reach = Inf,
  leader = Inf,
  n_rays = 36L,
  call = rlang::caller_env()
) {
  duplicated_ids <- unique(labels$id[duplicated(labels$id)])
  if (length(duplicated_ids) > 0) {
    abort(
      c(
        "Every {.field id} in {.arg labels} must be unique.",
        "x" = "Duplicated id{?s}: {.val {duplicated_ids}}."
      ),
      error_class = "ggdag_type_error",
      call = call
    )
  }

  bad_label_coords <- !is.finite(labels$x) | !is.finite(labels$y)
  if (any(bad_label_coords)) {
    abort(
      c(
        "{.field x} and {.field y} in {.arg labels} must be finite.",
        "x" = "Non-finite coordinates for label{?s}
               {.val {labels$id[bad_label_coords]}}."
      ),
      error_class = "ggdag_type_error",
      call = call
    )
  }

  bad_dims <- !is.finite(labels$width) |
    labels$width <= 0 |
    !is.finite(labels$height) |
    labels$height <= 0
  if (any(bad_dims)) {
    abort(
      c(
        "{.field width} and {.field height} in {.arg labels} must be
         positive and finite.",
        "x" = "Bad dimensions for label{?s} {.val {labels$id[bad_dims]}}."
      ),
      error_class = "ggdag_type_error",
      call = call
    )
  }

  bad_node_coords <- !is.finite(nodes$x) | !is.finite(nodes$y)
  if (any(bad_node_coords)) {
    abort(
      c(
        "{.field x} and {.field y} in {.arg nodes} must be finite.",
        "x" = "Non-finite coordinates in
               {cli::qty(sum(bad_node_coords))}row{?s}
               {.val {which(bad_node_coords)}} of {.arg nodes}."
      ),
      error_class = "ggdag_type_error",
      call = call
    )
  }

  bad_radii <- !is.finite(nodes$radius) | nodes$radius <= 0
  if (any(bad_radii)) {
    abort(
      c(
        "{.field radius} in {.arg nodes} must be positive and finite.",
        "x" = "Bad radius in {cli::qty(sum(bad_radii))}row{?s}
               {.val {which(bad_radii)}} of {.arg nodes}."
      ),
      error_class = "ggdag_type_error",
      call = call
    )
  }

  if (nrow(edges) > 0) {
    bad_edge_coords <- !is.finite(edges$x) | !is.finite(edges$y)
    if (any(bad_edge_coords)) {
      abort(
        c(
          "{.field x} and {.field y} in {.arg edges} must be finite.",
          "x" = "Non-finite coordinates on edge{?s}
                 {.val {unique(edges$edge_id[bad_edge_coords])}}."
        ),
        error_class = "ggdag_type_error",
        call = call
      )
    }

    point_counts <- table(edges$edge_id)
    short_edges <- names(point_counts)[point_counts < 2]
    if (length(short_edges) > 0) {
      abort(
        c(
          "Every {.field edge_id} in {.arg edges} needs at least two
           points.",
          "x" = "Edge{?s} {.val {short_edges}} {?has/have} fewer than two."
        ),
        error_class = "ggdag_type_error",
        call = call
      )
    }
  }

  bounds_ordered <- length(bounds) == 4 &&
    all(is.finite(bounds)) &&
    bounds[[1]] < bounds[[3]] &&
    bounds[[2]] < bounds[[4]]
  if (!bounds_ordered) {
    abort(
      c(
        "{.arg bounds} must be {.code c(xmin, ymin, xmax, ymax)} with
         strictly ordered, finite limits.",
        "x" = "{.code xmin < xmax} and {.code ymin < ymax} must both hold."
      ),
      error_class = "ggdag_type_error",
      call = call
    )
  }

  gap_valid <- length(gap) == 1 &&
    is.numeric(gap) &&
    is.finite(gap) &&
    gap >= 0
  if (!gap_valid) {
    abort(
      "{.arg gap} must be a single finite, non-negative number.",
      error_class = "ggdag_type_error",
      call = call
    )
  }

  n_angles_valid <- length(n_angles) == 1 &&
    is.numeric(n_angles) &&
    is.finite(n_angles) &&
    n_angles == as.integer(n_angles) &&
    n_angles >= 1 &&
    n_angles <= 8
  if (!n_angles_valid) {
    abort(
      c(
        "{.arg n_angles} must be a whole number between 1 and 8.",
        "i" = "It selects the first {.arg n_angles} anchors of the
               preference order."
      ),
      error_class = "ggdag_type_error",
      call = call
    )
  }

  whole_positive <- function(value) {
    length(value) == 1 &&
      is.numeric(value) &&
      is.finite(value) &&
      value == as.integer(value) &&
      value >= 1
  }
  if (!whole_positive(n_rings)) {
    abort(
      "{.arg n_rings} must be a whole number of at least 1.",
      error_class = "ggdag_type_error",
      call = call
    )
  }
  if (!whole_positive(n_rays)) {
    abort(
      "{.arg n_rays} must be a whole number of at least 1.",
      error_class = "ggdag_type_error",
      call = call
    )
  }

  # A threshold is a positive distance in mm, or Inf to switch the
  # preference off.
  positive_or_inf <- function(value) {
    length(value) == 1 &&
      is.numeric(value) &&
      !is.na(value) &&
      value > 0
  }
  if (!positive_or_inf(reach)) {
    abort(
      "{.arg reach} must be a single positive number or {.code Inf}.",
      error_class = "ggdag_type_error",
      call = call
    )
  }
  if (!positive_or_inf(leader)) {
    abort(
      "{.arg leader} must be a single positive number or {.code Inf}.",
      error_class = "ggdag_type_error",
      call = call
    )
  }

  required_weights <- c("node", "edge", "arrow", "label", "bounds", "prefer")
  optional_weights <- c("dist", "soft", "own")
  if (!is.numeric(weights)) {
    abort(
      c(
        "{.arg weights} must be a named numeric vector.",
        "x" = "It is {.cls {class(weights)[[1]]}}."
      ),
      error_class = "ggdag_type_error",
      call = call
    )
  }
  present_optional <- optional_weights[optional_weights %in% names(weights)]
  checked <- c(required_weights, present_optional)
  bad_weights <- checked[!is.finite(weights[checked])]
  if (length(bad_weights) > 0) {
    abort(
      c(
        "{.arg weights} must contain finite values named
         {.val {required_weights}}, and finite {.val {optional_weights}}
         when present.",
        "x" = "Missing or non-finite weight{?s}: {.val {bad_weights}}."
      ),
      error_class = "ggdag_type_error",
      call = call
    )
  }

  invisible(NULL)
}

#' Candidate label boxes around one node
#'
#' Builds the candidate set for a single label: the ring-major anchor grid
#' (the first `n_angles` anchors of the preference order at each of
#' `n_rings` rings, with 0-based preference `rank` in evaluation order),
#' then, when `reach` is finite, the off-grid candidates of
#' `label_ray_candidates()`, which share the rank range just past the last
#' anchor. Candidates whose boxes coincide are kept once, at their first
#' rank. When `bounds` is given, every candidate whose box spills the panel
#' also gains a slid variant translated by the minimal offset that brings it
#' inside, at rank + 0.5 and with `*` appended to its anchor; an axis the box
#' cannot fit along is left untranslated.
#'
#' @param x,y Node center in mm.
#' @param radius Node disc radius in mm.
#' @param gap Ring 1 clearance between the disc edge and the box edge in mm.
#' @param width,height Label box extent in mm.
#' @param n_angles,n_rings Candidate grid size.
#' @param bounds Panel extent `c(xmin, ymin, xmax, ymax)` in mm, or `NULL`
#'   to build no slid variants.
#' @param reach,leader,n_rays Off-grid candidate settings, as in
#'   `place_dag_labels()`.
#' @return A list of parallel vectors `anchor`, `rank`, `x`, `y` (box
#'   centers), and `xmin`, `ymin`, `xmax`, `ymax`, one element per
#'   candidate.
#' @noRd
label_candidates <- function(
  x,
  y,
  radius,
  gap,
  width,
  height,
  n_angles,
  n_rings,
  bounds = NULL,
  reach = Inf,
  leader = Inf,
  n_rays = 36L
) {
  anchors <- label_anchor_names[seq_len(n_angles)]
  sign_x <- label_anchor_sign_x[seq_len(n_angles)]
  sign_y <- label_anchor_sign_y[seq_len(n_angles)]
  diagonal <- sign_x != 0 & sign_y != 0

  ring <- rep(seq_len(n_rings), each = n_angles)
  anchor_index <- rep(seq_len(n_angles), times = n_rings)

  # Distance from the node center to the box's nearest point: radius + gap
  # at ring 1, stepping out by half the box diagonal per further ring. Along
  # a diagonal ray the nearest point is the facing corner, so each
  # coordinate offset is that distance over sqrt(2); along a cardinal ray it
  # is the facing side midpoint, at the full distance.
  distance <- radius + gap + (ring - 1) * sqrt(width^2 + height^2) / 2
  reach_along <- ifelse(diagonal[anchor_index], distance / sqrt(2), distance)

  center_x <- x + sign_x[anchor_index] * (reach_along + width / 2)
  center_y <- y + sign_y[anchor_index] * (reach_along + height / 2)

  cand <- list(
    anchor = anchors[anchor_index],
    rank = seq_along(center_x) - 1,
    x = center_x,
    y = center_y
  )

  if (is.finite(reach)) {
    off <- label_ray_candidates(
      x,
      y,
      radius,
      gap,
      width,
      height,
      anchors,
      reach,
      leader,
      n_rays
    )
    n_off <- length(off$x)
    if (n_off > 0) {
      cand <- list(
        anchor = c(cand$anchor, off$anchor),
        rank = c(cand$rank, length(cand$rank) + (seq_len(n_off) - 1) / n_off),
        x = c(cand$x, off$x),
        y = c(cand$y, off$y)
      )
    }
  }

  # A box reached by two constructions is one candidate, kept at its first
  # (most preferred) rank. Matching each rounded coordinate against itself
  # replaces it with the index of the first candidate holding that value, so
  # two candidates share a rounded position exactly when they share both
  # indices; those indices are in `1:n_cand`, so combining them base `n_cand`
  # gives a whole number below `n_cand^2` that is exact in double precision
  # for any candidate set this engine builds, and one number per candidate
  # identifies the position with no strings to allocate.
  round_x <- round(cand$x, 6)
  round_y <- round(cand$y, 6)
  n_cand <- length(round_x)
  keep <- !duplicated(
    (match(round_x, round_x) - 1) * n_cand + match(round_y, round_y)
  )
  cand <- lapply(cand, `[`, keep)

  cand$xmin <- cand$x - width / 2
  cand$ymin <- cand$y - height / 2
  cand$xmax <- cand$x + width / 2
  cand$ymax <- cand$y + height / 2
  if (is.null(bounds)) {
    return(cand)
  }

  # Minimal translation that brings a spilling box inside the panel; a box
  # can spill at most one side per axis, so the two shifts never both apply.
  dx <- pmax(0, bounds[[1]] - cand$xmin) - pmax(0, cand$xmax - bounds[[3]])
  dy <- pmax(0, bounds[[2]] - cand$ymin) - pmax(0, cand$ymax - bounds[[4]])
  if (width > bounds[[3]] - bounds[[1]]) {
    dx[] <- 0
  }
  if (height > bounds[[4]] - bounds[[2]]) {
    dy[] <- 0
  }
  spill <- dx != 0 | dy != 0
  if (!any(spill)) {
    return(cand)
  }

  # A slid box stops a hair inside the border rather than exactly on it, so
  # that it still reads as inside once its limits have been rebuilt from its
  # centre and width in floating point.
  dx <- dx + sign(dx) * label_slide_nudge
  dy <- dy + sign(dy) * label_slide_nudge

  idx <- which(spill)
  list(
    anchor = c(cand$anchor, paste0(cand$anchor[idx], "*")),
    rank = c(cand$rank, cand$rank[idx] + 0.5),
    x = c(cand$x, cand$x[idx] + dx[idx]),
    y = c(cand$y, cand$y[idx] + dy[idx]),
    xmin = c(cand$xmin, cand$xmin[idx] + dx[idx]),
    ymin = c(cand$ymin, cand$ymin[idx] + dy[idx]),
    xmax = c(cand$xmax, cand$xmax[idx] + dx[idx]),
    ymax = c(cand$ymax, cand$ymax[idx] + dy[idx])
  )
}

#' Off-grid candidate boxes within reach of one node
#'
#' On `n_rays` evenly spaced rays from the node center, at
#' `label_reach_steps` clearances from `gap` to each finite threshold
#' (`reach`, and `leader` when finite) and at the sparser far levels
#' `label_far_reach * reach`, a box is placed two ways: with the corner
#' facing the node on the ray, so its nearest point sits exactly at that
#' clearance, and with its center offset along the ray, so it straddles the
#' ray as a label beside a node often does. A placement whose box comes
#' nearer the disc than `gap` is dropped. Only rays in the 45 degree sectors
#' of `anchors` are used, and each candidate is named after its sector's
#' anchor. Candidates are ordered by clearance level, then by the preference
#' rank of their sector, then by angle, corner placement first.
#'
#' @param x,y Node center in mm.
#' @param radius Node disc radius in mm.
#' @param gap Minimum clearance between the disc edge and the box edge.
#' @param width,height Label box extent in mm.
#' @param anchors Character, the anchors whose sectors are used.
#' @param reach,leader,n_rays As in `place_dag_labels()`; `reach` is finite.
#' @return A list of parallel vectors `anchor`, `x`, `y` (box centers).
#' @noRd
label_ray_candidates <- function(
  x,
  y,
  radius,
  gap,
  width,
  height,
  anchors,
  reach,
  leader,
  n_rays
) {
  empty <- list(anchor = character(), x = numeric(), y = numeric())

  thresholds <- unique(c(reach, leader[is.finite(leader)]))
  levels <- unlist(lapply(thresholds, function(threshold) {
    seq(gap, threshold, length.out = label_reach_steps)
  }))
  levels <- sort(unique(c(levels, label_far_reach * reach)))
  levels <- levels[levels >= gap]
  if (length(levels) == 0) {
    return(empty)
  }

  # Each ray belongs to the anchor whose direction it is nearest, counting
  # sectors counterclockwise from east.
  rays <- label_ray_directions(n_rays)
  angles <- rays$angle
  compass <- c("e", "ne", "n", "nw", "w", "sw", "s", "se")
  sector <- compass[round(angles / (pi / 4)) %% 8 + 1]
  keep <- sector %in% anchors
  if (!any(keep)) {
    return(empty)
  }
  angles <- angles[keep]
  sector <- sector[keep]
  ray_order <- order(match(sector, anchors), angles)
  angles <- angles[ray_order]
  sector <- sector[ray_order]

  ux <- rays$x[keep][ray_order]
  uy <- rays$y[keep][ray_order]
  sign_x <- sign(round(ux, 8))
  sign_y <- sign(round(uy, 8))

  n_levels <- length(levels)
  n_rays_kept <- length(angles)
  level_index <- rep(seq_len(n_levels), each = 2 * n_rays_kept)
  ray_index <- rep(rep(seq_len(n_rays_kept), each = 2), times = n_levels)
  corner <- rep(c(TRUE, FALSE), times = n_levels * n_rays_kept)

  distance <- radius + levels[level_index]
  ray_x <- x + ux[ray_index] * distance
  ray_y <- y + uy[ray_index] * distance
  center_x <- ray_x +
    ifelse(corner, sign_x[ray_index], ux[ray_index]) * width / 2
  center_y <- ray_y +
    ifelse(corner, sign_y[ray_index], uy[ray_index]) * height / 2

  clearance <- rect_point_dist(
    center_x - width / 2,
    center_y - height / 2,
    center_x + width / 2,
    center_y + height / 2,
    x,
    y
  ) -
    radius
  keep <- clearance >= gap - 1e-9

  list(
    anchor = sector[ray_index][keep],
    x = center_x[keep],
    y = center_y[keep]
  )
}

#' Sampled edge points prepared for box tests
#'
#' Flags the points of each `edge_id` within `label_arrow_zone` mm of its
#' last point as arrowhead-zone points and buckets the points into square
#' cells of `label_ink_cell` mm, sorted by cell, so that `ink_cell_pairs()`
#' can pick out the points near a set of boxes without comparing every box
#' with every point. The points, and the arrowhead-zone points alone, are
#' also sorted into rows of `label_ink_row` mm, by `x` within a row, so that
#' `row_box_counts()` and `row_segment_counts()` can count the points near a
#' box or a segment from the runs of each row it spans.
#'
#' @param edges Data frame with columns `edge_id`, `x`, and `y`.
#' @return A list with `x`, `y`, `head` (logical), and `id` (the integer code
#'   of the point's `edge_id`) in input order, plus the cell index: `order`
#'   (the permutation sorting the points by cell), `sorted_cell` (their cell
#'   ids in that order), the grid's origin `col0`, `row0`, its size in cells
#'   `n_cols` and `n_rows`, and the cell size `cell`; and the row indexes of
#'   every point, `rows`, and of the arrowhead-zone points, `head_rows`, as
#'   `label_row_index()` builds them.
#' @noRd
label_ink_points <- function(edges) {
  if (nrow(edges) == 0) {
    return(list(
      x = numeric(),
      y = numeric(),
      head = logical(),
      id = integer(),
      order = integer(),
      sorted_cell = numeric(),
      start = 0L,
      col0 = 0,
      row0 = 0,
      n_cols = 0,
      n_rows = 0,
      cell = label_ink_cell,
      rows = label_row_index(numeric(), numeric(), label_ink_row),
      head_rows = label_row_index(numeric(), numeric(), label_ink_row)
    ))
  }
  id <- factor(edges$edge_id, levels = unique(edges$edge_id))
  rows <- split(seq_len(nrow(edges)), id)
  last <- vapply(rows, function(r) r[[length(r)]], integer(1))
  end_x <- edges$x[last][as.integer(id)]
  end_y <- edges$y[last][as.integer(id)]
  head <- sqrt((edges$x - end_x)^2 + (edges$y - end_y)^2) <= label_arrow_zone

  col <- floor(edges$x / label_ink_cell)
  row <- floor(edges$y / label_ink_cell)
  col0 <- min(col)
  row0 <- min(row)
  n_rows <- max(row) - row0 + 1
  cell <- (col - col0) * n_rows + (row - row0)
  ord <- order(cell)
  list(
    x = edges$x,
    y = edges$y,
    head = head,
    id = as.integer(id),
    order = ord,
    sorted_cell = cell[ord],
    start = cell_starts(cell, max(col) - col0 + 1, n_rows),
    col0 = col0,
    row0 = row0,
    n_cols = max(col) - col0 + 1,
    n_rows = n_rows,
    cell = label_ink_cell,
    rows = label_row_index(edges$x, edges$y, label_ink_row),
    head_rows = label_row_index(edges$x[head], edges$y[head], label_ink_row)
  )
}

#' Pair boxes with the ink points in the cells around them
#'
#' For each box, the points in every cell the box grown by `margin` touches;
#' no point elsewhere can come within `margin` of the box. The pairs are
#' built with vectorised `sequence()` and `findInterval()` calls over the
#' sorted cell ids, so the work is proportional to the points that actually
#' need a distance.
#'
#' @param xmin,ymin,xmax,ymax Box limits.
#' @param ink Prepared points from `label_ink_points()`.
#' @param margin The widest margin any test on the pairs will use.
#' @return A list with parallel integer vectors `box` and `point` indexing
#'   the boxes and `ink`.
#' @noRd
ink_cell_pairs <- function(xmin, ymin, xmax, ymax, ink, margin) {
  label_cell_pairs(
    ink,
    xmin - margin,
    ymin - margin,
    xmax + margin,
    ymax + margin
  )
}

#' Bucket points into square cells
#'
#' The index `label_cell_pairs()` reads: the points sorted by the id of the
#' square cell of side `cell` each lies in, with the grid's origin and extent
#' in cells. `label_ink_points()` builds the same index over the sampled ink.
#'
#' @param x,y Point coordinates.
#' @param cell Side of the cells in mm.
#' @return A list with `order` (the permutation sorting the points by cell),
#'   `sorted_cell` (their cell ids in that order), the grid's origin `col0`,
#'   `row0` and extent `n_cols`, `n_rows` in cells, and `cell`.
#' @noRd
# The position in the sorted points of the first point of each cell, and one
# past the last cell's last point, as 0-based offsets.
cell_starts <- function(id, n_cols, n_rows) {
  c(0L, cumsum(tabulate(id + 1, nbins = n_cols * n_rows)))
}

label_cell_index <- function(x, y, cell) {
  if (length(x) == 0) {
    return(list(
      order = integer(),
      sorted_cell = numeric(),
      start = 0L,
      col0 = 0,
      row0 = 0,
      n_cols = 0,
      n_rows = 0,
      cell = cell
    ))
  }
  col <- floor(x / cell)
  row <- floor(y / cell)
  col0 <- min(col)
  row0 <- min(row)
  n_rows <- max(row) - row0 + 1
  id <- (col - col0) * n_rows + (row - row0)
  ord <- order(id)
  list(
    order = ord,
    sorted_cell = id[ord],
    start = cell_starts(id, max(col) - col0 + 1, n_rows),
    col0 = col0,
    row0 = row0,
    n_cols = max(col) - col0 + 1,
    n_rows = n_rows,
    cell = cell
  )
}

#' Pair rectangles with the indexed points in the cells they touch
#'
#' Every point of a cell a rectangle touches is paired with it, so the pairs
#' are a superset of the points inside the rectangle: the caller grows the
#' rectangle by whatever reach its own test needs and applies that test to
#' the pairs.
#'
#' @param index A cell index from `label_cell_index()` or
#'   `label_ink_points()`.
#' @param xmin,ymin,xmax,ymax Rectangle limits.
#' @return A list with parallel integer vectors `box`, indexing the
#'   rectangles, and `point`, indexing the points of the index.
#' @noRd
label_cell_pairs <- function(index, xmin, ymin, xmax, ymax) {
  out <- lk_cell_pairs(
    index$start,
    index$order,
    index$cell,
    index$col0,
    index$row0,
    index$n_cols,
    index$n_rows,
    as.double(xmin),
    as.double(ymin),
    as.double(xmax),
    as.double(ymax)
  )
  count_label_work(out$work)
  list(box = out$box, point = out$point)
}

#' Sum values into rows as rowSums() of the dense matrix would
#'
#' `value[k]` sits in row `row[k]` and column `col[k]` of an `n`-row matrix
#' whose other cells are zero, at most one value per cell. The sum of each row
#' is formed in increasing column order and in the accumulator `rowSums()`
#' uses, so it is the same number `rowSums()` of the dense matrix gives:
#' adding an exact zero never changes a sum, so leaving the zeros out leaves
#' every partial sum as it was.
#'
#' @param row,col Integer row and column of each value.
#' @param value Numeric values.
#' @param n Number of rows.
#' @return Numeric, the sum of each row, 0 for a row with no value.
#' @noRd
sparse_row_sums <- function(row, col, value, n) {
  lk_sparse_row_sums(
    as.integer(row),
    as.integer(col),
    as.double(value),
    as.integer(n),
    label_long_double
  )
}

# Whether rowSums() sums in long double, as it does unless R was built
# without it; the sparse sums follow it.
label_long_double <- isTRUE(capabilities("long.double"))

#' Index node centers for the box and leader tests
#'
#' @param nodes Nodes as `label_node_shapes()` returns them.
#' @return A cell index of the node centers, as `label_cell_index()`
#'   returns, with `reach`, the largest distance from a node center to any
#'   point of its drawn shape: the radius of a disc, the half diagonal of a
#'   square.
#' @noRd
label_node_index <- function(nodes) {
  index <- label_cell_index(nodes$x, nodes$y, label_node_cell)
  extent <- ifelse(nodes$square, nodes$half_side * sqrt(2), nodes$radius)
  index$reach <- if (nrow(nodes) > 0) max(extent, nodes$radius) else 0
  index
}

#' Pair boxes with the nodes near them
#'
#' @param xmin,ymin,xmax,ymax Box limits.
#' @param index A node index from `label_node_index()`.
#' @param reach How near a node's shape must come to a box for the pair to
#'   matter.
#' @return A list with parallel integer vectors `box` and `point` (the row of
#'   the node): a superset of the pairs whose node shape comes within `reach`
#'   of the box.
#' @noRd
label_node_pairs <- function(xmin, ymin, xmax, ymax, index, reach) {
  grow <- reach + index$reach + label_index_slack
  label_cell_pairs(index, xmin - grow, ymin - grow, xmax + grow, ymax + grow)
}

#' The least value in each row
#'
#' @param row Integer row of each value.
#' @param value Numeric values.
#' @param n Number of rows.
#' @return Numeric, the least value of each row, `Inf` for a row with none.
#' @noRd
sparse_row_min <- function(row, value, n) {
  out <- rep(Inf, n)
  if (length(row) == 0) {
    return(out)
  }
  o <- order(row, value)
  row <- row[o]
  first <- c(TRUE, row[-1L] != row[-length(row)])
  out[row[first]] <- value[o][first]
  out
}

#' Sort points into rows
#'
#' The index the row counts read: the points sorted by the row of height
#' `height` each lies in and then by x, each keyed by one number that orders
#' them the same way, so that the points of one row within an x range are a
#' run of consecutive keys that `findInterval()` finds.
#'
#' @param x,y Point coordinates.
#' @param height Row height in mm.
#' @return A list with `order` (the permutation sorting the points), `key`
#'   (their keys in that order), the first row `row0`, the number of rows
#'   `n_rows`, the key `span` of one row, the x origin `x0`, and `height`.
#' @noRd
label_row_index <- function(x, y, height) {
  if (length(x) == 0) {
    return(list(
      order = integer(),
      key = numeric(),
      row0 = 0,
      n_rows = 0,
      span = 1,
      x0 = 0,
      height = height
    ))
  }
  row <- floor(y / height)
  row0 <- min(row)
  # every point sits a unit or more inside its row's span of keys, so the
  # rows never interleave
  x0 <- min(x) - 1
  span <- max(x) - x0 + 1
  o <- order(row, x)
  list(
    order = o,
    key = (row[o] - row0) * span + (x[o] - x0),
    row0 = row0,
    n_rows = max(row) - row0 + 1,
    span = span,
    x0 = x0,
    height = height
  )
}

#' The run of keys of one row within an x range
#'
#' @param index A row index from `label_row_index()`.
#' @param row Rows, counted from the index's first.
#' @param lo,hi The x range of each row.
#' @return A list with `first` and `last`, the positions in the index of the
#'   first and last point of each run (`last < first` for an empty one).
#' @noRd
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

#' Every (query, row) pair of the rows each query spans
#'
#' @param index A row index from `label_row_index()`.
#' @param lo,hi The y range of each query.
#' @return A list with `query` and `row` (counted from the index's first).
#' @noRd
label_row_pairs <- function(index, lo, hi) {
  height <- index$height
  from <- pmax(floor(lo / height) - index$row0, 0)
  to <- pmin(floor(hi / height) - index$row0, index$n_rows - 1)
  n_row <- pmax(0, to - from + 1)
  query <- rep(seq_along(lo), n_row)
  list(query = query, row = from[query] + sequence(n_row) - 1)
}

#' The points of the runs given, as indices of the points
#'
#' @param index A row index from `label_row_index()`.
#' @param query The query each run belongs to.
#' @param first,last The runs, as `label_row_run()` gives them.
#' @return A list with `query` and `point`, one row per point of each run.
#' @noRd
label_run_points <- function(index, query, first, last) {
  count <- pmax(0L, last - first + 1L)
  list(
    query = rep(query, count),
    point = index$order[sequence(count, from = first)]
  )
}

#' Count the points within a margin of each box
#'
#' The number of points `rect_point_dist()` puts nearer each box than
#' `margin`. A point in a row the box covers whole lies level with the box,
#' so its distance is its offset along x alone, and the points of that row
#' clearly within the margin along x are counted as a run without being
#' measured; the points within the slack of either end of the run, and every
#' point of a row the margin band straddles, are measured exactly. The slack
#' is far wider than the rounding of the keys and of the distances, so a
#' point counted without measuring passes the exact test, and a point left
#' out fails it.
#'
#' @param index A row index from `label_row_index()` over the points.
#' @param xmin,ymin,xmax,ymax Box limits.
#' @param margin The margin.
#' @param px,py The points, in the order the index was built from.
#' @return Integer, one count per box.
#' @noRd
row_box_counts <- function(index, xmin, ymin, xmax, ymax, margin, px, py) {
  out <- lk_row_box_counts(
    index$key,
    index$order,
    index$row0,
    index$n_rows,
    index$span,
    index$x0,
    index$height,
    as.double(xmin),
    as.double(ymin),
    as.double(xmax),
    as.double(ymax),
    margin,
    as.double(px),
    as.double(py),
    label_index_slack
  )
  count_label_work(out$work)
  out$counts
}

#' Count the points within a margin of each segment
#'
#' The number of points `dist_to_edge()` puts nearer each segment than
#' `margin`. A point within the margin of a segment lies within the margin,
#' along x, of the part of the segment within the margin of its row along y,
#' so each segment is measured only against those runs of each row it
#' spans.
#'
#' @param index A row index from `label_row_index()` over the points.
#' @param x0,y0,x1,y1 Segment ends.
#' @param margin The margin.
#' @param px,py The points, in the order the index was built from.
#' @return Integer, one count per segment.
#' @noRd
row_segment_counts <- function(index, x0, y0, x1, y1, margin, px, py) {
  out <- lk_row_segment_counts(
    index$key,
    index$order,
    index$row0,
    index$n_rows,
    index$span,
    index$x0,
    index$height,
    as.double(x0),
    as.double(y0),
    as.double(x1),
    as.double(y1),
    margin,
    as.double(px),
    as.double(py),
    label_index_slack
  )
  count_label_work(out$work)
  out$counts
}

#' Count the ink points within the margins of each box
#'
#' @param xmin,ymin,xmax,ymax Box limits.
#' @param ink Prepared points from `label_ink_points()`.
#' @return A list with `edge`, the number of points within
#'   `label_edge_clearance` of each box, and `arrow`, the number of
#'   arrowhead-zone points within `label_arrow_clearance` of it.
#' @noRd
ink_box_hits <- function(xmin, ymin, xmax, ymax, ink) {
  n <- length(xmin)
  if (length(ink$x) == 0 || n == 0) {
    return(list(edge = integer(n), arrow = integer(n)))
  }
  list(
    edge = row_box_counts(
      ink$rows,
      xmin,
      ymin,
      xmax,
      ymax,
      label_edge_clearance,
      ink$x,
      ink$y
    ),
    arrow = row_box_counts(
      ink$head_rows,
      xmin,
      ymin,
      xmax,
      ymax,
      label_arrow_clearance,
      ink$x[ink$head],
      ink$y[ink$head]
    )
  )
}

#' Count the distinct drawn edges each box hits
#'
#' An edge counts once for a box, however many of its sampled points come
#' within the margins, so a box lying along one long edge is one hit rather
#' than one per sample. The margins are those of `ink_box_hits()`: any point
#' within `label_edge_clearance`, or an arrowhead-zone point within
#' `label_arrow_clearance`.
#'
#' @param xmin,ymin,xmax,ymax Box limits.
#' @param ink Prepared points from `label_ink_points()`.
#' @return Integer, the number of distinct edges hit by each box.
#' @noRd
ink_box_edge_hits <- function(xmin, ymin, xmax, ymax, ink) {
  n <- length(xmin)
  if (length(ink$x) == 0 || n == 0) {
    return(integer(n))
  }
  pairs <- ink_cell_pairs(xmin, ymin, xmax, ymax, ink, label_arrow_clearance)
  ci <- pairs$box
  pj <- pairs$point
  dist <- rect_point_dist(
    xmin[ci],
    ymin[ci],
    xmax[ci],
    ymax[ci],
    ink$x[pj],
    ink$y[pj]
  )
  hit <- dist < label_edge_clearance |
    (ink$head[pj] & dist < label_arrow_clearance)
  if (!any(hit)) {
    return(integer(n))
  }
  box <- ci[hit]
  edge <- ink$id[pj][hit]
  # one key per (box, edge) pair, so duplicates of the same pair drop out
  key <- box * (max(ink$id) + 1L) + edge
  tabulate(box[!duplicated(key)], nbins = n)
}

#' Score candidate boxes against the static obstacles
#'
#' Computes both score tiers of every candidate against the obstacles that
#' do not depend on other labels: node discs (both the hard penetration
#' depth and the soft comfort zone around discs other than the label's own),
#' sampled edge points with their arrowhead zones, and the panel bounds, plus
#' the proximity bands, the proximity pull toward the label's own node, the
#' leader pricing, and the preference-rank tiebreak. The label overlap term
#' is added later, during assignment.
#'
#' @param cand Candidate list from `label_candidates()`.
#' @param nodes,bounds,weights,reach,leader As in `place_dag_labels()`.
#' @param ink Prepared points from `label_ink_points()`.
#' @param own A list with the label's own node center `x`, `y` and disc
#'   `radius`; the nearest disc to it is exempt from the soft term, the
#'   proximity pull measures from it, and clearance is measured from its
#'   disc. `NULL` disables the proximity pull, the bands, the leader pricing,
#'   the occlusion tier, and the ownership term; the soft term still applies,
#'   and with no own disc to exempt it applies to every disc. The exemption
#'   is granted to the row of `nodes` nearest the center given, so nodes the
#'   caller placed at the same coordinates make it a tie broken by row order,
#'   and the wrong one of them may be the disc exempted.
#' @param price_violating Whether to price the leaders of candidates that
#'   violate a hard constraint. When `FALSE`, those candidates' `within`
#'   omits the leader term and `unpriced` marks them, so the caller can
#'   price them later with `leader_crossing_length()` and `within_score()`.
#' @return A list with `hard` (weighted violations per candidate),
#'   `violating` (whether each candidate violates a hard constraint), `band`
#'   (the proximity band of each candidate: 0 within `leader`, 1 within
#'   `reach`, 2 beyond, 3 for an occluding candidate, and two more for any
#'   candidate past `label_occlusion_reach` reaches), `within` (the score
#'   that orders admissible candidates of one band), `leader` (the leader
#'   segment of each candidate as `x0`, `y0`, `x1`, `y1`, `NA` where none
#'   is drawn; `NULL` without `own`), the `center_dist`, `soft_penalty`,
#'   and `own_penalty` terms of `within`, `unpriced` (whether each
#'   candidate's leader is still to be priced), `occluding` (whether each
#'   candidate is admissible only as a box on the mid-run of edges), and
#'   `occlusion` (the length such a box is priced at for the ink under it,
#'   already part of `within`, and to be added to the leader's price when
#'   that is priced later), and `on_node` (whether each candidate comes
#'   within the clearance of a node or spills the panel, the two faults a
#'   label left violating is moved off when it can be).
#' @noRd
score_label_candidates <- function(
  cand,
  nodes,
  ink,
  bounds,
  weights,
  own = NULL,
  reach = Inf,
  leader = Inf,
  price_violating = TRUE,
  price_clear = TRUE,
  node_index = NULL
) {
  n_cand <- length(cand$x)
  dist_weight <- if ("dist" %in% names(weights)) weights[["dist"]] else 0
  own_weight <- if ("own" %in% names(weights)) weights[["own"]] else 0
  nodes <- label_node_shapes(nodes)
  own_index <- if (is.null(own) || nrow(nodes) == 0) {
    0L
  } else {
    which.min((nodes$x - own$x)^2 + (nodes$y - own$y)^2)
  }

  # Nodes: total penetration depth past each node's required clearance,
  # plus the depth into the soft zone beyond every node except the label's
  # own, and the clearance from the nearest of those other nodes, which the
  # ownership term below reads. A disc is measured from its center and
  # radius, a square node as the square it is drawn as.
  #
  # Only a node within the soft margin of a box adds to either depth, and
  # only one within `reach` of it can claim the box from its own node, so
  # each box is compared with the nodes within the wider of those of it
  # alone. Every other node adds an exact zero to the sums, which are formed
  # in node order as the dense sums would be, and lies at least `reach`
  # away, where it can claim nothing.
  node_penalty <- numeric(n_cand)
  soft_penalty <- numeric(n_cand)
  other_clearance <- rep(Inf, n_cand)
  if (nrow(nodes) > 0) {
    own_reach <- if (!is.null(own) && own_weight > 0 && is.finite(reach)) {
      reach
    } else {
      0
    }
    node_index <- node_index %||% label_node_index(nodes)
    near <- label_node_pairs(
      cand$xmin,
      cand$ymin,
      cand$xmax,
      cand$ymax,
      node_index,
      max(label_soft_margin, label_node_clearance, own_reach)
    )
    i <- near$box
    j <- near$point
    dist <- rect_point_dist(
      cand$xmin[i],
      cand$ymin[i],
      cand$xmax[i],
      cand$ymax[i],
      nodes$x[j],
      nodes$y[j]
    )
    clearance_all <- dist - nodes$radius[j]
    depth <- pmax(0, nodes$radius[j] + label_node_clearance - dist)
    soft <- pmax(0, label_soft_margin - clearance_all)
    square <- nodes$square[j]
    if (any(square)) {
      clearance_all[square] <- square_box_clearance(
        cand$xmin[i[square]],
        cand$ymin[i[square]],
        cand$xmax[i[square]],
        cand$ymax[i[square]],
        nodes$x[j[square]],
        nodes$y[j[square]],
        nodes$half_side[j[square]]
      )
      depth[square] <- pmax(0, label_node_clearance - clearance_all[square])
      soft[square] <- pmax(0, label_soft_margin - clearance_all[square])
    }
    # most pairs lie beyond both margins and add an exact zero, which the
    # sums can leave out
    deep <- depth > 0
    node_penalty <- sparse_row_sums(i[deep], j[deep], depth[deep], n_cand)
    soft[j == own_index] <- 0
    near_soft <- soft > 0
    soft_penalty <- sparse_row_sums(
      i[near_soft],
      j[near_soft],
      soft[near_soft],
      n_cand
    )
    if (own_index > 0L && nrow(nodes) > 1) {
      other <- j != own_index
      other_clearance <- sparse_row_min(
        i[other],
        clearance_all[other],
        n_cand
      )
    }
  }

  # Ink: sampled points within the edge margin of the box, and arrowhead-zone
  # points within the arrow margin.
  hits <- ink_box_hits(cand$xmin, cand$ymin, cand$xmax, cand$ymax, ink)

  # Bounds: box area outside the panel.
  inside <- rect_overlap_area(
    cand$xmin,
    cand$ymin,
    cand$xmax,
    cand$ymax,
    bounds[[1]],
    bounds[[2]],
    bounds[[3]],
    bounds[[4]]
  )
  outside_area <- pmax(
    (cand$xmax - cand$xmin) * (cand$ymax - cand$ymin) - inside,
    0
  )

  hard <- weights[["node"]] *
    node_penalty +
    weights[["edge"]] * hits$edge +
    weights[["arrow"]] * hits$arrow +
    weights[["bounds"]] * outside_area
  violating <- node_penalty > 0 |
    hits$edge > 0 |
    hits$arrow > 0 |
    outside_area > 0

  # Occlusion: a box whose only fault is that mid-run edge points lie within
  # its margin is admissible in a tier of its own rather than violating, and
  # is priced up front as though its leader crossed the same ink. The tier
  # is gated against the clear spots by the label's clearance from its own
  # disc, so it exists only when that clearance is measured (`own`) and when
  # `reach` is finite; the engine's fixture scenes at infinite reach keep
  # every box on ink violating.
  occluding <- logical(n_cand)
  occlusion_extra <- numeric(n_cand)
  if (!is.null(own) && is.finite(reach)) {
    occluding <- hits$edge > 0 &
      hits$arrow == 0 &
      node_penalty == 0 &
      outside_area == 0
    occlusion_extra[occluding] <- label_leader_ink_cost * hits$edge[occluding]
    violating[occluding] <- FALSE
  }

  # Proximity: the pull toward the label's own node center, the band a
  # candidate's clearance from its own disc puts it in, and the pricing of
  # the leader a candidate past `leader` would be drawn with. `dist`,
  # `soft`, and `own` default to 0 when absent so weights vectors from
  # before those terms existed keep working.
  center_dist <- numeric(n_cand)
  band <- numeric(n_cand)
  leader_extra <- numeric(n_cand)
  own_penalty <- numeric(n_cand)
  leaders <- NULL
  unpriced <- logical(n_cand)
  if (!is.null(own)) {
    center_dist <- sqrt((cand$x - own$x)^2 + (cand$y - own$y)^2)
    clearance <- rect_point_dist(
      cand$xmin,
      cand$ymin,
      cand$xmax,
      cand$ymax,
      own$x,
      own$y
    ) -
      own$radius
    with_leader <- clearance > leader
    band <- with_leader + (clearance > reach)
    # The occlusion tier sits below every clear band, and any candidate,
    # clear or occluding, past `label_occlusion_reach` reaches is raised two
    # bands: a clear spot within that distance beats any box on an edge, and
    # a box on an edge beats a flight beyond it.
    band[occluding] <- 3
    band <- band + 2 * (clearance > label_occlusion_reach * reach)
    # Ownership: a box nearer another node's disc than its own reads as that
    # node's label. The term is how much nearer, counting the box's own
    # clearance only up to `reach`, so a foreign disc beyond the distance a
    # label reads as beside a node claims nothing and a far label in the
    # open with a leader pays nothing. A box that would be drawn without a
    # leader has no cue to correct the reader, so it is raised a band as
    # well and loses to any owned spot, with a leader if need be. Both
    # parts are off at an `own` weight of 0 and with `reach` infinite.
    if (own_weight > 0 && is.finite(reach)) {
      own_penalty <- pmax(0, pmin(clearance, reach) - other_clearance)
      band <- band + (own_penalty > 0 & !with_leader)
    }
    # The price of a leader reaches the score only through the `dist`
    # weight, so under a zero weight no leader needs pricing, then or later.
    # An occluding candidate's leader is deferred like a violating one's:
    # it only ever matters once no clear spot within the gate is left, and
    # under `price_clear = FALSE` a clear candidate's is deferred as well, to
    # be priced only if it could win.
    price <- with_leader &
      dist_weight != 0 &
      (price_violating | (price_clear & !(violating | occluding)))
    unpriced <- with_leader & dist_weight != 0 & !price
    leaders <- leader_crossing_length(
      cand,
      with_leader,
      own,
      nodes,
      ink,
      price = price,
      node_index = node_index
    )
    leader_extra <- leaders$extra
    # A leader through another node is raised past every other band, priced
    # or not: whether it crosses needs no ink, so it is never deferred.
    node_crossed <- leader_node_crossings(
      leaders$x0,
      leaders$y0,
      leaders$x1,
      leaders$y1,
      nodes,
      own_index,
      node_index = node_index
    )
    band <- band + label_crossing_band * (node_crossed > 0)
  }
  leader_extra <- leader_extra + occlusion_extra

  within <- within_score(
    center_dist,
    leader_extra,
    soft_penalty,
    own_penalty,
    cand$rank,
    weights
  )

  list(
    hard = hard,
    violating = violating,
    band = band,
    within = within,
    leader = leaders[c("x0", "y0", "x1", "y1")],
    center_dist = center_dist,
    soft_penalty = soft_penalty,
    own_penalty = own_penalty,
    unpriced = unpriced,
    occluding = occluding,
    occlusion = occlusion_extra,
    on_node = node_penalty > 0 | outside_area > 0
  )
}

#' The score that orders admissible candidates of one band
#'
#' The proximity pull toward the label's own node, extended by the priced
#' leader, plus the soft-zone penalty, the ownership penalty, and the
#' preference-rank tiebreak. Every operation is elementwise, so the score of
#' a candidate is the same whether it is computed alongside the label's
#' other candidates or on its own. `dist`, `soft`, and `own` default to 0
#' when absent so weights vectors from before those terms existed keep
#' working.
#'
#' @param center_dist Distance from each box center to the node center.
#' @param leader_extra Length each leader is priced at.
#' @param soft_penalty Penetration depth into the soft zones.
#' @param own_penalty How much nearer each box sits to a foreign disc than to
#'   its own, as `score_label_candidates()` computes it.
#' @param rank Preference rank of each candidate.
#' @param weights As in `place_dag_labels()`.
#' @return Numeric, one score per candidate.
#' @noRd
within_score <- function(
  center_dist,
  leader_extra,
  soft_penalty,
  own_penalty,
  rank,
  weights
) {
  dist_weight <- if ("dist" %in% names(weights)) weights[["dist"]] else 0
  soft_weight <- if ("soft" %in% names(weights)) weights[["soft"]] else 0
  own_weight <- if ("own" %in% names(weights)) weights[["own"]] else 0
  dist_weight *
    (center_dist + leader_extra) +
    soft_weight * soft_penalty +
    own_weight * own_penalty +
    weights[["prefer"]] * rank
}

#' Length a leader is priced at, for itself and for what it crosses
#'
#' The leader of a candidate runs from the edge of the label's node disc to
#' the nearest point of the box. Its price starts at its own length, so that
#' among candidates that need a leader the engine still pulls toward the
#' node. Each ink point within the edge margin of the segment then adds
#' `label_leader_ink_cost` mm, and each disc other than the label's own that
#' the segment crosses adds `label_leader_disc_cost` times its radius, so a
#' longer leader over open space beats a shorter one over ink.
#'
#' @param cand Candidate list from `label_candidates()`.
#' @param with_leader Logical per candidate, whether a leader would be drawn.
#' @param own The label's own node, as in `score_label_candidates()`.
#' @param nodes Node discs.
#' @param ink Prepared points from `label_ink_points()`.
#' @param price Logical per candidate, which of the leaders to price for
#'   what they cross; the others get a segment and their own length but no
#'   crossing price. Every leader by default. The price of a leader is
#'   computed per candidate, so pricing a subset gives each of its
#'   candidates the value pricing every leader would.
#' @return A list with `extra`, the priced length per candidate (0 for
#'   candidates without a leader), and the leader segments `x0`, `y0`, `x1`,
#'   `y1` (`NA` for candidates without one).
#' @noRd
leader_crossing_length <- function(
  cand,
  with_leader,
  own,
  nodes,
  ink,
  price = with_leader,
  node_index = NULL
) {
  n_cand <- length(cand$x)
  extra <- numeric(n_cand)
  segment <- list(
    x0 = rep(NA_real_, n_cand),
    y0 = rep(NA_real_, n_cand),
    x1 = rep(NA_real_, n_cand),
    y1 = rep(NA_real_, n_cand)
  )
  idx <- which(with_leader)
  if (length(idx) == 0) {
    return(c(list(extra = extra), segment))
  }

  # The leader runs from the disc edge to the nearest point of the box, as it
  # is drawn; a candidate past the leader threshold is clear of its own
  # disc, so the direction is well defined.
  near_x <- pmin(pmax(own$x, cand$xmin[idx]), cand$xmax[idx])
  near_y <- pmin(pmax(own$y, cand$ymin[idx]), cand$ymax[idx])
  length <- sqrt((near_x - own$x)^2 + (near_y - own$y)^2)
  start_x <- own$x + own$radius * (near_x - own$x) / length
  start_y <- own$y + own$radius * (near_y - own$y) / length
  segment$x0[idx] <- start_x
  segment$y0[idx] <- start_y
  segment$x1[idx] <- near_x
  segment$y1[idx] <- near_y

  # Every leader is priced at its own length, from the disc edge to the box.
  # This part of the price needs no ink, so it is never deferred.
  extra[idx] <- length - own$radius

  # From here on only the leaders to be priced for their crossings take part.
  priced <- which(price[idx])
  if (length(priced) == 0) {
    return(c(list(extra = extra), segment))
  }
  idx <- idx[priced]
  near_x <- near_x[priced]
  near_y <- near_y[priced]
  start_x <- start_x[priced]
  start_y <- start_y[priced]

  if (length(ink$x) > 0) {
    crossed <- row_segment_counts(
      ink$rows,
      start_x,
      start_y,
      near_x,
      near_y,
      label_edge_clearance,
      ink$x,
      ink$y
    )
    extra[idx] <- extra[idx] + label_leader_ink_cost * crossed
  }

  # A leader crosses a disc only when its centre lies within the radius of
  # the segment, so each leader is compared with the nodes near its bounding
  # box alone; the others add an exact zero to the sum, which is formed in
  # node order as the dense sum would be.
  if (nrow(nodes) > 0) {
    own_index <- which.min((nodes$x - own$x)^2 + (nodes$y - own$y)^2)
    if (nrow(nodes) > 1) {
      node_index <- node_index %||% label_node_index(label_node_shapes(nodes))
      grow <- max(nodes$radius) + label_index_slack
      near <- label_cell_pairs(
        node_index,
        pmin(start_x, near_x) - grow,
        pmin(start_y, near_y) - grow,
        pmax(start_x, near_x) + grow,
        pmax(start_y, near_y) + grow
      )
      keep <- near$point != own_index
      ci <- near$box[keep]
      nj <- near$point[keep]
      count_label_work(length(nj))
      dist <- label_dist_to_edge(
        nodes$x[nj],
        nodes$y[nj],
        start_x[ci],
        start_y[ci],
        near_x[ci],
        near_y[ci]
      )
      crossed <- (dist < nodes$radius[nj]) * nodes$radius[nj]
      hit <- crossed > 0
      extra[idx] <- extra[idx] +
        label_leader_disc_cost *
          sparse_row_sums(ci[hit], nj[hit], crossed[hit], length(idx))
    }
  }

  c(list(extra = extra), segment)
}

#' Count what each placed label box still hits
#'
#' The count a label is judged against by `max.overlaps`: the nodes its box
#' penetrates, the distinct drawn edges within the engine's margins, the
#' other boxes it overlaps, and one more when it spills `bounds`, and, for a
#' label drawn with a leader, every other node and every other label's box
#' the leader runs through. A node is measured as the disc of its radius, or
#' as the square it is drawn as when `square` marks it so. The count is zero
#' exactly when the box violates no hard constraint and its leader crosses
#' no node or box, so a label the engine placed cleanly is never dropped.
#'
#' @param boxes Data frame with columns `xmin`, `ymin`, `xmax`, `ymax`.
#' @param nodes,edges,bounds As in `place_dag_labels()`; `nodes` may carry
#'   the `square` and `outline` columns the grob gives the engine.
#' @param leaders `NULL`, for boxes drawn without leaders, or a data frame
#'   with one row per box: the leader segment `x0`, `y0`, `x1`, `y1` (`NA`
#'   for a box drawn without one) and `node`, the row of `nodes` the leader
#'   starts from.
#' @return Integer, one element per box.
#' @noRd
label_box_overlap_counts <- function(
  boxes,
  nodes,
  edges,
  bounds,
  leaders = NULL
) {
  n <- nrow(boxes)
  if (n == 0) {
    return(integer())
  }
  nodes <- label_node_shapes(nodes)

  edge_hits <- ink_box_edge_hits(
    boxes$xmin,
    boxes$ymin,
    boxes$xmax,
    boxes$ymax,
    label_ink_points(edges)
  )

  node_hits <- integer(n)
  if (nrow(nodes) > 0) {
    i <- rep(seq_len(n), times = nrow(nodes))
    j <- rep(seq_len(nrow(nodes)), each = n)
    dist <- rect_point_dist(
      boxes$xmin[i],
      boxes$ymin[i],
      boxes$xmax[i],
      boxes$ymax[i],
      nodes$x[j],
      nodes$y[j]
    )
    hit <- dist < nodes$radius[j] + label_node_clearance
    square <- nodes$square[j]
    if (any(square)) {
      hit[square] <- square_box_clearance(
        boxes$xmin[i[square]],
        boxes$ymin[i[square]],
        boxes$xmax[i[square]],
        boxes$ymax[i[square]],
        nodes$x[j[square]],
        nodes$y[j[square]],
        nodes$half_side[j[square]]
      ) <
        label_node_clearance
    }
    node_hits <- rowSums(matrix(hit, nrow = n))
  }

  box_hits <- integer(n)
  if (n > 1) {
    i <- rep(seq_len(n), times = n)
    j <- rep(seq_len(n), each = n)
    area <- rect_overlap_area(
      boxes$xmin[i],
      boxes$ymin[i],
      boxes$xmax[i],
      boxes$ymax[i],
      boxes$xmin[j],
      boxes$ymin[j],
      boxes$xmax[j],
      boxes$ymax[j]
    )
    area[i == j] <- 0
    box_hits <- rowSums(matrix(area > 0, nrow = n))
  }

  outside <- boxes$xmin < bounds[[1]] |
    boxes$ymin < bounds[[2]] |
    boxes$xmax > bounds[[3]] |
    boxes$ymax > bounds[[4]]

  leader_hits <- integer(n)
  if (!is.null(leaders)) {
    leader_hits <- leader_node_crossings(
      leaders$x0,
      leaders$y0,
      leaders$x1,
      leaders$y1,
      nodes,
      leaders$node
    ) +
      leader_box_crossings(leaders, boxes)
  }

  as.integer(edge_hits + node_hits + box_hits + outside + leader_hits)
}

#' The shape each node is drawn as
#'
#' The clearance tests measure a node as the disc of its `radius`, except a
#' node the grob marks `square`, which is the axis-aligned square of half
#' side its `outline`, or of its `radius` where the outline is unknown.
#'
#' @param nodes Data frame with columns `x`, `y`, and `radius`, and
#'   optionally `square` and `outline`.
#' @return `nodes`, with `square` as a logical column with no missing values
#'   and `half_side`, the half side of each square node (`NA` for a disc).
#' @noRd
label_node_shapes <- function(nodes) {
  n <- nrow(nodes)
  square <- (nodes$square %||% logical(n)) %in% TRUE
  outline <- as.numeric(nodes$outline %||% rep(NA_real_, n))
  half_side <- ifelse(is.finite(outline), outline, nodes$radius)
  nodes$square <- square
  nodes$half_side <- ifelse(square, half_side, NA_real_)
  nodes
}

#' Signed clearance from boxes to square nodes
#'
#' The distance between each box and the axis-aligned square of half side
#' `half` centered at `(px, py)`, or, when the two overlap, minus the depth of
#' the overlap along the axis it is shallowest on. All arguments recycle.
#'
#' @param xmin,ymin,xmax,ymax Box limits.
#' @param px,py Square centers.
#' @param half Half sides of the squares.
#' @return Numeric vector of clearances in mm.
#' @noRd
square_box_clearance <- function(xmin, ymin, xmax, ymax, px, py, half) {
  count_label_work(max(length(xmin), length(px)))
  gap_x <- pmax.int(xmin - px, px - xmax, 0) - half
  gap_y <- pmax.int(ymin - py, py - ymax, 0) - half
  apart <- gap_x > 0 | gap_y > 0
  ifelse(
    apart,
    sqrt(pmax.int(gap_x, 0)^2 + pmax.int(gap_y, 0)^2),
    pmax.int(gap_x, gap_y)
  )
}

#' Count the nodes each leader runs through
#'
#' A leader runs through a disc when it passes nearer its center than its
#' radius and `label_node_clearance`, and through a square node when it
#' comes nearer the square than that clearance. The margin covers the
#' outline stroke, which the drawn node carries a little past the radius it
#' is modelled with. The node a leader starts from never counts.
#'
#' @param x0,y0,x1,y1 Leader segments, `NA` where a label has none.
#' @param nodes Nodes as `label_node_shapes()` returns them.
#' @param own The row of `nodes` each leader starts from, recycled.
#' @return Integer, one count per segment.
#' @noRd
leader_node_crossings <- function(
  x0,
  y0,
  x1,
  y1,
  nodes,
  own,
  node_index = NULL
) {
  n <- length(x0)
  crossed <- integer(n)
  drawn <- which(!is.na(x0))
  if (length(drawn) == 0 || nrow(nodes) == 0) {
    return(crossed)
  }
  nodes <- label_node_shapes(nodes)
  own <- rep_len(own, n)[drawn]
  x0 <- x0[drawn]
  y0 <- y0[drawn]
  x1 <- x1[drawn]
  y1 <- y1[drawn]
  seg_xmin <- pmin.int(x0, x1)
  seg_xmax <- pmax.int(x0, x1)
  seg_ymin <- pmin.int(y0, y1)
  seg_ymax <- pmax.int(y0, y1)
  extent <- ifelse(nodes$square, nodes$half_side, nodes$radius) +
    label_node_clearance

  # Only a leader whose bounding box reaches a node's can cross it, so each
  # leader is paired with the nodes whose centres lie within the widest
  # extent of its bounding box, and each pair then takes the same bounding
  # box test and the same exact test a scan over every node would.
  node_index <- node_index %||% label_node_index(nodes)
  grow <- max(extent) + label_index_slack
  pairs <- label_cell_pairs(
    node_index,
    seg_xmin - grow,
    seg_ymin - grow,
    seg_xmax + grow,
    seg_ymax + grow
  )
  s <- pairs$box
  k <- pairs$point
  near <- which(
    own[s] != k &
      seg_xmin[s] <= nodes$x[k] + extent[k] &
      seg_xmax[s] >= nodes$x[k] - extent[k] &
      seg_ymin[s] <= nodes$y[k] + extent[k] &
      seg_ymax[s] >= nodes$y[k] - extent[k]
  )
  s <- s[near]
  k <- k[near]
  if (length(s) == 0) {
    return(crossed)
  }
  hit <- logical(length(s))
  square <- nodes$square[k]
  if (any(square)) {
    sq <- which(square)
    half <- nodes$half_side[k[sq]]
    hit[sq] <- rect_segment_dist(
      nodes$x[k[sq]] - half,
      nodes$y[k[sq]] - half,
      nodes$x[k[sq]] + half,
      nodes$y[k[sq]] + half,
      x0[s[sq]],
      y0[s[sq]],
      x1[s[sq]],
      y1[s[sq]]
    ) <
      label_node_clearance
  }
  if (!all(square)) {
    disc <- which(!square)
    count_label_work(length(disc))
    hit[disc] <- dist_to_edge(
      nodes$x[k[disc]],
      nodes$y[k[disc]],
      x0[s[disc]],
      y0[s[disc]],
      x1[s[disc]],
      y1[s[disc]]
    ) <
      nodes$radius[k[disc]] + label_node_clearance
  }
  crossed[drawn] <- tabulate(s[hit], nbins = length(drawn))
  crossed
}

#' Count the other labels' boxes each leader runs through
#'
#' @param leaders Leader segments `x0`, `y0`, `x1`, `y1`, one row per box,
#'   `NA` where a label has none.
#' @param boxes Data frame with columns `xmin`, `ymin`, `xmax`, `ymax`.
#' @return Integer, one count per box: the boxes other than its own that its
#'   leader intersects.
#' @noRd
leader_box_crossings <- function(leaders, boxes) {
  n <- nrow(boxes)
  crossed <- integer(n)
  drawn <- which(!is.na(leaders$x0))
  if (length(drawn) == 0 || n < 2) {
    return(crossed)
  }
  i <- rep(drawn, times = n)
  k <- rep(seq_len(n), each = length(drawn))
  keep <- i != k
  i <- i[keep]
  k <- k[keep]
  dist <- rect_segment_dist(
    boxes$xmin[k],
    boxes$ymin[k],
    boxes$xmax[k],
    boxes$ymax[k],
    leaders$x0[i],
    leaders$y0[i],
    leaders$x1[i],
    leaders$y1[i]
  )
  tabulate(i[dist == 0], nbins = n)
}

#' Radius of the node disc nearest each label's node center
#'
#' @param x,y Numeric vectors of label node centers.
#' @param nodes Data frame with columns `x`, `y`, and `radius`.
#' @return Numeric vector of radii; 0 when `nodes` has no rows.
#' @noRd
nearest_node_radius <- function(x, y, nodes) {
  if (nrow(nodes) == 0) {
    return(rep(0, length(x)))
  }
  nodes$radius[nearest_node_index(x, y, nodes)]
}

#' Row of the node nearest each label's node center
#'
#' @param x,y Numeric vectors of label node centers.
#' @param nodes Data frame with columns `x` and `y`, with at least one row.
#' @return Integer vector of rows of `nodes`.
#' @noRd
nearest_node_index <- function(x, y, nodes) {
  vapply(
    seq_along(x),
    function(i) {
      which.min((nodes$x - x[i])^2 + (nodes$y - y[i])^2)
    },
    integer(1)
  )
}

#' Distance from points to axis-aligned rectangles
#'
#' Euclidean distance from each point to the nearest point of the matching
#' rectangle; 0 when the point lies inside. All arguments recycle.
#'
#' @param xmin,ymin,xmax,ymax Rectangle limits.
#' @param px,py Point coordinates.
#' @return Numeric vector of distances.
#' @noRd
rect_point_dist <- function(xmin, ymin, xmax, ymax, px, py) {
  count_label_work(max(length(xmin), length(px)))
  lk_rect_point_dist(
    as.double(xmin),
    as.double(ymin),
    as.double(xmax),
    as.double(ymax),
    as.double(px),
    as.double(py)
  )
}

#' Overlap area of axis-aligned rectangle pairs
#'
#' @param axmin,aymin,axmax,aymax First rectangle limits.
#' @param bxmin,bymin,bxmax,bymax Second rectangle limits. All arguments
#'   recycle.
#' @return Numeric vector of intersection areas; 0 for disjoint pairs.
#' @noRd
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
  lk_rect_overlap_area(
    as.double(axmin),
    as.double(aymin),
    as.double(axmax),
    as.double(aymax),
    as.double(bxmin),
    as.double(bymin),
    as.double(bxmax),
    as.double(bymax)
  )
}

#' Distance from segments to axis-aligned rectangles
#'
#' Exact minimum Euclidean distance between each segment from `(x1, y1)` to
#' `(x2, y2)` and the matching rectangle: 0 when they intersect (tested by
#' Liang-Barsky clipping), otherwise the minimum over the segment endpoints
#' against the rectangle and the rectangle corners against the segment,
#' where the distance between disjoint convex shapes is always attained.
#'
#' @param xmin,ymin,xmax,ymax Rectangle limit vectors.
#' @param x1,y1,x2,y2 Segment endpoint vectors, the same length as the
#'   rectangle limits.
#' @return Numeric vector of distances, one per rectangle-segment pair.
#' @noRd
rect_segment_dist <- function(xmin, ymin, xmax, ymax, x1, y1, x2, y2) {
  n <- length(xmin)
  # the clipping and the four corner distances, then the two endpoint
  # distances
  count_label_work(5 * n)
  count_label_work(max(n, length(x1)))
  count_label_work(max(n, length(x2)))
  stopifnot(
    length(ymin) == n,
    length(xmax) == n,
    length(ymax) == n,
    length(x1) == n,
    length(y1) == n,
    length(x2) == n,
    length(y2) == n
  )
  lk_rect_segment_dist(
    as.double(xmin),
    as.double(ymin),
    as.double(xmax),
    as.double(ymax),
    as.double(x1),
    as.double(y1),
    as.double(x2),
    as.double(y2)
  )
}

label_dist_to_edge <- function(px, py, x, y, xend, yend) {
  lk_dist_to_edge(
    as.double(px),
    as.double(py),
    as.double(x),
    as.double(y),
    as.double(xend),
    as.double(yend)
  )
}

# Layer machinery for the automatic label geoms. The stat gathers everything
# the placement engine needs, in data units, as role-tagged rows of one data
# frame; the geoms defer measurement and placement to draw time, when the
# panel's size in millimetres is known, so the same plot places its labels
# the same way at every device size.

StatNodesLabelAuto <- ggplot2::ggproto(
  "StatNodesLabelAuto",
  ggplot2::Stat,
  required_aes = c("x", "y", "label"),
  optional_aes = c("xend", "yend"),
  extra_params = c(
    "na.rm",
    "node_size",
    "n_edge_points",
    "n_node_points",
    "edge_geometry",
    "edge_end_caps"
  ),
  compute_layer = function(self, data, params, layout) {
    check_label_stat_aes(data, self$required_aes, "The automatic label geoms")
    data$label <- label_as_text(data$label)
    node_size <- params$node_size %||% ggdag_option("node_size", 16)
    n_edge_points <- params$n_edge_points %||% 20
    has_edges <- all(c("xend", "yend") %in% names(data))

    # Every node in the layer is an obstacle, whether or not it carries a
    # label, and a node an edge only arrives at is one too. The routed edge
    # grob collects its obstacles from the same helper, so the router is
    # given one node set however the panel is drawn.
    panels <- unique(data$PANEL)
    all_nodes <- do.call(
      rbind,
      lapply(seq_along(panels), function(i) {
        centers <- panel_node_centers(
          data[data$PANEL == panels[i], , drop = FALSE]
        )
        centers$PANEL <- panels[i]
        centers
      })
    )

    edge_rows <- NULL
    if (has_edges) {
      edges <- unique(data[
        !is.na(data$xend),
        c("x", "y", "xend", "yend", "PANEL")
      ])
      geometry <- panel_edge_geometry(params$edge_geometry, layout)
      edge_points <- repel_edge_points(
        edges,
        n_edge_points,
        geometry,
        layout,
        include_endpoints = TRUE,
        trace_arrows = TRUE
      )
      if (!is.null(edge_points)) {
        # A routed edge arrives as the two endpoints of its chord and the
        # spec it is routed with; the geom rebuilds its path at draw time,
        # where the millimetres the router works in are known.
        edge_rows <- data.frame(
          ggdag_role = "edge",
          label = "",
          x = edge_points$x,
          y = edge_points$y,
          edge_id = edge_points$edge_id,
          PANEL = edge_points$PANEL,
          stringsAsFactors = FALSE
        )
        for (name in route_spec_columns) {
          edge_rows[[name]] <- spec_column(
            edge_points,
            name,
            route_spec_blanks[[name]]
          )
        }
        # where the plot's edges stop beyond the node at each end, each traced
        # edge is cut back there; an edge left `NA` takes the geom's cap, which
        # is the cap those edges stop at where no node is drawn
        caps <- traced_edge_caps(
          edges,
          edge_points,
          params$edge_end_caps,
          rescale_edge_geometry(geometry, layout)
        )
        edge_rows$cap_fins <- caps$start
        edge_rows$cap_head <- caps$end
        edge_rows$square_fins <- caps$start_square
        edge_rows$square_head <- caps$end_square
        edge_rows$cap_fallback <- caps$fallback
      }
    }

    label_rows <- data
    if (has_edges) {
      label_rows <- dplyr::select(label_rows, -"xend", -"yend")
    }
    label_rows <- label_rows[!is.na(label_rows$label), , drop = FALSE]
    label_rows <- one_row_per_node(label_rows)
    if (nrow(label_rows) > 0) {
      label_rows$ggdag_role <- "label"
    }

    # the shape each node is drawn with, where the plot's edge layers know
    # the nodes, whether their ends follow the nodes or are capped by the
    # user, so that a routed edge is rebuilt around the same discs and cut at
    # the same caps the routed layer draws it with
    shapes <- edge_end_nodes(
      all_nodes$PANEL,
      all_nodes$x,
      all_nodes$y,
      params$edge_end_caps$nodes
    )
    node_rows <- data.frame(
      ggdag_role = "node",
      label = "",
      x = all_nodes$x,
      y = all_nodes$y,
      node_size = node_size,
      node_outline = shapes$outline,
      node_square = shapes$square,
      node_gap = params$edge_end_caps$gap %||% NA_real_,
      PANEL = all_nodes$PANEL,
      stringsAsFactors = FALSE
    )

    out <- dplyr::bind_rows(label_rows, node_rows, edge_rows)
    out$group <- -1L
    reserve_label_room(out, node_size, n_nodes = nrow(all_nodes))
  }
)

GeomDagLabelAuto <- ggplot2::ggproto(
  "GeomDagLabelAuto",
  ggplot2::Geom,
  required_aes = c("x", "y"),
  default_aes = ggplot2::aes(
    colour = "black",
    fill = "white",
    size = 3.88,
    alpha = NA,
    family = "",
    fontface = 1,
    lineheight = 1.2
  ),
  draw_key = ggplot2::draw_key_label,
  boxed = TRUE,
  # Every panel of one drawn layer shares a tally, so the labels no panel
  # could place are reported once for the whole picture rather than once per
  # panel. See `new_label_draw()` for how the tally decides when to warn.
  draw_layer = function(self, data, params, layout, coord) {
    grobs <- ggplot2::ggproto_parent(ggplot2::Geom, self)$draw_layer(
      data,
      params,
      layout,
      coord
    )
    if (isTRUE(params$parse)) {
      warn_label_parse_several(data$label)
    }
    labelled <- vapply(grobs, inherits, logical(1), "dag_labels_auto")
    if (!any(labelled)) {
      return(grobs)
    }
    draw <- new_label_draw(sum(labelled))
    grobs[labelled] <- lapply(grobs[labelled], function(grob) {
      grob[["draw"]] <- draw
      grob
    })
    grobs
  },
  draw_panel = function(
    self,
    data,
    panel_params,
    coord,
    gap = 2,
    edge_cap = NULL,
    n_edge_points = NULL,
    label.padding = grid::unit(0.25, "lines"),
    label.r = grid::unit(0.15, "lines"),
    label.size = 0.25,
    min.segment.length = 5,
    segment.colour = "grey50",
    segment.size = 0.5,
    max.overlaps = Inf,
    wrap = NULL,
    parse = FALSE,
    na.rm = FALSE
  ) {
    coords <- coord$transform(data, panel_params)
    if (!"ggdag_role" %in% names(coords)) {
      coords$ggdag_role <- "label"
    }

    # a label of white space alone would draw an empty box, so it is left
    # out like an empty one
    labels <- coords[
      coords$ggdag_role == "label" & !is_blank_label(coords$label),
      ,
      drop = FALSE
    ]
    if (nrow(labels) == 0) {
      return(ggplot2::zeroGrob())
    }

    nodes <- coords[coords$ggdag_role == "node", , drop = FALSE]
    # the router routes around the discs the plot draws, so an unknown node
    # size falls back to the option the node layers are drawn at, which is
    # the fallback the routed edge grob takes as well
    default_size <- ggdag_option("node_size", 16)
    if (!"node_size" %in% names(nodes)) {
      nodes$node_size <- default_size
    }
    nodes$node_size[is.na(nodes$node_size)] <- default_size
    node_size <- if (nrow(nodes) > 0) nodes$node_size[[1]] else default_size

    edges <- coords[coords$ggdag_role == "edge", , drop = FALSE]
    if (!"edge_id" %in% names(edges)) {
      edges$edge_id <- character(nrow(edges))
    }
    # Each traced edge is cut back at its start (`cap_fins`) and its end
    # (`cap_head`) by the cap the stat found for that end, and by the single
    # cap where it found none. A cap given to the geom is the user's, and
    # cuts every edge. Without it, the single cap is the one the plot's edges
    # stop at where no node is drawn, which the stat found with the caps at
    # each end (`cap_fallback`), and otherwise the option, or the cap of a
    # circle node of the size the nodes are drawn at.
    followed <- edges[["cap_fallback"]]
    followed <- followed[!is.na(followed)]
    cap <- edge_cap %||%
      (if (length(followed) > 0) followed[[1]]) %||%
      ggdag_option("edge_cap", NULL) %||%
      single_edge_cap(NULL, node_size)
    for (end in c("cap_fins", "cap_head")) {
      found <- if (is.null(edge_cap)) edges[[end]]
      found <- found %||% rep(NA_real_, nrow(edges))
      # a cap at a square node is the half side of the square the tip lies
      # on, turned into the straight-line cut once the edge is traced in
      # millimetres; a cap taken from elsewhere is that cut already
      square <- sub("^cap_", "square_", end)
      is_square <- if (is.null(edge_cap)) edges[[square]]
      is_square <- (is_square %||% rep(FALSE, nrow(edges))) & !is.na(found)
      found[is.na(found)] <- cap
      edges[[end]] <- found
      edges[[square]] <- is_square %in% TRUE
    }
    node_shape_columns <- c(
      "node_outline",
      "node_square",
      "node_gap"
    )
    for (name in node_shape_columns) {
      if (!name %in% names(nodes)) {
        nodes[[name]] <- rep(NA, nrow(nodes))
      }
    }
    # A routed edge arrives as its chord and the spec it is routed with, so
    # the spec travels to draw time with it.
    for (name in route_spec_columns) {
      if (!name %in% names(edges)) {
        edges[[name]] <- rep(route_spec_blanks[[name]], nrow(edges))
      }
    }

    # Positions stay in the panel's native units here; makeContent() converts
    # them with the panel viewport in place, so the millimetres it measures
    # are the millimetres of the device the plot is drawn on.
    grid::gTree(
      labels = labels,
      nodes = nodes[,
        c("x", "y", "node_size", node_shape_columns),
        drop = FALSE
      ],
      edges = edges[,
        c(
          "edge_id",
          "x",
          "y",
          "cap_fins",
          "cap_head",
          "square_fins",
          "square_head",
          route_spec_columns
        ),
        drop = FALSE
      ],
      params = list(
        boxed = isTRUE(self$boxed),
        gap = gap,
        edge_cap = cap,
        node_size = node_size,
        n_edge_points = n_edge_points %||% 20,
        label.padding = label.padding,
        label.r = label.r,
        label.size = label.size,
        min.segment.length = min.segment.length,
        segment.colour = segment.colour,
        segment.size = segment.size,
        max.overlaps = max.overlaps %||% Inf,
        wrap = wrap,
        parse = isTRUE(parse)
      ),
      draw = NULL,
      cl = "dag_labels_auto"
    )
  }
)

GeomDagTextAuto <- ggplot2::ggproto(
  "GeomDagTextAuto",
  GeomDagLabelAuto,
  default_aes = ggplot2::aes(
    colour = "black",
    size = 3.88,
    alpha = NA,
    family = "",
    fontface = 1,
    lineheight = 1.2
  ),
  draw_key = ggplot2::draw_key_text,
  boxed = FALSE
)

#' Wrap label text to a width in characters
#'
#' A line break the user wrote is a break they meant, so each label is split
#' on its own newlines first and every piece is wrapped on its own. A label
#' already broken to fit keeps the shape it was given, and a run of two
#' newlines stays an empty line.
#'
#' @param label Character vector of label text.
#' @param width Width in characters, or `NULL`/`NA` for no wrapping.
#' @return `label`, with each element's lines joined by newlines.
#' @noRd
wrap_label_text <- function(label, width) {
  if (is.null(width) || length(width) == 0 || is.na(width[[1]])) {
    return(label)
  }
  vapply(
    label,
    function(text) {
      if (is.na(text)) {
        return(text)
      }
      # `strwrap()` never breaks a word, so a label with no space in it, or
      # one whose words are longer than the width, is left as it is
      pieces <- strsplit(text, "\n", fixed = TRUE)[[1]]
      if (length(pieces) == 0) {
        return(text)
      }
      wrapped <- vapply(
        pieces,
        function(piece) {
          paste(strwrap(piece, width = width[[1]]), collapse = "\n")
        },
        character(1),
        USE.NAMES = FALSE
      )
      paste(wrapped, collapse = "\n")
    },
    character(1),
    USE.NAMES = FALSE
  )
}

#' Parse label text into the expressions it is drawn as
#'
#' Each label becomes one element of an expression vector, as
#' `ggplot2::geom_text(parse = TRUE)` reads it: a label that parses to
#' several expressions is drawn as the first, and one that parses to none,
#' such as an empty string, as `NA`.
#'
#' @param label Character vector of label text.
#' @return An expression vector, one element per label.
#' @noRd
parse_label_text <- function(label) {
  label <- as.character(label)
  out <- vector("expression", length(label))
  for (i in seq_along(label)) {
    parsed <- parse(text = label[[i]], keep.source = FALSE)
    out[[i]] <- if (length(parsed) == 0) NA else parsed[[1]]
  }
  out
}

#' Warn about labels that parse to several expressions
#'
#' A parsed label is drawn as its first expression only, so a label such as
#' `"alpha\nbeta"`, which parses to two, would otherwise lose its second
#' part without a word. A label that does not parse is left for the draw to
#' report.
#'
#' @param label Character vector of label text.
#' @return `TRUE` if a warning was signalled, `FALSE` otherwise, invisibly.
#' @noRd
warn_label_parse_several <- function(label) {
  label <- unique(as.character(label[!is.na(label)]))
  n_parsed <- vapply(
    label,
    function(text) {
      tryCatch(
        length(parse(text = text, keep.source = FALSE)),
        error = function(cnd) 1L
      )
    },
    integer(1),
    USE.NAMES = FALSE
  )
  several <- label[n_parsed > 1]
  if (length(several) == 0) {
    return(invisible(FALSE))
  }
  # quoted and escaped here rather than by `{.val}`, which prints the line
  # break that splits such a label as a space
  several_names <- cli::cli_vec(
    encodeString(several, quote = "\""),
    list("vec-trunc" = length(several))
  )
  warn(
    c(
      "{length(several)} label{?s} parse{?s/} to more than one expression, and only the first is drawn: {several_names}.",
      "i" = "Join the parts into one expression, such as {.code atop(alpha, beta)} for two lines or {.code paste(alpha, beta)} for one."
    ),
    warning_class = "ggdag_label_parse_warning"
  )
  invisible(TRUE)
}

#' Check a leader threshold
#'
#' `min.segment.length` is a distance in the millimeters the placement works
#' in, and a `grid::unit()` is accepted because that is how a distance is
#' written everywhere else in a ggplot2 layer; it is resolved to millimeters
#' at draw time, where a device is open. A unit built by arithmetic has no
#' amount to read until then, so only its length is checked here.
#'
#' @param value The threshold to check.
#' @param call The calling environment, for the error message.
#' @return `value`, invisibly.
#' @noRd
check_min_segment_length <- function(value, call = rlang::caller_env()) {
  ok <- if (grid::is.unit(value)) {
    amount <- tryCatch(as.numeric(value), error = function(e) NULL)
    length(value) == 1 &&
      (length(amount) != 1 || (!is.na(amount) && amount > 0))
  } else {
    is.numeric(value) &&
      length(value) == 1 &&
      !is.na(value) &&
      value > 0
  }

  if (!ok) {
    abort(
      c(
        paste0(
          "{.arg min.segment.length} must be a single positive number of ",
          "millimeters, {.code Inf}, or a {.fn grid::unit}."
        ),
        "x" = "You provided {.obj_type_friendly {value}}."
      ),
      error_class = "ggdag_type_error",
      call = call
    )
  }

  invisible(value)
}

#' Check a label allowance
#'
#' `max.overlaps` is a count of the things a placed label may still hit, so
#' it is a single number of at least 0, with `Inf` drawing every label.
#'
#' @param value The allowance to check.
#' @param call The calling environment, for the error message.
#' @return `value`, invisibly.
#' @noRd
check_max_overlaps <- function(value, call = rlang::caller_env()) {
  ok <- !grid::is.unit(value) &&
    is.numeric(value) &&
    length(value) == 1 &&
    !is.na(value) &&
    value >= 0
  if (!ok) {
    abort(
      c(
        "{.arg max.overlaps} must be a single number of at least 0, or {.code Inf}.",
        "x" = "You provided {.obj_type_friendly {value}}."
      ),
      error_class = "ggdag_type_error",
      call = call
    )
  }

  invisible(value)
}

#' Check a label clearance
#'
#' `gap` is a distance in the millimeters the placement works in, checked
#' here so that a bad value fails when the layer is built rather than when
#' the plot is drawn.
#'
#' @param value The clearance to check.
#' @param call The calling environment, for the error message.
#' @return `value`, invisibly.
#' @noRd
check_label_gap <- function(value, call = rlang::caller_env()) {
  ok <- !grid::is.unit(value) &&
    is.numeric(value) &&
    length(value) == 1 &&
    is.finite(value) &&
    value >= 0
  if (!ok) {
    abort(
      c(
        "{.arg gap} must be a single finite number of millimeters, at least 0.",
        "x" = "You provided {.obj_type_friendly {value}}."
      ),
      error_class = "ggdag_type_error",
      call = call
    )
  }

  invisible(value)
}

#' Check a plotmath switch
#'
#' @param value The switch to check.
#' @param call The calling environment, for the error message.
#' @return `value`, invisibly.
#' @noRd
check_label_parse <- function(value, call = rlang::caller_env()) {
  if (!rlang::is_bool(value)) {
    abort(
      c(
        "{.arg parse} must be {.code TRUE} or {.code FALSE}.",
        "x" = "You provided {.obj_type_friendly {value}}."
      ),
      error_class = "ggdag_type_error",
      call = call
    )
  }

  invisible(value)
}

#' A tally of the labels one drawn layer could not place
#'
#' One warning belongs to one draw, not to one panel and not to one call of
#' `makeContent()`. The tally is an environment `draw_layer()` attaches to
#' every panel's gTree of a layer: each panel records what it could not place
#' under its own grob name, and the panel that completes the tally signals
#' the warning for the union. A panel that records twice has begun another
#' draw of the same grobs, so the tally starts over and the panels of that
#' draw are counted once between them.
#'
#' What is spent is the warning, not the tally: a draw that placed every
#' label leaves the environment able to warn, so the same grobs drawn again
#' on a smaller device warn about the picture that draw made. Once a draw has
#' warned, drawing those grobs again (`grid::grid.force()` after a `print()`,
#' or a redraw on resize) stays quiet, while a fresh draw builds fresh grobs
#' and a fresh tally. Nothing here depends on the text of the warning, so
#' identical pictures drawn one after another each still warn.
#'
#' @param n_panels Number of panels the layer drew label trees for.
#' @return An environment.
#' @noRd
new_label_draw <- function(n_panels) {
  draw <- new.env(parent = emptyenv())
  draw$n_panels <- n_panels
  draw$panels <- list()
  draw$warned <- FALSE
  draw
}

#' Record one panel's unplaced labels and warn once the draw is complete
#'
#' @param x A drawn `dag_labels_auto` gTree, carrying `unresolved`, `dropped`,
#'   and the `draw` tally its layer attached.
#' @return `NULL`, invisibly.
#' @noRd
report_unresolved_labels <- function(x) {
  draw <- x$draw
  if (is.null(draw)) {
    return(invisible(NULL))
  }
  # A panel reporting for the second time is the first panel of another draw
  # of the same grobs, on another device or at another size, so what the
  # earlier draw left behind is cleared rather than counted with it.
  if (!is.null(draw$panels[[x$name]])) {
    draw$panels <- list()
  }
  draw$panels[[x$name]] <- list(
    unresolved = x$unresolved,
    dropped = x$dropped,
    parse = isTRUE(x$params$parse),
    budget = isTRUE(x$budget_reached)
  )
  if (draw$warned || length(draw$panels) < draw$n_panels) {
    return(invisible(NULL))
  }
  # one element per label, so two labels that share a text count twice
  collect <- function(field) {
    as.character(unlist(
      lapply(draw$panels, `[[`, field),
      use.names = FALSE
    ))
  }
  # Completing the tally is not warning: a draw that placed everything says
  # nothing and leaves the next draw free to speak for its own picture.
  draw$warned <- warn_unresolved_labels(
    collect("unresolved"),
    collect("dropped"),
    parse = any(vapply(draw$panels, `[[`, logical(1), "parse")),
    budget = any(vapply(draw$panels, `[[`, logical(1), "budget"))
  )
  invisible(NULL)
}

#' Warn about the labels a draw could not place
#'
#' The counts in the warning are of labels, one per unresolved row, and the
#' lists name each text once, so two labels that share a text count as two
#' and are named as one.
#'
#' @param unresolved Character vector with the text of each label the engine
#'   could not place clear of the drawing.
#' @param dropped Character vector with the text of each of those that was
#'   left out of the picture for exceeding `max.overlaps`; its rows are a
#'   subset of the rows of `unresolved`.
#' @param parse Whether the labels were parsed as plotmath, which `wrap`
#'   cannot break, so the hint does not offer it.
#' @param budget Whether placement stopped at its work budget in some panel,
#'   which the warning then says, since a label it did not finish searching
#'   for may have had a clear spot; its hint then suggests fewer or shorter
#'   labels, or the repelled labels, rather than a larger device.
#' @return `TRUE` if a warning was signalled, `FALSE` otherwise, invisibly.
#' @noRd
warn_unresolved_labels <- function(
  unresolved,
  dropped,
  parse = FALSE,
  budget = FALSE
) {
  # every dropped label is unresolved, so the first line counts and names it
  # even when a caller hands it in `dropped` alone
  n_unresolved <- max(length(unresolved), length(dropped))
  n_dropped <- length(dropped)
  if (n_unresolved == 0) {
    return(invisible(FALSE))
  }
  # A label the allowance kept is still sitting on the drawing, so the first
  # line names every label the engine could not place and the second says
  # which of them the allowance took out of the picture. A label was kept
  # exactly when more labels are unresolved than dropped, whether or not it
  # shares its text with a dropped one.
  kept_any <- n_dropped < n_unresolved
  # Every text is named, however many there are: cli would otherwise
  # shorten a long list, and a label left out of the picture would then be
  # left out of the warning as well.
  unresolved <- union(unresolved, dropped)
  dropped <- unique(dropped)
  unresolved_names <- cli::cli_vec(
    unresolved,
    list("vec-trunc" = length(unresolved))
  )
  dropped_names <- cli::cli_vec(dropped, list("vec-trunc" = length(dropped)))
  hint <- if (kept_any && parse) {
    "Draw the plot on a larger device or shorten the labels, or leave {cli::qty(n_unresolved)}{?it/them} out with {.code max.overlaps = 0}."
  } else if (kept_any) {
    "Draw the plot on a larger device, shorten the labels, wrap them with {.arg label_wrap} in {.fn ggdag} or {.fn geom_dag} (or {.arg wrap} in {.fn geom_dag_label_auto} and {.fn geom_dag_text_auto}), or leave {cli::qty(n_unresolved)}{?it/them} out with {.code max.overlaps = 0}."
  } else if (parse) {
    "Draw the plot on a larger device, or shorten the labels, to make room for {cli::qty(n_unresolved)}{?it/them}."
  } else {
    "Draw the plot on a larger device, shorten the labels, or wrap them with {.arg label_wrap} in {.fn ggdag} or {.fn geom_dag} (or {.arg wrap} in {.fn geom_dag_label_auto} and {.fn geom_dag_text_auto}) to make room for {cli::qty(n_unresolved)}{?it/them}."
  }
  # A plot that ran out of work rather than room is not helped by a larger
  # device so much as by fewer labels to place, or by the repelled labels,
  # which have no work budget.
  stopped <- if (budget) {
    hint <- "Label fewer nodes or shorten the labels, or place them with {.fn geom_dag_label_repel}, which has no work budget."
    c(
      "!" = "Placement stopped at its work budget before it had searched every label's spots."
    )
  }
  if (n_dropped > 0) {
    detail <- if (kept_any) {
      "{n_dropped} of them {?was/were} left out for overlapping more things than {.arg max.overlaps} allows: {.val {dropped_names}}."
    } else {
      "{cli::qty(n_dropped)}{?It/They} {?was/were} left out for overlapping more things than {.arg max.overlaps} allows."
    }
    warn(
      c(
        "{n_unresolved} label{?s} could not be placed in a clear spot: {.val {unresolved_names}}.",
        "x" = detail,
        stopped,
        "i" = hint
      ),
      warning_class = "ggdag_label_unresolved_warning"
    )
    return(invisible(TRUE))
  }
  warn(
    c(
      "{n_unresolved} label{?s} could not be placed in a clear spot: {.val {unresolved_names}}.",
      stopped,
      "i" = hint
    ),
    warning_class = "ggdag_label_unresolved_warning"
  )
  invisible(TRUE)
}

#' Compute and draw automatically placed labels
#'
#' Runs at draw time, inside the panel viewport, where positions in native
#' units convert to true millimeters: it measures every label's text, models
#' the drawn edges as the ink the reader sees, calls `place_dag_labels()`,
#' and emits the leader lines, boxes, and text of the final placement.
#'
#' The engine is given the panel inset by half a node radius on every side,
#' so no box is set down on the panel border, a reach of one and a half node
#' radii, within which a label sits whenever an admissible spot exists there,
#' and the leader threshold `min.segment.length`, so a leader is drawn only
#' when no admissible spot within that distance exists. After placement every
#' box is tested against the same hard constraints, and the labels whose box
#' still violates one are recorded on the tree as `unresolved`. A label that
#' hits more than `max.overlaps` things is left out of the picture entirely
#' and recorded as `dropped`; the labels that stay are not placed again.
#'
#' @param x A `dag_labels_auto` gTree built by `GeomDagLabelAuto$draw_panel()`.
#' @return `x`, with children set to the drawn grobs, the field `unresolved`
#'   set to the character vector of label texts whose box violates a hard
#'   constraint (`character(0)` when every box is clear), and the field
#'   `dropped` set to those of them that were not drawn.
#' @exportS3Method grid::makeContent
#' @noRd
makeContent.dag_labels_auto <- function(x) {
  labels <- x$labels
  par <- x$params

  # A leader threshold given as a unit is resolved here, where the device the
  # plot is drawn on is open, so everything downstream reads one number of
  # millimetres.
  if (grid::is.unit(par$min.segment.length)) {
    par$min.segment.length <- grid::convertWidth(
      par$min.segment.length,
      "mm",
      valueOnly = TRUE
    )
  }

  # The text is wrapped, or parsed into the expressions it is drawn as,
  # before it is measured, so the boxes the engine places are the boxes the
  # reader sees. The tree keeps the labels as the stat carried them, so
  # `unresolved` and the warning name a label the way the user wrote it.
  drawn_text <- if (isTRUE(par$parse)) {
    parse_label_text(labels$label)
  } else {
    wrap_label_text(labels$label, par$wrap)
  }

  mm_x <- function(value) {
    if (length(value) == 0) {
      return(numeric())
    }
    grid::convertX(grid::unit(value, "npc"), "mm", valueOnly = TRUE)
  }
  mm_y <- function(value) {
    if (length(value) == 0) {
      return(numeric())
    }
    grid::convertY(grid::unit(value, "npc"), "mm", valueOnly = TRUE)
  }
  as_unit <- function(value, default_units) {
    if (grid::is.unit(value)) value else grid::unit(value, default_units)
  }

  panel_width <- grid::convertWidth(
    grid::unit(1, "npc"),
    "mm",
    valueOnly = TRUE
  )
  panel_height <- grid::convertHeight(
    grid::unit(1, "npc"),
    "mm",
    valueOnly = TRUE
  )
  # A device too small to leave the panel any extent has no room for a
  # label anywhere, so none is drawn; the panel still completes the layer's
  # tally, with nothing to report.
  if (!(panel_width > 0 && panel_height > 0)) {
    x$unresolved <- character(0)
    x$dropped <- character(0)
    report_unresolved_labels(x)
    return(grid::setChildren(x, grid::gList()))
  }

  n <- nrow(labels)
  label_gp <- function(i) {
    grid::gpar(
      col = ggplot2::alpha(labels$colour[i], labels$alpha[i]),
      fontsize = labels$size[i] * ggplot2::.pt,
      fontfamily = labels$family[i],
      fontface = labels$fontface[i],
      lineheight = labels$lineheight[i]
    )
  }
  text_grobs <- lapply(seq_len(n), function(i) {
    grid::textGrob(drawn_text[i], gp = label_gp(i))
  })

  padding <- as_unit(par$label.padding, "lines")
  pad_w <- grid::convertWidth(padding, "mm", valueOnly = TRUE)
  pad_h <- grid::convertHeight(padding, "mm", valueOnly = TRUE)
  widths <- vapply(
    text_grobs,
    function(tg) {
      grid::convertWidth(grid::grobWidth(tg), "mm", valueOnly = TRUE)
    },
    numeric(1)
  ) +
    2 * pad_w
  heights <- vapply(
    text_grobs,
    function(tg) {
      grid::convertHeight(grid::grobHeight(tg), "mm", valueOnly = TRUE)
    },
    numeric(1)
  ) +
    2 * pad_h

  label_input <- data.frame(
    id = as.character(seq_len(n)),
    x = mm_x(labels$x),
    y = mm_y(labels$y),
    width = widths,
    height = heights
  )
  # The router names its nodes by position and breaks ties between equally
  # priced routes by name, so the names must be the ones the routed layer
  # used: keys of the npc positions, taken before the millimetre conversion.
  n_nodes <- nrow(x$nodes)
  node_input <- data.frame(
    name = routed_position_keys(x$nodes$x, x$nodes$y),
    x = mm_x(x$nodes$x),
    y = mm_y(x$nodes$y),
    radius = pmax(node_radius_mm(x$nodes$node_size), label_min_node_radius),
    outline = as.numeric(x$nodes$node_outline %||% rep(NA_real_, n_nodes)),
    square = as.logical(x$nodes$node_square %||% rep(FALSE, n_nodes)),
    gap = as.numeric(x$nodes$node_gap %||% rep(NA_real_, n_nodes)),
    stringsAsFactors = FALSE
  )
  n_edges <- nrow(x$edges)
  edges_mm <- data.frame(
    edge_id = x$edges$edge_id,
    x = mm_x(x$edges$x),
    y = mm_y(x$edges$y),
    cap_fins = x$edges$cap_fins %||% rep(par$edge_cap, n_edges),
    cap_head = x$edges$cap_head %||% rep(par$edge_cap, n_edges),
    square_fins = x$edges$square_fins %||% rep(FALSE, n_edges),
    square_head = x$edges$square_head %||% rep(FALSE, n_edges),
    stringsAsFactors = FALSE
  )
  # An arc is bent on the page, so it reaches the grob as the two ends of its
  # chord and the curvature it is drawn at, and it is traced here, in the
  # millimetres it is bent in.
  curved <- trace_curved_obstacles(edges_mm, x$edges)
  edges_mm <- route_label_obstacles(
    curved$edges,
    curved$spec,
    node_input,
    par,
    c(0, 0, panel_width, panel_height)
  )
  # an edge that meets a square node is cut where its traced path, now in
  # millimetres, crosses the square its drawn tip lies on
  edges_mm <- label_square_caps(edges_mm, node_input)
  edge_input <- label_ink(edges_mm, par$edge_cap)

  # The engine works inside the panel inset by half a node radius, so a box
  # that slides back from the border stops short of it; a panel too small
  # for that inset keeps at least half of its extent.
  node_radius <- max(node_radius_mm(par$node_size), label_min_node_radius)
  inset <- min(
    label_inset_radii * node_radius,
    0.25 * min(panel_width, panel_height)
  )
  bounds <- c(inset, inset, panel_width - inset, panel_height - inset)

  stats <- new.env(parent = emptyenv())
  placed <- place_dag_labels(
    label_input,
    node_input,
    edge_input,
    bounds = bounds,
    gap = par$gap,
    reach = label_reach_radii * node_radius,
    leader = par$min.segment.length,
    stats = stats
  )
  x$work <- c(work = stats$work, budget = stats$budget)
  x$budget_reached <- stats$budget_reached

  placed_boxes <- data.frame(
    xmin = placed$x - widths / 2,
    ymin = placed$y - heights / 2,
    xmax = placed$x + widths / 2,
    ymax = placed$y + heights / 2
  )
  radius <- nearest_node_radius(label_input$x, label_input$y, node_input)
  # the leaders as they are drawn, so a leader through another node or under
  # another label counts against its label like a box on the drawing does
  leaders <- label_leader_segments(
    placed_boxes,
    label_input$x,
    label_input$y,
    radius,
    par$min.segment.length
  )
  leaders$node <- if (n_nodes > 0) {
    nearest_node_index(label_input$x, label_input$y, node_input)
  } else {
    rep(NA_integer_, n)
  }
  overlaps <- label_box_overlap_counts(
    placed_boxes,
    node_input,
    edge_input,
    bounds,
    leaders
  )
  # `unresolved` is the engine's own result, whatever is drawn afterwards.
  # Dropping is post hoc: the labels over the allowance are left out of the
  # picture, and the engine is not run again without them, so the labels that
  # stay are where they were.
  x$unresolved <- as.character(labels$label[overlaps > 0])
  drop <- overlaps > (par$max.overlaps %||% Inf)
  x$dropped <- as.character(labels$label[drop])
  report_unresolved_labels(x)

  leader_grobs <- list()
  boxes <- list()
  texts <- list()
  for (i in seq_len(n)) {
    if (drop[i]) {
      next
    }
    center_x <- placed$x[i]
    center_y <- placed$y[i]
    box <- c(
      xmin = center_x - widths[i] / 2,
      ymin = center_y - heights[i] / 2,
      xmax = center_x + widths[i] / 2,
      ymax = center_y + heights[i] / 2
    )

    leader <- label_leader_grob(
      box,
      label_input$x[i],
      label_input$y[i],
      radius[i],
      par$min.segment.length,
      par$segment.colour,
      par$segment.size
    )
    if (!is.null(leader)) {
      leader_grobs[[length(leader_grobs) + 1]] <- leader
    }

    if (par$boxed) {
      border <- if (is.na(par$label.size)) {
        list(col = NA, lwd = 0)
      } else {
        list(
          col = ggplot2::alpha(labels$colour[i], labels$alpha[i]),
          lwd = par$label.size * ggplot2::.pt
        )
      }
      boxes[[length(boxes) + 1]] <- grid::roundrectGrob(
        x = grid::unit(center_x, "mm"),
        y = grid::unit(center_y, "mm"),
        width = grid::unit(widths[i], "mm"),
        height = grid::unit(heights[i], "mm"),
        r = as_unit(par$label.r, "lines"),
        gp = grid::gpar(
          fill = ggplot2::fill_alpha(labels$fill[i], labels$alpha[i]),
          col = border$col,
          lwd = border$lwd
        )
      )
    }

    texts[[length(texts) + 1]] <- grid::textGrob(
      drawn_text[i],
      x = grid::unit(center_x, "mm"),
      y = grid::unit(center_y, "mm"),
      gp = label_gp(i)
    )
  }

  grid::setChildren(x, do.call(grid::gList, c(leader_grobs, boxes, texts)))
}

#' Trace every edge drawn as an arc along that arc, in millimeters
#'
#' A ggarrow curve layer bends its edges with `grid::curveGrob()`, which works
#' in device units, so how far one bows away from its chord is a property of
#' the drawn page rather than of the data. Such an edge reaches the label grob
#' as the two ends of its chord and the curvature it is drawn at, and this
#' traces it here, where the panel's millimeters are known. That holds however
#' the layer came by the curvature, one it carries for the whole of itself or
#' the `edge_curvature` aesthetic read edge by edge, because the same grob
#' draws both. Edges that carry no curvature, including the routed ones whose
#' whole path the router decides, are returned untouched.
#'
#' @param edges Traced obstacle points in millimeters: `edge_id`, `x`, `y`,
#'   and optionally the caps `cap_fins` and `cap_head` and the square flags
#'   `square_fins` and `square_head`, which an arc keeps.
#' @param spec The routing columns of the same rows, as the stat carried them,
#'   one row per row of `edges`.
#' @param n Number of points each arc is traced with.
#' @return A list of `edges` and `spec`, each with every curved edge's rows
#'   replaced by the points of its arc, and still aligned row for row.
#' @noRd
trace_curved_obstacles <- function(edges, spec, n = routed_fixed_path_n) {
  curvature <- spec_column(spec, "curvature", NA_real_)
  curved <- !is.na(curvature)
  if (!any(curved)) {
    return(list(edges = edges, spec = spec))
  }

  # The ends of the traced points are the ends of the chord, whether the edge
  # arrived as its two endpoints or as a path between them.
  caps <- intersect(label_cap_columns, names(edges))
  ids <- unique(edges$edge_id[curved])
  first <- match(ids, edges$edge_id)
  last <- length(edges$edge_id) - match(ids, rev(edges$edge_id)) + 1L

  arcs <- lapply(seq_along(ids), function(i) {
    path <- sample_curved_edge(
      edges$x[[first[[i]]]],
      edges$y[[first[[i]]]],
      edges$x[[last[[i]]]],
      edges$y[[last[[i]]]],
      curvature = curvature[[first[[i]]]],
      n = n
    )
    arc <- data.frame(
      edge_id = ids[[i]],
      x = path$x,
      y = path$y,
      stringsAsFactors = FALSE
    )
    for (column in caps) {
      arc[[column]] <- edges[[column]][[first[[i]]]]
    }
    arc
  })

  list(
    edges = rbind(
      edges[!curved, c("edge_id", "x", "y", caps), drop = FALSE],
      do.call(rbind, arcs)
    ),
    spec = rbind(
      spec[!curved, , drop = FALSE],
      spec[rep(first, each = n), , drop = FALSE]
    )
  )
}

#' Rebuild the drawn path of every routed edge, in millimeters
#'
#' A routed edge reaches the label grob as the two endpoints of its chord and
#' the spec the layer routes it with, because where it goes is decided in
#' millimeters at draw time. This calls the same pure router the arrows are
#' drawn with, on the same node discs, panel bounds, cap, and options, and
#' keeps each path at the router's own sampling, so a long axis-aligned run
#' stays an obstacle along its whole length. Edges no routed layer draws are
#' returned untouched. Every row carries the arc length the arrow layer cuts
#' from its edge's start (`cap_fins`) and end (`cap_head`): the cap the edge
#' already carries or, without one, the single cap, moved by the amount the
#' router moved the cap of the node at that end when it reports a resect for
#' the edge's ports, so that `label_ink()` hides exactly the head each edge
#' draws. A cap at a square node stays the half side of the square, flagged
#' in `square_fins` and `square_head`, for `label_square_caps()` to cut.
#'
#' @param edges Traced obstacle points in millimeters: `edge_id`, `x`, `y`,
#'   and optionally the caps `cap_fins` and `cap_head` and the flags
#'   `square_fins` and `square_head`.
#' @param spec The routing columns of the same rows, as the stat carried them,
#'   including `route_follow_head` and `route_follow_fins`, whether the heads
#'   and the fins of the routed layer that draws the edge follow the nodes.
#' @param nodes Node centers in millimeters with their `radius`, the `name`
#'   each node is routed under by the routed layer (the position key of its
#'   npc coordinates), and the `outline`, `square`, and `gap` the routed layer
#'   knows each drawn node by, `NA` where it knows none.
#' @param par The gTree parameters, carrying `node_size` and `edge_cap`.
#' @param bounds The panel in millimeters, `c(xmin, ymin, xmax, ymax)`.
#' @return `edges`, with each routed edge's two rows replaced by its path and
#'   the columns `cap_head`, `cap_fins`, `square_head`, and `square_fins`
#'   added.
#' @noRd
route_label_obstacles <- function(edges, spec, nodes, par, bounds) {
  tagged <- !is.na(spec$route_style)
  if (!any(tagged)) {
    return(edges)
  }
  fixed <- !is.na(spec$route_fixed) & spec$route_fixed

  # One row per edge, from the first and last of the points it was traced
  # with. A routed edge is traced as its chord, so those two points are the
  # node centres; an edge the user pinned is traced as the path it is drawn
  # along, whose ends are the same centres.
  chord_rows <- function(mask) {
    if (!any(mask)) {
      return(NULL)
    }
    ids <- unique(edges$edge_id[mask])
    first <- match(ids, edges$edge_id)
    last <- length(edges$edge_id) - match(ids, rev(edges$edge_id)) + 1L
    rows <- data.frame(
      edge_id = ids,
      x = edges$x[first],
      y = edges$y[first],
      xend = edges$x[last],
      yend = edges$y[last],
      style = spec$route_style[first],
      layer_axis = spec$route_layer_axis[first],
      node_size = spec_column(spec, "route_node_size", NA_real_)[first],
      cap = spec$route_cap[first],
      follow_head = spec_column(spec, "route_follow_head", NA)[first] %in% TRUE,
      follow_fins = spec_column(spec, "route_follow_fins", NA)[first] %in% TRUE,
      layer = spec_column(spec, "route_layer", NA_integer_)[first],
      scene = spec_column(spec, "route_scene", NA_integer_)[first],
      curvature = spec$curvature[first],
      cap_head = (edges$cap_head %||% rep(par$edge_cap, nrow(edges)))[first],
      cap_fins = (edges$cap_fins %||% rep(par$edge_cap, nrow(edges)))[first],
      square_head = (edges$square_head %||% logical(nrow(edges)))[first],
      square_fins = (edges$square_fins %||% logical(nrow(edges)))[first],
      stringsAsFactors = FALSE
    )
    # the routing options travel as one object, so the label engine and the
    # arrow grob cannot read a partial specification differently, and so do
    # the ornaments the layer draws
    rows$route_options <- spec_column(spec, "route_options", list(NULL))[first]
    rows$route_ornaments <- spec_column(
      spec,
      "route_ornaments",
      list(NULL)
    )[first]
    rows
  }

  chords <- chord_rows(tagged)
  pinned <- chord_rows(fixed)

  # The router breaks ties between equally priced routes by node name, so
  # the nodes carry the names the routed layer routed with; an endpoint is
  # matched to its node by position, whichever layer measured it. Names the
  # caller does not have are names the router could break a tie the other way
  # on, so there is nothing sensible to invent here.
  if (is.null(nodes$name)) {
    abort(
      c(
        "{.arg nodes} must carry a {.code name} column.",
        "i" = "The label grob names its nodes by their npc position so the router ties break as the drawn layer's do."
      ),
      error_class = "ggdag_type_error"
    )
  }
  # the discs and caps are the ones the routed layers route with, so the
  # router draws the same paths here. Each scene is routed as its routed
  # layers route it: the largest cap among its layers stands for a node whose
  # shape is not known, and for every node where no layer's heads follow the
  # nodes, and a node that stops the edges following it stops them no nearer
  # than the largest cap of the layers whose heads are fixed
  outline <- nodes$outline %||% rep(NA_real_, nrow(nodes))
  square <- nodes$square %||% rep(FALSE, nrow(nodes))
  gap <- (nodes$gap %||% rep(NA_real_, nrow(nodes)))[1] %||% node_edge_gap_mm
  # a scene whose layers route with a node size of their own clears a node
  # it does not know the shape of by the disc of that size, as the routed
  # grobs do, and a scene with none by each node's own
  router_nodes_for <- function(cap, follow, fixed_cap, radius) {
    geometry <- router_node_geometry(
      outline,
      square,
      gap,
      if (is.na(radius)) nodes$radius else radius,
      cap,
      follow = follow,
      fixed_cap = fixed_cap
    )
    data.frame(
      name = nodes$name,
      x = nodes$x,
      y = nodes$y,
      r = geometry$r,
      face = geometry$face,
      cap = geometry$cap,
      square = geometry$square,
      stringsAsFactors = FALSE
    )
  }
  nearest <- function(px, py) {
    vapply(
      seq_along(px),
      function(i) {
        distance <- (nodes$x - px[[i]])^2 + (nodes$y - py[[i]])^2
        nodes$name[[which.min(distance)]]
      },
      character(1)
    )
  }
  name_ends <- function(edge) {
    if (is.null(edge)) {
      return(edge)
    }
    edge$from <- nearest(edge$x, edge$y)
    edge$to <- nearest(edge$xend, edge$yend)
    edge
  }
  chords <- name_ends(chords)
  pinned <- name_ends(pinned)

  # An edge the user curved is drawn as that arc, sampled in millimetres by
  # the drawn grob, and an explicit zero is drawn as the chord. Neither is
  # rerouted, but the router prices every detour against them, so it is
  # shown them exactly as the drawn grob shows them.
  pinned_input <- NULL
  if (!is.null(pinned)) {
    pinned_input <- data.frame(
      from = pinned$from,
      to = pinned$to,
      curvature = pinned$curvature,
      stringsAsFactors = FALSE
    )
    pinned_input$fixed_path <- lapply(seq_len(nrow(pinned)), function(i) {
      if (pinned$curvature[[i]] == 0) {
        return(NULL)
      }
      sample_curved_edge(
        pinned$x[[i]],
        pinned$y[[i]],
        pinned$xend[[i]],
        pinned$yend[[i]],
        curvature = pinned$curvature[[i]],
        n = routed_fixed_path_n
      )
    })
  }

  # The routed grobs route one scene per routed layer, but orthogonal layers
  # with the same settings share one: each routes the edges of every layer of
  # the scene as the layer that draws them does, and draws its own, so the
  # scene is routed once. The scene of a panel holds the edges of more than
  # one layer only when another layer draws edges of it in that panel, and
  # then its arrivals take rows of their own, and its stubs hold the farthest
  # reach of those layers' ornaments. An edge a layer pins to its arc counts
  # as that layer's edge of the scene as much as an edge it routes does, so a
  # layer whose every edge in the panel is pinned is one of its layers too.
  paths <- vector("list", nrow(chords))
  cap_head <- chords$cap_head
  cap_fins <- chords$cap_fins
  ornament_keys <- route_ornaments_keys(chords)
  settings_key <- paste(
    chords$style,
    chords$layer_axis,
    chords$cap,
    chords$follow_head,
    route_options_keys(chords),
    ornament_keys,
    sep = "\r"
  )
  # an edge whose layer is not known is routed with the edges routed alike
  scene <- ifelse(
    is.na(chords$scene),
    paste("settings", settings_key, sep = "\r"),
    paste("scene", chords$scene, sep = "\r")
  )
  layer <- ifelse(is.na(chords$layer), 0L, chords$layer)
  caps <- ifelse(is.na(chords$cap), par$edge_cap, chords$cap)
  pinned_scene <- character()
  pinned_layer <- integer()
  pinned_caps <- numeric()
  pinned_ornament_keys <- character()
  if (!is.null(pinned)) {
    pinned_scene <- ifelse(
      is.na(pinned$scene),
      NA_character_,
      paste("scene", pinned$scene, sep = "\r")
    )
    pinned_layer <- ifelse(is.na(pinned$layer), 0L, pinned$layer)
    pinned_caps <- ifelse(is.na(pinned$cap), par$edge_cap, pinned$cap)
    pinned_ornament_keys <- route_ornaments_keys(pinned)
  }
  for (in_scene in split(seq_len(nrow(chords)), scene)) {
    # the scene's own pinned edges, which name the layers drawing them, and
    # the pinned edges whose layer is not known, which the router is shown
    # in every scene
    own_pinned <- which(pinned_scene %in% scene[[in_scene[[1]]]])
    scene_pinned <- pinned_input
    if (!is.null(pinned_input)) {
      scene_pinned <- pinned_input[
        is.na(pinned_scene) | pinned_scene %in% scene[[in_scene[[1]]]],
        ,
        drop = FALSE
      ]
    }
    scene_layers <- unique(c(layer[in_scene], pinned_layer[own_pinned]))
    narrow_rows <- length(scene_layers) > 1
    edge_input <- data.frame(
      from = chords$from[in_scene],
      to = chords$to[in_scene],
      curvature = NA_real_,
      stringsAsFactors = FALSE
    )
    # the router's chord fallback reads how the arrow layer cuts back each
    # end, which a layer says only of a scene it draws alone, and of no edge
    # it pins, as the layer does; where several layers draw the scene, an end
    # no layer of it follows the nodes at is cut by a length, not at the
    # square
    if (!narrow_rows) {
      edge_input$cut_from <- cap_fins[in_scene]
      edge_input$cut_to <- cap_head[in_scene]
      edge_input$cut_square_from <- chords$square_fins[in_scene] %in% TRUE
      edge_input$cut_square_to <- chords$square_head[in_scene] %in% TRUE
    }
    if (!is.null(scene_pinned) && nrow(scene_pinned) > 0) {
      if (!narrow_rows) {
        scene_pinned$cut_from <- NA_real_
        scene_pinned$cut_to <- NA_real_
        scene_pinned$cut_square_from <- NA
        scene_pinned$cut_square_to <- NA
      }
      edge_input$fixed_path <- vector("list", nrow(edge_input))
      edge_input <- rbind(edge_input, scene_pinned)
    }

    settings <- chords[in_scene[[1]], , drop = FALSE]
    scene_radius <- node_radius_mm(settings$node_size)
    radius <- if (is.na(scene_radius)) {
      node_radius_mm(par$node_size)
    } else {
      scene_radius
    }
    follow <- c(chords$follow_head[in_scene], pinned$follow_head[own_pinned])
    if (narrow_rows) {
      follow_fins <- c(
        chords$follow_fins[in_scene],
        pinned$follow_fins[own_pinned]
      )
      if (!any(follow)) {
        edge_input$cut_square_to <- FALSE
      }
      if (!any(follow_fins)) {
        edge_input$cut_square_from <- FALSE
      }
    }
    scene_caps <- c(caps[in_scene], pinned_caps[own_pinned])
    cap <- max(scene_caps)
    router_nodes <- router_nodes_for(
      cap,
      follow = any(follow),
      fixed_cap = if (all(follow)) NULL else max(scene_caps[!follow]),
      radius = scene_radius
    )
    ornaments <- c(
      chords$route_ornaments[in_scene],
      pinned$route_ornaments[own_pinned]
    )
    keys <- c(ornament_keys[in_scene], pinned_ornament_keys[own_pinned])
    reach <- routed_scene_reaches(ornaments[!duplicated(keys)])
    routed <- route_edges_mm(
      nodes = router_nodes,
      edges = edge_input,
      bounds = bounds,
      cap = cap,
      mode = settings$style,
      opts = route_opts_from(
        settings$route_options[[1]],
        radius,
        layer_axis = if (is.na(settings$layer_axis)) {
          "auto"
        } else {
          settings$layer_axis
        },
        head_reach = reach$head,
        fins_reach = reach$fins,
        narrow_rows = narrow_rows
      )
    )
    at <- seq_along(in_scene)
    paths[in_scene] <- routed$paths[at]
    # the arrow layer moves each routed end's cut by the amount the router
    # moved the cap of the node there for its port, where the router
    # reports a resect
    if (!is.null(routed$meta$resect_head)) {
      node_head <- router_nodes$cap[match(
        chords$to[in_scene],
        router_nodes$name
      )]
      node_fins <- router_nodes$cap[match(
        chords$from[in_scene],
        router_nodes$name
      )]
      cap_head[in_scene] <- cap_head[in_scene] +
        routed$meta$resect_head[at] -
        node_head
      cap_fins[in_scene] <- cap_fins[in_scene] +
        routed$meta$resect_fins[at] -
        node_fins
    }
  }

  # The router's path is the drawn path, point for point; `label_ink()`
  # resamples it with every other edge before placement.
  routed_rows <- do.call(
    rbind,
    lapply(seq_len(nrow(chords)), function(i) {
      data.frame(
        edge_id = chords$edge_id[[i]],
        x = paths[[i]]$x,
        y = paths[[i]]$y,
        cap_head = cap_head[[i]],
        cap_fins = cap_fins[[i]],
        square_head = chords$square_head[[i]],
        square_fins = chords$square_fins[[i]],
        stringsAsFactors = FALSE
      )
    })
  )

  untouched <- edges[!tagged, c("edge_id", "x", "y"), drop = FALSE]
  untouched$cap_head <- edges$cap_head[!tagged] %||%
    rep(par$edge_cap, nrow(untouched))
  untouched$cap_fins <- edges$cap_fins[!tagged] %||%
    rep(par$edge_cap, nrow(untouched))
  untouched$square_head <- edges$square_head[!tagged] %||%
    logical(nrow(untouched))
  untouched$square_fins <- edges$square_fins[!tagged] %||%
    logical(nrow(untouched))
  rbind(untouched, routed_rows)
}

# The cap columns a traced edge carries with it: the millimetres cut from its
# start and its end, and whether each is the half side of a square.
label_cap_columns <- c("cap_fins", "cap_head", "square_fins", "square_head")

#' Cut the traced edges that meet square nodes where they cross the square
#'
#' A cap at a square node reaches the grob as the half side of the square the
#' drawn tip lies on, because where the path crosses that square depends on
#' the angle it arrives at, which is known only here, in millimeters. Each
#' flagged end is turned into the straight-line cut `label_ink()` makes,
#' measured from the end of the traced path, about the center of the node at
#' that end: the node nearest the path's end among `nodes`, which is the end
#' itself for a path drawn to the center.
#'
#' @param edges Traced obstacle points in millimeters with the columns of
#'   `label_cap_columns`.
#' @param nodes Node centers in millimeters.
#' @return `edges`, with every flagged cap cut and its flag cleared.
#' @noRd
label_square_caps <- function(edges, nodes) {
  square <- edges$square_fins %in% TRUE | edges$square_head %in% TRUE
  if (!any(square)) {
    return(edges)
  }
  centre_at <- function(px, py) {
    if (nrow(nodes) == 0) {
      return(c(px, py))
    }
    nearest <- which.min((nodes$x - px)^2 + (nodes$y - py)^2)
    c(nodes$x[[nearest]], nodes$y[[nearest]])
  }

  ids <- unique(edges$edge_id[square])
  for (id in ids) {
    rows <- which(edges$edge_id == id)
    x <- edges$x[rows]
    y <- edges$y[rows]
    n <- length(rows)
    if (edges$square_head[[rows[[1]]]] %in% TRUE) {
      centre <- centre_at(x[[n]], y[[n]])
      edges$cap_head[rows] <- square_end_resect(
        x,
        y,
        centre[[1]],
        centre[[2]],
        edges$cap_head[[rows[[1]]]]
      )
    }
    if (edges$square_fins[[rows[[1]]]] %in% TRUE) {
      centre <- centre_at(x[[1]], y[[1]])
      edges$cap_fins[rows] <- square_end_resect(
        rev(x),
        rev(y),
        centre[[1]],
        centre[[2]],
        edges$cap_fins[[rows[[1]]]]
      )
    }
  }
  edges$square_head <- rep(FALSE, nrow(edges))
  edges$square_fins <- rep(FALSE, nrow(edges))
  edges
}

#' Leader line from a node disc to its label box
#'
#' A label pushed past `min_segment_length` millimeters from its node's disc
#' gets a line from the disc edge to the nearest point of the box, so the
#' reader can tell whose label it is. A closer label, or one overlapping its
#' node, gets none.
#'
#' @param box Named numeric with `xmin`, `ymin`, `xmax`, `ymax`, in mm.
#' @param node_x,node_y Node center in mm.
#' @param radius Node disc radius in mm.
#' @param min_segment_length Distance from the disc past which a leader is
#'   drawn, in mm.
#' @param colour,size Leader line color and linewidth.
#' @return A segments grob, or `NULL` when no leader is needed.
#' @noRd
label_leader_grob <- function(
  box,
  node_x,
  node_y,
  radius,
  min_segment_length,
  colour,
  size
) {
  segment <- label_leader_segments(
    data.frame(
      xmin = box[["xmin"]],
      ymin = box[["ymin"]],
      xmax = box[["xmax"]],
      ymax = box[["ymax"]]
    ),
    node_x,
    node_y,
    radius,
    min_segment_length
  )
  if (is.na(segment$x0)) {
    return(NULL)
  }

  grid::segmentsGrob(
    x0 = grid::unit(segment$x0, "mm"),
    y0 = grid::unit(segment$y0, "mm"),
    x1 = grid::unit(segment$x1, "mm"),
    y1 = grid::unit(segment$y1, "mm"),
    gp = grid::gpar(col = colour, lwd = size * ggplot2::.pt)
  )
}

#' Leader segments from node discs to their label boxes
#'
#' The segment `label_leader_grob()` draws for each box: from the disc edge
#' to the nearest point of the box, for a box more than
#' `min_segment_length` mm beyond its disc.
#'
#' @param boxes Data frame with columns `xmin`, `ymin`, `xmax`, `ymax`.
#' @param node_x,node_y Node centers in mm, one per box.
#' @param radius Node disc radii in mm, one per box.
#' @param min_segment_length Distance from the disc past which a leader is
#'   drawn, in mm.
#' @return A data frame with columns `x0`, `y0`, `x1`, `y1`, one row per box,
#'   `NA` for a box drawn without a leader.
#' @noRd
label_leader_segments <- function(
  boxes,
  node_x,
  node_y,
  radius,
  min_segment_length
) {
  n <- nrow(boxes)
  segments <- data.frame(
    x0 = rep(NA_real_, n),
    y0 = rep(NA_real_, n),
    x1 = rep(NA_real_, n),
    y1 = rep(NA_real_, n)
  )
  if (n == 0) {
    return(segments)
  }
  clearance <- rect_point_dist(
    boxes$xmin,
    boxes$ymin,
    boxes$xmax,
    boxes$ymax,
    node_x,
    node_y
  ) -
    radius
  near_x <- pmin(pmax(node_x, boxes$xmin), boxes$xmax)
  near_y <- pmin(pmax(node_y, boxes$ymin), boxes$ymax)
  dx <- near_x - node_x
  dy <- near_y - node_y
  length <- sqrt(dx^2 + dy^2)
  drawn <- clearance > min_segment_length & length > radius
  if (!any(drawn)) {
    return(segments)
  }

  segments$x0[drawn] <- node_x[drawn] +
    radius[drawn] * dx[drawn] / length[drawn]
  segments$y0[drawn] <- node_y[drawn] +
    radius[drawn] * dy[drawn] / length[drawn]
  segments$x1[drawn] <- near_x[drawn]
  segments$y1[drawn] <- near_y[drawn]
  segments
}

# The ink model the labels are placed against, in mm. The panel is inset by
# this many node radii on every side, a label sits within this many radii of
# its disc whenever it can, and every drawn path is resampled at this spacing
# once the cap has been cut from both of its ends.
label_inset_radii <- 0.5
label_reach_radii <- 1.5
label_ink_spacing <- 0.5

# The radius in mm a node is modelled with when it is drawn smaller, as a
# point layer at `size = 0` draws it: the engine places every label around a
# disc, and a node too small to see is still the point its label belongs to.
# The panel inset and the reach are measured in node radii, so they are
# floored at the same radius.
label_min_node_radius <- 1

#' The drawn edges as the ink the reader sees
#'
#' Turns the traced edge polylines into the obstacle points the engine is
#' scored against. A traced polyline with no bend is collapsed to its chord,
#' which is the path the straight engine draws; every path is then resampled
#' every `spacing` mm, segment by segment, and the points within the resect
#' of either end are dropped, because that is where the arrow layer cuts the
#' path to make room for the node and its arrowhead. The resect is the
#' edge's own `cap_fins` at its start and `cap_head` at its end when the
#' edges carry those columns, and `cap` at both ends otherwise. What remains
#' is the part of each edge actually on the page, with its last
#' `label_arrow_zone` mm carrying the drawn head. An edge shorter than its
#' two resects together disappears entirely.
#'
#' @param edges Data frame with columns `edge_id`, `x`, and `y`, in mm, and
#'   optionally `cap_head` and `cap_fins`, constant within an edge.
#' @param cap Length in mm cut from each end of an edge that carries no
#'   resect of its own.
#' @param spacing Resampling spacing in mm.
#' @return A data frame with columns `edge_id`, `x`, and `y`.
#' @noRd
label_ink <- function(edges, cap, spacing = label_ink_spacing) {
  empty <- edges[0, c("edge_id", "x", "y"), drop = FALSE]
  if (nrow(edges) == 0) {
    return(empty)
  }
  cap_head <- edges$cap_head %||% rep(cap, nrow(edges))
  cap_fins <- edges$cap_fins %||% rep(cap, nrow(edges))

  pieces <- lapply(
    split(
      seq_len(nrow(edges)),
      factor(edges$edge_id, levels = unique(edges$edge_id))
    ),
    function(rows) {
      path <- polyline_chord(edges$x[rows], edges$y[rows])
      dense <- densify_polyline(path$x, path$y, spacing)
      n <- length(dense$x)
      from_start <- sqrt(
        (dense$x - dense$x[[1]])^2 + (dense$y - dense$y[[1]])^2
      )
      from_end <- sqrt(
        (dense$x - dense$x[[n]])^2 + (dense$y - dense$y[[n]])^2
      )
      keep <- from_start > cap_fins[[rows[[1]]]] &
        from_end > cap_head[[rows[[1]]]]
      if (sum(keep) < 2) {
        return(NULL)
      }
      data.frame(
        edge_id = edges$edge_id[rows[[1]]],
        x = dense$x[keep],
        y = dense$y[keep],
        stringsAsFactors = FALSE
      )
    }
  )
  pieces <- pieces[!vapply(pieces, is.null, logical(1))]
  if (length(pieces) == 0) {
    return(empty)
  }

  do.call(rbind, pieces)
}

#' Collapse a straight polyline to its two endpoints
#'
#' A traced straight edge arrives as many points along one line; the drawn
#' chord is the same line, and resampling the two gives the same points only
#' when they share their vertices.
#'
#' @param px,py Ordered polyline coordinates.
#' @return A list with `x` and `y`: the endpoints when every point lies on
#'   the chord between them, the polyline itself otherwise.
#' @noRd
polyline_chord <- function(px, py) {
  n <- length(px)
  if (n <= 2) {
    return(list(x = px, y = py))
  }
  off_chord <- dist_to_edge(px, py, px[[1]], py[[1]], px[[n]], py[[n]])
  if (max(off_chord) <= 1e-6) {
    return(list(x = px[c(1L, n)], y = py[c(1L, n)]))
  }
  list(x = px, y = py)
}

#' Resample a polyline every `spacing` along each segment
#'
#' Each segment is split into as many equal steps as it takes to keep the
#' spacing at or below `spacing`, so a path a box sits beside is caught by a
#' point beside it. The first point and every vertex are kept.
#'
#' @param px,py Ordered polyline coordinates.
#' @param spacing Maximum spacing between consecutive points.
#' @return A list with the resampled `x` and `y`.
#' @noRd
densify_polyline <- function(px, py, spacing) {
  dx <- diff(px)
  dy <- diff(py)
  steps <- pmax(1, ceiling(sqrt(dx^2 + dy^2) / spacing))
  segment <- rep(seq_along(steps), steps)
  fraction <- sequence(steps) / steps[segment]
  list(
    x = c(px[[1]], px[segment] + fraction * dx[segment]),
    y = c(py[[1]], py[segment] + fraction * dy[segment])
  )
}

#' Automatically placed node labels
#'
#' `geom_dag_label_auto()` and `geom_dag_text_auto()` label the nodes of a
#' DAG with deterministic, draw-time placement: each label is measured on the
#' device the plot is drawn on and then placed so that label boxes avoid node
#' discs, drawn edges, arrowheads, one another, and the panel edge. Among
#' positions that avoid those obstacles, the placement prefers spots close to
#' the label's own node and clear of other nodes' discs, so each label reads
#' as belonging to its node. Unlike
#' [geom_dag_label_repel()], no simulation and no random numbers are
#' involved, so the same plot drawn on the same device at the same size
#' always places its labels the same way. The boxes are measured with the
#' device's font metrics, so a device whose fonts measure differently can
#' place them differently.
#' `geom_dag_label_auto()` draws each label in a white rounded box with a
#' thin border in the text color, as [geom_dag_label_repel()] does.
#' `geom_dag_label_auto2()` draws the same box without a border, as
#' [geom_dag_label_repel2()] does, and places its labels exactly where
#' `geom_dag_label_auto()` places them. `geom_dag_text_auto()` draws the text
#' alone.
#'
#' Like the repel geoms, these layers read the rest of the plot they are
#' added to: the node size comes from the plot's [geom_dag_point()] or
#' [geom_dag_node()] layer, and edges are traced along the paths the plot's
#' edge layers draw, including the arc of [geom_dag_edges_arc()] and the
#' per-edge curvature drawn by the ggarrow engine (see [curve_edge()]).
#'
#' The text comes from the `label` aesthetic. When neither the layer nor the
#' plot maps one, these geoms draw the labels the DAG carries, and fall back
#' to the node names when it carries none. Mapping `label` yourself, on the
#' layer or on the plot, overrides both.
#'
#' @section Placement rules:
#' The placement works in the millimeters of the device, so the same plot
#' places its labels the same way at every size that has the same room. A
#' label box is admissible when it clears every node disc, comes no closer
#' than 1 mm to a drawn edge and 2 mm to the last 5 mm of one (where the
#' arrowhead is), overlaps no other label box, and stays inside the panel by
#' half a node radius, so no box is set down on the panel border. A node
#' drawn as a square, such as an adjusted node in [ggdag_adjustment_set()],
#' is cleared as the square, corners included. A node drawn with a radius
#' under 1 mm, as one of `size = 0` is, is cleared as a disc of 1 mm, and
#' every distance here given in node radii is then measured in radii of 1 mm.
#' Among admissible boxes, a label sits within one and a half node radii of
#' its own disc whenever such a spot exists, preferring the nearer and the
#' anchor order NE, NW, SE, SW, N, S, E, W, and drifting away from other
#' nodes' discs. A label also stays its own node's: a box nearer another
#' node's disc than its own pays for the difference, and a box that would
#' be drawn without a leader beside the wrong node gives way to a spot
#' beside its own node even when that spot needs a leader. A leader line is
#' a fallback: a label is placed further than `min.segment.length` from its
#' disc, and drawn with a leader from the disc to the box, only when no
#' admissible spot within that distance exists. A label with no admissible
#' spot within one and a half node radii searches a fine grid around its
#' own node before it goes farther, and a leader is priced by its length
#' and by every edge or disc it crosses, so a longer leader over open space
#' beats a shorter one across the ink. A leader that would run through
#' another node or under another label's box makes the label read as the
#' wrong node's, so such a spot is taken only when the label has no
#' admissible spot whose leader crosses nothing, and the label is then
#' reported as unresolved. A label whose every clear spot lies more than
#' seven and a half node radii from its disc sits on the drawn
#' edges near its node instead: a box that covers only the mid-run of edges,
#' never a node disc, an arrowhead, another label, or the panel border, is
#' admissible below every clear spot within that distance and above every
#' clear spot beyond it, and among such boxes the one covering the least ink
#' and nearest its node wins, with a leader if it is past
#' `min.segment.length`. Such a label is still reported as unresolved. When
#' no admissible box exists at all, the label is drawn at the least-bad
#' position, and one that would cover a node or spill the panel there is
#' moved to its best spot that does neither, over an edge or another
#' unplaced label if need be, as long as that spot leaves every placed
#' label as it is: on no placed box, near no placed label's leader, and
#' with its own leader crossing no placed box. It stays where it is when it
#' has no such spot. Either way its text is recorded in the `unresolved`
#' field of the drawn `dag_labels_auto` grob tree (`character(0)` when
#' every box is clear), so a plot too crowded for its labels can be detected
#' after drawing. Such a plot also warns, naming the labels, once each time it is
#' printed: redrawing the grobs of a plot that has already warned, as a
#' resized device window does, stays quiet. `max.overlaps`
#' leaves them out of the picture instead of drawing them on the ink, and
#' `wrap` gives a long label a smaller box to find room for.
#'
#' The search has a work budget, counted in the geometric comparisons it
#' makes, so it costs the same and places the same way on every run. The
#' budget has a floor that the canonical DAGs, the labeled quick plots, and
#' the scenes the package pins use a quarter of at most. Random DAGs of up to
#' 50 nodes drawn at 7 x 5 inches stay under it too, but some come close: one
#' of 50 nodes needs 90 percent of it. At that size a dense plot reaches it
#' from about 50 to 80 labels, as a dense random DAG of 80 nodes does, which
#' needs a third more. Past about 170 labels the budget grows with their
#' number, up to a cap from about 200 labels that holds the placement of
#' 1000 to a little over the 30-second time limit [geom_dag_label_repel()]
#' sets on its own placement by default. Most plots that reach the
#' budget place some labels elsewhere than an unbounded search would. Once
#' the budget is spent the search stops: a label not yet searched is given its
#' first anchor or the variant of it slid back inside the panel, a label not
#' yet placed takes the spot it would take alone, and no further spot is
#' tried. A plot that stops this way and leaves labels unresolved says so in
#' its warning, which then suggests fewer or shorter labels, or
#' [geom_dag_label_repel()].
#'
#' @inheritParams geom_dag_arrow
#' @param node_size The size of the plot's nodes, as given to
#'   [geom_dag_point()]. `NULL`, the default, discovers it from the plot.
#' @param n_edge_points Number of points traced along each drawn curved edge
#'   before the trace is resampled every 0.5 mm at draw time; a
#'   straight edge is traced as its chord whatever the value. `NULL`, the
#'   default, uses 20.
#' @param n_node_points Accepted for compatibility with the repel label
#'   geoms; the automatic placement describes each node by its drawn disc, so
#'   this is ignored.
#' @param edge_cap The distance in millimeters that drawn edges stop short of
#'   the center of the node, as in [geom_dag()]; the traced edges are cut
#'   back by it so the ink each label avoids is the ink on the page and its
#'   arrowhead zone ends where the drawn arrowhead does. A number cuts both
#'   ends of every edge by that amount. `NULL`, the default, cuts each end
#'   where the plot's ggraph edges stop when those edges follow the size and
#'   shape of the node at each end, 2 mm beyond it, and otherwise uses the
#'   `ggdag.edge_cap` option or, when that is unset, the cap of a circle node
#'   of the node size the labels are placed around, 8 mm at the default size.
#' @param gap Clearance in millimeters between a node and its label box that
#'   placement prefers, as a single number of at least 0. A box can sit
#'   nearer its node when it has to, for instance when it is slid back inside
#'   the panel, but every position placement admits keeps at least 0.5 mm
#'   from every node. A label with no such position is drawn at its
#'   least-bad spot and named in the warning. That spot covers a node only
#'   when every spot clear of the nodes and inside the panel would disturb a
#'   placed label, or when the work budget (see Placement rules) was spent
#'   before such a spot was looked for.
#' @param label.padding Padding around the label text, as a [grid::unit()].
#' @param label.r Radius of the label box corners, as a [grid::unit()].
#' @param label.size Width of the label box border in millimeters. The border
#'   is drawn in the text color. Defaults to 0.25, and to `NA`, which draws no
#'   border, in `geom_dag_label_auto2()`.
#' @param min.segment.length Distance from the node disc past which a label
#'   gets a leader line back to its node, as a single positive number of
#'   millimeters or a [grid::unit()], which is resolved to millimeters on the
#'   device the plot is drawn on. A label is placed past it only when no
#'   admissible spot within it exists.
#' @param segment.colour,segment.size Color and linewidth of the leader
#'   lines.
#' @param max.overlaps Maximum number of things a label's final box may still
#'   hit and be drawn anyway: the nodes it penetrates, the drawn edges within
#'   the placement margins, the other label boxes it overlaps, the panel
#'   bounds it spills, and the other nodes and label boxes its leader line
#'   runs through. A single number of at least 0. The default, `Inf`, draws
#'   every label. A finite
#'   value leaves out, after placement and without running the engine again,
#'   every label whose box hits more than that many things, so
#'   `max.overlaps = 0` leaves out exactly the labels reported as
#'   `unresolved`. The labels that stay do not move.
#' @param wrap Width in characters to wrap the label text to, through
#'   [base::strwrap()], as a single positive whole number. The wrapped text is
#'   what is measured, placed, and drawn; a word longer than the width is left
#'   whole, and a line break already in the label is kept, with the text on
#'   either side of it wrapped on its own. `NULL`, the default, and `NA` wrap
#'   nothing.
#' @param parse If `TRUE`, each label is parsed into an expression and drawn as
#'   described in [grDevices::plotmath], so `"beta[1]"` draws a beta with the
#'   subscript 1. The expression is what is measured and placed. `wrap` does not
#'   apply to a parsed label, whose line breaks are the expression's own. A
#'   label that parses to several expressions, such as `"alpha\nbeta"`, is drawn
#'   as its first, with a warning; join the parts into one expression,
#'   such as `"atop(alpha, beta)"`, to draw them all.
#' @param box.padding Accepted for compatibility with the repel label geoms
#'   and ignored.
#'
#' @return A layer that can be added to a ggplot.
#'
#' @examples
#' library(ggplot2)
#'
#' dag <- dagify(
#'   y ~ m + x,
#'   m ~ x,
#'   exposure = "x",
#'   outcome = "y",
#'   labels = c(x = "Exposure", m = "Mediator", y = "Outcome")
#' )
#'
#' ggdag(dag, use_labels = TRUE, label_geom = geom_dag_label_auto) +
#'   theme_dag()
#'
#' ggplot(dag, aes_dag()) +
#'   geom_dag_point() +
#'   geom_dag_edges_link() +
#'   geom_dag_text_auto(aes(label = label)) +
#'   theme_dag()
#'
#' @export
#' @rdname label_auto
geom_dag_label_auto <- function(
  mapping = NULL,
  data = NULL,
  position = "identity",
  ...,
  node_size = NULL,
  n_edge_points = NULL,
  n_node_points = NULL,
  edge_cap = NULL,
  gap = 2,
  label.padding = grid::unit(0.25, "lines"),
  label.r = grid::unit(0.15, "lines"),
  label.size = 0.25,
  min.segment.length = 5,
  segment.colour = "grey50",
  segment.size = 0.5,
  max.overlaps = Inf,
  wrap = NULL,
  parse = FALSE,
  box.padding = NULL,
  na.rm = TRUE,
  show.legend = NA,
  inherit.aes = TRUE
) {
  check_label_wrap(wrap, arg = "wrap", allow_na = TRUE)
  check_min_segment_length(min.segment.length)
  check_label_gap(gap)
  check_max_overlaps(max.overlaps)
  check_label_parse(parse)
  dots <- keep_last_named(rlang::list2(...))

  layer <- ggplot2::layer(
    data = data,
    mapping = mapping,
    stat = StatNodesLabelAuto,
    geom = GeomDagLabelAuto,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = rlang::list2(
      na.rm = na.rm,
      node_size = node_size,
      n_edge_points = n_edge_points,
      n_node_points = n_node_points,
      edge_cap = edge_cap,
      gap = gap,
      label.padding = label.padding,
      label.r = label.r,
      label.size = label.size,
      min.segment.length = min.segment.length,
      segment.colour = segment.colour,
      segment.size = segment.size,
      max.overlaps = max.overlaps,
      wrap = wrap,
      parse = parse,
      !!!dots
    )
  )

  dag_layer(
    layer,
    discover = c("node_size", "edge_geometry"),
    default_label = TRUE,
    debug = TRUE
  )
}

geom_dag_label_auto <- dag_node_aware(
  geom_dag_label_auto,
  extra = c("edge_cap", "wrap")
)

#' @export
#' @rdname label_auto
geom_dag_label_auto2 <- function(
  mapping = NULL,
  data = NULL,
  label.size = NA,
  ...
) {
  # the arguments are checked by `geom_dag_label_auto()`, but an error about
  # one names the function the user called
  call <- rlang::current_call()
  rlang::try_fetch(
    geom_dag_label_auto(
      mapping = mapping,
      data = data,
      label.size = label.size,
      ...
    ),
    ggdag_type_error = function(cnd) {
      cnd$call <- call
      stop(cnd)
    }
  )
}

geom_dag_label_auto2 <- dag_node_aware(
  geom_dag_label_auto2,
  extra = c("edge_cap", "wrap")
)

#' @export
#' @rdname label_auto
geom_dag_text_auto <- function(
  mapping = NULL,
  data = NULL,
  position = "identity",
  ...,
  node_size = NULL,
  n_edge_points = NULL,
  n_node_points = NULL,
  edge_cap = NULL,
  gap = 2,
  label.padding = grid::unit(0.25, "lines"),
  min.segment.length = 5,
  segment.colour = "grey50",
  segment.size = 0.5,
  max.overlaps = Inf,
  wrap = NULL,
  parse = FALSE,
  box.padding = NULL,
  na.rm = TRUE,
  show.legend = NA,
  inherit.aes = TRUE
) {
  check_label_wrap(wrap, arg = "wrap", allow_na = TRUE)
  check_min_segment_length(min.segment.length)
  check_label_gap(gap)
  check_max_overlaps(max.overlaps)
  check_label_parse(parse)
  dots <- keep_last_named(rlang::list2(...))

  layer <- ggplot2::layer(
    data = data,
    mapping = mapping,
    stat = StatNodesLabelAuto,
    geom = GeomDagTextAuto,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = rlang::list2(
      na.rm = na.rm,
      node_size = node_size,
      n_edge_points = n_edge_points,
      n_node_points = n_node_points,
      edge_cap = edge_cap,
      gap = gap,
      label.padding = label.padding,
      min.segment.length = min.segment.length,
      segment.colour = segment.colour,
      segment.size = segment.size,
      max.overlaps = max.overlaps,
      wrap = wrap,
      parse = parse,
      !!!dots
    )
  )

  dag_layer(
    layer,
    discover = c("node_size", "edge_geometry"),
    default_label = TRUE,
    debug = TRUE
  )
}

geom_dag_text_auto <- dag_node_aware(
  geom_dag_text_auto,
  extra = c("edge_cap", "wrap")
)

# `geom_dag()` threads `edge_cap` and `wrap` by naming them on the call it
# makes to the label geom, so a wrapper of the documented shape
# `function(...) geom_dag_label_auto(...)` never sees them: they are not
# among the arguments it is handed, and it cannot carry the
# `dag_node_aware()` tag that says it takes them, because that tag is
# internal. They are filled in on the layer the call returns instead, where
# the geom that draws it is known: only the automatic label geoms take them,
# and only a parameter the call left unset is filled in, so a value written
# inside the wrapper wins. A tagged geom already carries both, so this is a
# no-op for a direct call.
fill_auto_label_params <- function(result, edge_cap, wrap) {
  if (inherits(result, "dag_layer")) {
    result$layer <- fill_auto_label_layer(
      .subset2(result, "layer"),
      edge_cap,
      wrap
    )
    return(result)
  }

  if (inherits(result, "ggproto") || !is.list(result)) {
    return(fill_auto_label_layer(result, edge_cap, wrap))
  }

  # a wrapper is free to return several layers, of which one places labels
  lapply(result, fill_auto_label_params, edge_cap = edge_cap, wrap = wrap)
}

fill_auto_label_layer <- function(layer, edge_cap, wrap) {
  if (!inherits(layer, "ggproto")) {
    return(layer)
  }
  if (!inherits(layer$stat, "StatNodesLabelAuto")) {
    return(layer)
  }

  needs_cap <- !is.null(edge_cap) && is.null(layer$geom_params$edge_cap)
  needs_wrap <- !is.null(wrap) && is.null(layer$geom_params$wrap)
  if (!needs_cap && !needs_wrap) {
    return(layer)
  }

  # a layer is an environment, so a layer the wrapper holds on to would
  # otherwise carry this plot's values to the next plot it is added to
  layer <- clone_layer(layer)
  if (needs_cap) {
    layer$geom_params$edge_cap <- edge_cap
  }
  if (needs_wrap) {
    layer$geom_params$wrap <- wrap
  }
  layer
}
