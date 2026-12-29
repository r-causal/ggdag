# The fifteen fields the user-facing routing object exposes: the name the
# user writes, the name the router reads it under, the rule the constructor
# validates it against, the unit the print method names it in, and whether it
# travels to `route_constants()` as an argument, which a field one of the
# router's derivations reads has to. This table is the only place a user field
# is translated into a router constant.
edge_route_option_fields <- list(
  clearance = list(
    router = "m",
    check = "mm",
    unit = "mm",
    constructor_argument = TRUE
  ),
  edge_sep = list(
    router = "sep_e",
    check = "mm",
    unit = "mm",
    constructor_argument = TRUE
  ),
  edge_sep_min = list(
    router = "sep_min",
    check = "mm",
    unit = "mm",
    constructor_argument = TRUE
  ),
  corners = list(
    router = "corners",
    check = "corners",
    unit = "",
    constructor_argument = TRUE
  ),
  corner_radius = list(
    router = "rc",
    check = "corner_radius",
    unit = "mm",
    constructor_argument = FALSE
  ),
  max_bow = list(
    router = "sagitta_max",
    check = "fraction",
    unit = "of the edge's length",
    constructor_argument = TRUE
  ),
  bend_penalty = list(
    router = "bend_penalty",
    check = "price",
    unit = "",
    constructor_argument = TRUE
  ),
  crossing_penalty = list(
    router = "crossing_penalty",
    check = "price",
    unit = "",
    constructor_argument = FALSE
  ),
  crossing_saturation = list(
    router = "crossing_saturation",
    check = "flag",
    unit = "",
    constructor_argument = TRUE
  ),
  congestion_penalty = list(
    router = "congestion_penalty",
    check = "price",
    unit = "",
    constructor_argument = FALSE
  ),
  head_penalty = list(
    router = "head_penalty",
    check = "price",
    unit = "",
    constructor_argument = TRUE
  ),
  tight_penalty = list(
    router = "tight_penalty",
    check = "price",
    unit = "",
    constructor_argument = TRUE
  ),
  parallel_sep = list(
    router = "sep_m",
    check = "mm",
    unit = "mm",
    constructor_argument = FALSE
  ),
  steep_angle = list(
    router = "steep_deg",
    check = "angle",
    unit = "degrees",
    constructor_argument = FALSE
  ),
  tangent_clamp = list(
    router = "tangent_clamp",
    check = "angle",
    unit = "degrees",
    constructor_argument = FALSE
  )
)

# The floor the orthogonal ladder shrinks the corner radius to. A radius
# under it is inert rather than shallow, so the constructor names it.
edge_route_rc_min <- 0.8

#' Options for edge routing
#'
#' `edge_route_options()` collects the settings the edge router uses, for you
#' to pass to [geom_dag()], [ggdag()], or [geom_dag_routed_arrows()], or to
#' set once for every plot with `ggdag_options_set(edge_route_options = ...)`.
#' It is used only when `edge_route` names a routing mode, `"spline"` or
#' `"orthogonal"`.
#'
#' Every field defaults to `NULL`, which uses the router's own value. The five
#' millimeter fields and `tight_penalty` are worked out from the median drawn
#' node radius, which isn't known until the plot is drawn, so an object that
#' leaves them unset works at any plot size. The automatic label geoms,
#' [geom_dag_label_auto()] and [geom_dag_text_auto()], use the same object as
#' the edges, so labels stay clear of the routed paths.
#'
#' The router chooses among possible routes by adding up their costs.
#' Penalties are measured in node radii: a penalty of 2 costs as much as
#' moving a route 2 node radii away from its straight line. Several fields
#' refer to the columns of nodes: the groups of nodes a layout puts at the
#' same position along its main axis, such as the time points of
#' [time_ordered_coords()]. A route can pass the nodes between its ends
#' through the gaps in each column, or as a free arch that bows around them.
#'
#' @param clearance The gap, in millimeters, that a routed edge keeps from any
#'   node it passes that isn't one of its ends. `NULL` uses `max(0.5 r, 1.2)`,
#'   where `r` is the drawn node radius: 3 mm at the default `node_size`
#'   of 16. Both modes use it.
#' @param edge_sep The gap, in millimeters, between two routed edges that run
#'   side by side. `NULL` uses `max(0.6 r, 1.5)`: 3.6 mm at the default node
#'   size. Both modes use it. In spline mode, a straight edge also keeps half
#'   this distance from another edge's arrowhead.
#' @param edge_sep_min The smallest gap, in millimeters, that orthogonal
#'   routing may narrow `edge_sep` to where there isn't room for the full
#'   gap. `NULL` uses `max(0.25 r, 1.5)`, capped at `edge_sep`: 1.5 mm at the
#'   default node size. A value larger than the gap the router works out for
#'   itself is reduced to that gap: `edge_sep_min = 10` beside a derived gap
#'   of 3.6 mm is drawn as 3.6 mm. If you set both, `edge_sep_min` can't be
#'   greater than `edge_sep`; set them equal to keep the spacing fixed. A
#'   larger value also lets the outermost edges spread farther toward the
#'   neighboring columns of nodes. Orthogonal mode only.
#' @param corners Whether orthogonal bends are `"rounded"`, the router's
#'   default, or `"sharp"`. `NULL` uses the router's default. Orthogonal mode
#'   only.
#' @param corner_radius The radius, in millimeters, of the rounded corner at
#'   each orthogonal bend. `NULL` uses `min(max(0.35 r, 0.8), 2.5)`: 2.1 mm at
#'   the default node size. It must be at least 0.8 mm, the smallest radius
#'   the router shrinks a corner to in a tight space. A larger radius needs a
#'   longer straight run before each node, so a crowded gap is drawn with
#'   tighter spacing. With `corners = "sharp"`, no rounded corner is drawn, but
#'   the radius still sets how far a run can tilt and still count as level,
#'   and how long a straight run is kept before each node. Orthogonal mode
#'   only.
#' @param max_bow How far a routed edge may bow away from the straight line
#'   between its nodes, as a fraction of that line's length. `NULL` caps a
#'   free arch at 0.22 and leaves routes through the gaps between columns of
#'   nodes uncapped. A value you set caps both, even 0.22. An arch deeper than
#'   the cap is redrawn shallower, so a lower cap rules out deep arches and
#'   sends more edges through the gaps or to the fallback route, while a
#'   higher cap allows the deep arches that `crossing_saturation` is meant to
#'   prevent. A route through the gaps can't be made shallower, since it
#'   already takes the nearest free gap at each column, so there the cap
#'   chooses between routes: a route deeper than the cap loses to any route
#'   within it, and when no route meets the cap, the shallowest route the
#'   router can check is drawn. The cap is a preference, not a hard limit.
#'   Note that a lower cap can replace a route through the gaps, which keeps
#'   the full `clearance` from nodes, with a shallower arch that keeps only
#'   `min(1.2, clearance)` millimeters (see `tight_penalty`). Spline mode
#'   only.
#' @param bend_penalty The cost of one bend in an orthogonal route, in node
#'   radii (see the description). `NULL` uses 2. With `0`, the router adds
#'   any bend that makes a route shorter. Orthogonal mode only.
#' @param crossing_penalty The cost of one edge crossing, in node radii.
#'   `NULL` uses 16. Both modes use it.
#' @param crossing_saturation Whether each further crossing costs less than
#'   the one before. With `TRUE`, the router's default, a route's first
#'   crossing costs `crossing_penalty` and each further one half as much as
#'   the one before, so in a tangle of edges a route isn't pushed into a deep
#'   arch just to cross fewer edges. `FALSE` charges every crossing in full.
#'   Spline mode only; orthogonal mode always charges every crossing in full.
#' @param congestion_penalty The cost, in node radii, of a detour going to the
#'   side where another edge of the same node ends, for each such edge. `NULL`
#'   uses 2. With `0`, the other costs alone decide which side a detour takes.
#'   Both modes use it.
#' @param head_penalty The cost of a spline route passing within `edge_sep` of
#'   another edge's arrowhead, for each arrowhead. `NULL` uses 4. Spline mode
#'   only.
#' @param tight_penalty The cost of passing a node at the reduced margin,
#'   `min(1.2, clearance)` millimeters, rather than at the full `clearance`.
#'   `NULL` uses `2 (clearance - soft) / r`, where `soft` is that reduced
#'   margin: 0.6 at the default node size, and 0 when `clearance` is 1.2 mm
#'   or less, since the two margins are then the same. Spline mode only.
#' @param parallel_sep The distance, in millimeters, between parallel edges
#'   that join the same two nodes. `NULL` uses `max(r, 2.5)`: 6 mm at the
#'   default node size. Both modes use it.
#' @param steep_angle The angle, in degrees, between an edge's straight line
#'   and the axis the columns of nodes are ordered along, above which the edge
#'   is routed as a free arch rather than through a gap between nodes. `NULL`
#'   uses 60. Spline mode only.
#' @param tangent_clamp The largest angle, in degrees, between the straight
#'   line of an edge and the direction it leaves or arrives at a node. `NULL`
#'   uses 40. Spline mode only. When other edges crowd an arrival at the same
#'   node and no angle within 40 degrees keeps the arrowheads apart, the router
#'   may turn it further. A value you set limits that too, so a small value
#'   keeps every edge close to its straight line, even where crowded
#'   arrowheads then overlap.
#'
#' @section Penalties set to zero:
#' `bend_penalty`, `crossing_penalty`, `congestion_penalty`, `head_penalty`,
#' and `tight_penalty` are costs, so `0` turns off the rule a cost enforces
#' rather than being an error, as does `crossing_saturation = FALSE`. The
#' defaults suit most plots; set one to `0` when a plot looks better without
#' that rule.
#'
#' @returns An object of class `ggdag_edge_route_options`, a list of the
#'   fifteen fields, with the ones you didn't set left as `NULL`.
#'
#' @seealso [geom_dag_routed_arrows()], which takes the same object and whose
#'   `clearance`, `edge_sep`, and `edge_sep_min` arguments override the
#'   object's fields for that layer, and [ggdag_options_set()] for the global
#'   `edge_route` and `edge_route_options` options.
#'
#' @examples
#' # x, m, and y sit on one line, so x -> y is blocked by m and detours
#' mediator <- dagify(
#'   y ~ x + m,
#'   m ~ x,
#'   coords = list(
#'     x = c(x = 0, m = 1, y = 2),
#'     y = c(x = 0, m = 0, y = 0)
#'   )
#' )
#'
#' # a spline detour with twice the default gap around the node it passes
#' ggdag(
#'   mediator,
#'   edge_engine = "ggarrow",
#'   edge_route = "spline",
#'   edge_route_options = edge_route_options(clearance = 6)
#' ) +
#'   theme_dag()
#'
#' fan <- dagify(
#'   b ~ a,
#'   c ~ a,
#'   d ~ a,
#'   e ~ b + c + a,
#'   coords = time_ordered_coords()
#' )
#'
#' # orthogonal runs, with the bends kept square instead of rounded
#' ggdag(
#'   fan,
#'   edge_engine = "ggarrow",
#'   edge_route = "orthogonal",
#'   edge_route_options = edge_route_options(corners = "sharp")
#' ) +
#'   theme_dag()
#'
#' @export
edge_route_options <- function(
  clearance = NULL,
  edge_sep = NULL,
  edge_sep_min = NULL,
  corners = NULL,
  corner_radius = NULL,
  max_bow = NULL,
  bend_penalty = NULL,
  crossing_penalty = NULL,
  crossing_saturation = NULL,
  congestion_penalty = NULL,
  head_penalty = NULL,
  tight_penalty = NULL,
  parallel_sep = NULL,
  steep_angle = NULL,
  tangent_clamp = NULL
) {
  given <- list(
    clearance = clearance,
    edge_sep = edge_sep,
    edge_sep_min = edge_sep_min,
    corners = corners,
    corner_radius = corner_radius,
    max_bow = max_bow,
    bend_penalty = bend_penalty,
    crossing_penalty = crossing_penalty,
    crossing_saturation = crossing_saturation,
    congestion_penalty = congestion_penalty,
    head_penalty = head_penalty,
    tight_penalty = tight_penalty,
    parallel_sep = parallel_sep,
    steep_angle = steep_angle,
    tangent_clamp = tangent_clamp
  )

  call <- rlang::current_env()
  fields <- lapply(names(given), function(name) {
    check_edge_route_field(
      given[[name]],
      name,
      edge_route_option_fields[[name]]$check,
      call = call
    )
  })
  names(fields) <- names(given)

  check_edge_sep_floor(fields$edge_sep_min, fields$edge_sep, call = call)

  structure(fields, class = "ggdag_edge_route_options")
}

# The one cross-field rule the object has. The router clamps its own derived
# floor to the separation, which is right for a number nobody typed and wrong
# for a pair the user wrote down: the two together say something the router
# cannot do. Both the constructor and the merge that folds a layer's own
# millimetres into an object check it, so whichever of the two the user wrote
# is the call the error names.
check_edge_sep_floor <- function(
  edge_sep_min,
  edge_sep,
  call = rlang::caller_env()
) {
  if (is.null(edge_sep) || is.null(edge_sep_min) || edge_sep_min <= edge_sep) {
    return(invisible(NULL))
  }

  abort(
    c(
      "{.arg edge_sep_min} must not be greater than {.arg edge_sep}.",
      "x" = "{.arg edge_sep_min} is {.val {edge_sep_min}}, but {.arg edge_sep} is {.val {edge_sep}}."
    ),
    error_class = "ggdag_type_error",
    call = call
  )
}

# Whether a value offered where a routing object belongs is one. Every entry
# point that takes the object checks it against its own call, so the error
# names the function the user wrote rather than the layer builder or the
# constructor it reaches.
check_edge_route_options <- function(options, call = rlang::caller_env()) {
  if (!is.null(options) && !inherits(options, "ggdag_edge_route_options")) {
    abort(
      c(
        "{.arg edge_route_options} must be an object from {.fun edge_route_options}.",
        "x" = "You provided {.obj_type_friendly {options}}."
      ),
      error_class = "ggdag_type_error",
      call = call
    )
  }

  invisible(options)
}

# One field of the object, checked against the rule its kind names. `NULL` is
# the unset value at every kind: it says the router keeps its own.
check_edge_route_field <- function(
  value,
  arg,
  kind,
  call = rlang::caller_env()
) {
  if (is.null(value)) {
    return(NULL)
  }

  if (identical(kind, "flag")) {
    if (!is.logical(value) || length(value) != 1 || is.na(value)) {
      abort(
        c(
          "{.arg {arg}} must be a single logical value ({.val {TRUE}} or {.val {FALSE}}).",
          "x" = "You provided {.obj_type_friendly {value}}."
        ),
        error_class = "ggdag_type_error",
        call = call
      )
    }
    return(value)
  }

  if (identical(kind, "corners")) {
    choices <- c("rounded", "sharp")
    if (
      !is.character(value) || length(value) != 1 || !isTRUE(value %in% choices)
    ) {
      abort(
        c(
          "{.arg {arg}} must be one of {.val {choices}}.",
          "x" = "You provided {.obj_type_friendly {value}}."
        ),
        error_class = "ggdag_type_error",
        call = call
      )
    }
    return(value)
  }

  # an infinite clearance is wider than any panel and an infinite price
  # outbids every rule the router weighs, so neither is a value the router
  # can draw with
  numeric_ok <- is.numeric(value) &&
    length(value) == 1 &&
    !is.na(value) &&
    is.finite(value)
  in_range <- numeric_ok &&
    switch(
      kind,
      mm = value > 0,
      corner_radius = value >= edge_route_rc_min,
      price = value >= 0,
      fraction = value > 0 && value < 1,
      angle = value > 0 && value <= 90
    )

  if (!in_range) {
    rule <- switch(
      kind,
      mm = "{.arg {arg}} must be a single positive number of millimeters.",
      corner_radius = paste0(
        "{.arg {arg}} must be a single number of millimeters of at least ",
        "{.val {edge_route_rc_min}}, the smallest radius the router shrinks a ",
        "corner to."
      ),
      price = "{.arg {arg}} must be a single number of at least {.val {0}}.",
      fraction = "{.arg {arg}} must be a single number between {.val {0}} and {.val {1}}, the fraction of an edge's length it may bow.",
      angle = "{.arg {arg}} must be a single number of degrees greater than {.val {0}} and at most {.val {90}}."
    )
    abort(
      c(rule, "x" = "You provided {.obj_type_friendly {value}}."),
      error_class = "ggdag_type_error",
      call = call
    )
  }

  as.numeric(value)
}

#' @export
print.ggdag_edge_route_options <- function(x, ...) {
  cli::cli_text("{.cls ggdag_edge_route_options}")

  set <- names(x)[!vapply(x, is.null, logical(1))]
  if (length(set) > 0) {
    bullets <- vapply(
      set,
      function(name) {
        unit <- edge_route_option_fields[[name]]$unit
        value <- cli::format_inline("{.val {x[[name]]}}")
        if (nzchar(unit)) {
          paste0("{.field ", name, "}: ", value, " ", unit)
        } else {
          paste0("{.field ", name, "}: ", value)
        }
      },
      character(1)
    )
    cli::cli_bullets(stats::setNames(bullets, rep("*", length(bullets))))
  }

  unset <- length(x) - length(set)
  if (unset > 0) {
    cli::cli_bullets(c(
      "i" = "{unset} field{?s} use{?s/} the router's defaults; those that depend on node size are worked out when the plot is drawn."
    ))
  }

  invisible(x)
}

# The user field to router constant mapping, the one table in the package
# that translates the names. `route_opts_from()` is the one function that
# reads it, and both the drawn arrow grob and the label engine call that.
route_opts_field_map <- function() {
  vapply(
    edge_route_option_fields,
    function(field) field$router,
    character(1)
  )
}

# The router's constants for one reference radius under a user object. An
# object is a partial specification, so a field it does not set reaches the
# router exactly as no object at all does. A route that lost its clearance
# and passed deeper into a node than its chord passes into any comes back as
# the chord (see `chord_fallback_edges()`), so the arrow layer draws it and
# the label engine traces it that way.
route_opts_from <- function(
  options,
  r_ref,
  layer_axis = "auto",
  head_reach = NULL,
  fins_reach = NULL,
  narrow_rows = FALSE
) {
  options <- options %||% edge_route_options()
  field_map <- route_opts_field_map()
  constructor_argument <- vapply(
    edge_route_option_fields,
    function(field) field$constructor_argument,
    logical(1)
  )

  # the fields a derivation reads have to be in place before the derivation
  # runs, so they travel as arguments; the rest are leaf constants, exact
  # under a substitution after the fact. The reach of the drawn ornaments,
  # and whether the scene holds the edges of several layers, are the
  # caller's to know, since they depend on the layers that draw the edges
  args <- list(
    r_ref = r_ref,
    layer_axis = layer_axis %||% "auto",
    head_reach = head_reach,
    fins_reach = fins_reach,
    narrow_rows = narrow_rows,
    chord_fallback = TRUE
  )
  for (name in names(field_map)[constructor_argument]) {
    if (!is.null(options[[name]])) {
      args[[field_map[[name]]]] <- options[[name]]
    }
  }
  opts <- do.call(route_constants, args)

  for (name in names(field_map)[!constructor_argument]) {
    if (!is.null(options[[name]])) {
      opts[[field_map[[name]]]] <- options[[name]]
    }
  }

  # `tangent_clamp` bounds an arrival tangent as well as a departure one, so
  # a value the user wrote down bounds the two windows the arrival
  # separation opens: a tight clamp suppresses the widening a squeeze would
  # otherwise earn, which is what asking for tight tangents means. Left
  # unset, the router keeps its own wider arrival window.
  if (!is.null(options$tangent_clamp)) {
    opts$arrival_clamp <- min(opts$arrival_clamp, opts$tangent_clamp)
    opts$head_clamp <- min(opts$head_clamp, opts$tangent_clamp)
  }
  opts
}

# The three millimetre arguments a routed layer takes at the call site,
# folded into the object they override. The layer always carries an object,
# so nothing downstream has to ask which of the two spellings was used.
merge_edge_route_options <- function(
  options,
  clearance = NULL,
  edge_sep = NULL,
  edge_sep_min = NULL,
  call = rlang::caller_env()
) {
  check_edge_route_options(options, call = call)
  options <- options %||% edge_route_options()

  # the three overrides are checked here rather than left to the constructor
  # this function calls, so that a value out of range names the layer the
  # user wrote it on and not the internal call that merges it
  clearance <- check_edge_route_field(clearance, "clearance", "mm", call = call)
  edge_sep <- check_edge_route_field(edge_sep, "edge_sep", "mm", call = call)
  edge_sep_min <- check_edge_route_field(
    edge_sep_min,
    "edge_sep_min",
    "mm",
    call = call
  )
  clearance <- clearance %||% options$clearance
  edge_sep <- edge_sep %||% options$edge_sep
  edge_sep_min <- edge_sep_min %||% options$edge_sep_min
  check_edge_sep_floor(edge_sep_min, edge_sep, call = call)

  edge_route_options(
    clearance = clearance,
    edge_sep = edge_sep,
    edge_sep_min = edge_sep_min,
    corners = options$corners,
    corner_radius = options$corner_radius,
    max_bow = options$max_bow,
    bend_penalty = options$bend_penalty,
    crossing_penalty = options$crossing_penalty,
    crossing_saturation = options$crossing_saturation,
    congestion_penalty = options$congestion_penalty,
    head_penalty = options$head_penalty,
    tight_penalty = options$tight_penalty,
    parallel_sep = options$parallel_sep,
    steep_angle = options$steep_angle,
    tangent_clamp = options$tangent_clamp
  )
}
