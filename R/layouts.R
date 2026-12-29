#' Create time-ordered coordinates or a layout function
#'
#' `time_ordered_coords()` is a helper function to create time-ordered DAGs.
#' Pass the results to the `coords` argument of `dagify()`. If `.vars` is not
#' specified, these coordinates will be determined automatically. If you want to
#' be specific, you can also use a list or data frame. The default is to assume
#' you want variables to go from left to right in order by time. Manually
#' supplied time periods are spread along the y-axis using a simple algorithm
#' to stack them. Set `optimize = TRUE` to instead route them through the
#' layout engine: each variable keeps the time period you gave it, while
#' positions within and across time periods are optimized to reduce edge
#' crossings and node-edge overlaps. You can also work along the y-axis by
#' setting `direction = "y"`.
#'
#' @param .vars A list of character vectors, where each vector represents a
#'   single time period. Alternatively, a data frame where the first column is
#'   the variable name and the second column is the time period. The time
#'   period column may be numeric, or a `Date` or `difftime` column, which is
#'   placed at its numeric value; every time must be finite and not missing.
#' @param time_points A numeric vector of finite time points with no missing
#'   values, one element per time period in `.vars`. A `Date` or `difftime`
#'   vector is used at its numeric value. Default is `NULL`, which creates
#'   a sequence from 1 to the number of time periods (the length of `.vars`).
#'   A data frame carries its own time points in its second column, so
#'   supplying both is an error.
#' @param direction A character string indicating the axis along which the
#'   variables should be time-ordered. Either "x" or "y". Default is "x". The
#'   coordinates record the direction, so [geom_dag_routed_arrows()] can tell
#'   which axis the time points run along.
#' @param auto_sort_direction When `.vars` is `NULL`, place nodes as early
#'   (`"left"`) or as late (`"right"`) as the graph permits. The default,
#'   `"right"`, places nodes as close as possible in time to their
#'   descendants.
#' @param fixed_time A named numeric vector pinning specific nodes to time
#'   points (e.g., `c(x = 3, z = 1)`). Only used in auto mode (`.vars =
#'   NULL`). Other nodes are placed automatically while respecting these
#'   constraints. Pinned times are 1-based and preserved in the output, so
#'   they must be whole numbers of at least 1. A pin that no ordering can
#'   satisfy, such as a time earlier than the node's own ancestors allow, is
#'   an error.
#' @param adjust_exposure_outcome If `TRUE` (default), automatically shift the
#'   outcome forward by one time point when it is at the same time point as
#'   the exposure. The outcome's descendants, and nodes joined to them by a
#'   bidirected edge, move with it, except those with a `fixed_time` pin. The
#'   shift is skipped, with a message, when the outcome has a pin, when a
#'   pinned descendant would end up at the same time point as one of its
#'   causes, or when the exposure would have to move with the outcome. Only
#'   applies in auto mode and when the DAG has exposure and outcome set.
#' @param force_y If `TRUE` (default), run force-directed Y optimization to
#'   minimize node-edge overlaps. If `FALSE`, nodes are evenly spaced within
#'   each time point, in an order chosen to reduce edge crossings. Setting
#'   to `FALSE` is useful when edges will be curved or auto-routed, where
#'   tight Y positioning is less important. Used whenever a layout is
#'   computed, that is, in auto mode (`.vars = NULL`) and when `.vars` is
#'   supplied with `optimize = TRUE`. If the DAG is so large that the
#'   optimization would take more than a few seconds, it is skipped, the nodes
#'   are spaced evenly, and a message says so. The estimate counts the nodes
#'   and directed edges, the nodes each long edge passes over, and the nodes
#'   each curved edge is checked against.
#' @param optimize If `FALSE` (default) and `.vars` is supplied, return a
#'   tibble of coordinates that spreads each time period's variables evenly,
#'   as ggdag 0.2.13 did. If `TRUE`, return a layout function that routes your
#'   time periods through the layout engine. The time period of every
#'   variable is honored exactly as given, including any edge that
#'   contradicts it; such an edge is still drawn, but a warning names it and
#'   it takes no part in the optimization. With `.vars = NULL`, `optimize` is
#'   ignored and the automatic layout function is returned either way.
#'
#' @return When `.vars` is supplied, a tibble with three columns: `name`, `x`,
#'   and `y`, unless `optimize = TRUE`. Otherwise, a layout function for the
#'   `coords` argument of [dagify()] or the `layout` argument of
#'   [tidy_dagitty()].
#'
#' @examples
#'
#' dagify(
#'   d ~ c1 + c2 + c3,
#'   c1 ~ b1 + b2,
#'   c3 ~ a,
#'   b1 ~ a,
#'   coords = time_ordered_coords()
#' ) |> ggdag()
#'
#' coords <- time_ordered_coords(list(
#'   # time point 1
#'   "a",
#'   # time point 2
#'   c("b1", "b2"),
#'   # time point 3
#'   c("c1", "c2", "c3"),
#'   # time point 4
#'   "d"
#' ))
#'
#' dagify(
#'   d ~ c1 + c2 + c3,
#'   c1 ~ b1 + b2,
#'   c3 ~ a,
#'   b1 ~ a,
#'   coords = coords
#' ) |> ggdag()
#'
#' # or use a data frame
#' x <- data.frame(
#'   name = c("x1", "x2", "y", "z1", "z2", "z3", "a"),
#'   time = c(1, 1, 2, 3, 3, 3, 4)
#' )
#' dagify(
#'   z3 ~ y,
#'   y ~ x1 + x2,
#'   a ~ z1 + z2 + z3,
#'   coords = time_ordered_coords(x)
#' ) |>
#'   ggdag()
#'
#' @export
#' @seealso [dagify()], [coords2df()], [coords2list()]
time_ordered_coords <- function(
  .vars = NULL,
  time_points = NULL,
  direction = c("x", "y"),
  auto_sort_direction = c("right", "left"),
  fixed_time = NULL,
  adjust_exposure_outcome = TRUE,
  force_y = TRUE,
  optimize = FALSE
) {
  direction <- match.arg(direction)
  auto_sort_direction <- match.arg(auto_sort_direction)

  if (is.null(.vars)) {
    auto_time_ordered_coords <- function(.df, ...) {
      coords <- compute_time_ordered_layout(
        .df,
        direction = direction,
        sort_direction = auto_sort_direction,
        fixed_time = fixed_time,
        adjust_exposure_outcome = adjust_exposure_outcome,
        force_y = force_y,
        node_scale = ggdag_option("node_size") / 16,
        ...
      )
      record_layout_direction(coords, direction)
    }

    return(auto_time_ordered_coords)
  }

  if (is.data.frame(.vars)) {
    stopifnot(ncol(.vars) >= 2)
    if (!is.null(time_points)) {
      abort(
        c(
          "{.arg time_points} cannot be used with a data frame.",
          "i" = "The second column of {.arg .vars} already gives the time point of each variable."
        )
      )
    }

    times <- .vars[[2]]
    if (anyNA(times)) {
      missing_time <- .vars[[1]][is.na(times)]
      abort(
        c(
          "Every variable needs a time point.",
          "x" = "Time is missing for: {.val {missing_time}}."
        ),
        error_class = "ggdag_missing_error"
      )
    }
    # Dates and time differences are placed at their numeric values, as
    # `time_points` are
    if (inherits(times, c("Date", "difftime"))) {
      times <- as.numeric(times)
    }
    if (!is.numeric(times)) {
      abort(
        c(
          "The time column of {.arg .vars} must be numeric.",
          "x" = "It is {.cls {class(times)}}.",
          "i" = "Text time labels sort alphabetically rather than in time order; convert them to numeric time points first."
        ),
        error_class = "ggdag_type_error"
      )
    }
    if (any(is.infinite(times))) {
      infinite_time <- .vars[[1]][is.infinite(times)]
      abort(
        c(
          "The time column of {.arg .vars} must be finite.",
          "x" = "Time is infinite for: {.val {infinite_time}}."
        ),
        error_class = "ggdag_type_error"
      )
    }

    time_points <- sort(unique(times))
    .vars <- split(.vars[[1]], times)
  }

  # Dates and time differences are positions on a time axis already, so they
  # are placed at their numeric values
  if (inherits(time_points, c("Date", "difftime"))) {
    time_points <- as.numeric(time_points)
  }
  if (
    !is.null(time_points) &&
      (!is.numeric(time_points) ||
        anyNA(time_points) ||
        any(is.infinite(time_points)))
  ) {
    abort(
      c(
        "{.arg time_points} must be finite numbers with no missing values.",
        "x" = if (!is.numeric(time_points)) {
          "It is {.cls {class(time_points)}}."
        } else if (anyNA(time_points)) {
          "{.arg time_points} has {sum(is.na(time_points))} missing value{?s}."
        } else {
          "{.arg time_points} has {sum(is.infinite(time_points))} infinite
           value{?s}."
        }
      ),
      error_class = "ggdag_type_error"
    )
  }

  # `.vars` and `time_points` describe the same time periods whether or not the
  # layout is optimized, so both paths validate them here. Left to the
  # unoptimized path, a longer `time_points` reaches `purrr::map2_dfr()` as a
  # recycling error and a shorter one is recycled, putting every variable at the
  # first time point.
  tiers <- lapply(.vars, as.character)

  all_names <- unlist(tiers)
  dupes <- unique(all_names[duplicated(all_names)])
  if (length(dupes) > 0) {
    abort(
      c(
        "Every variable in {.arg .vars} must appear in exactly one time period.",
        "x" = "{.val {dupes}} {?is/are} listed more than once."
      ),
      error_class = "ggdag_type_error"
    )
  }

  tier_points <- time_points %||% seq_along(tiers)
  if (length(tier_points) != length(tiers)) {
    abort(
      c(
        "{.arg time_points} must have one value per time period.",
        "x" = "{.arg time_points} has {length(tier_points)} value{?s}, but
               {.arg .vars} has {length(tiers)} time period{?s}."
      ),
      error_class = "ggdag_type_error"
    )
  }

  if (!isTRUE(optimize)) {
    spread <- purrr::map2_dfr(
      tier_points,
      .vars,
      spread_coords,
      direction = direction
    )
    return(record_layout_direction(spread, direction))
  }

  # An empty time period holds no variables but keeps its place on the axis:
  # with default time points, list("a", character(0), "b") puts "b" at 3
  keep <- lengths(tiers) > 0
  tiers <- tiers[keep]
  tier_points <- tier_points[keep]

  fixed_layers <- stats::setNames(
    rep(seq_along(tiers), lengths(tiers)),
    unlist(tiers)
  )

  manual_time_ordered_coords <- function(.df, ...) {
    coords <- compute_time_ordered_layout(
      .df,
      direction = direction,
      fixed_layers = fixed_layers,
      time_points = tier_points,
      fixed_layers_arg = ".vars",
      force_y = force_y,
      node_scale = ggdag_option("node_size") / 16,
      ...
    )
    record_layout_direction(coords, direction)
  }

  manual_time_ordered_coords
}

spread_coords <- function(.time, .vars, direction) {
  n <- length(.vars)
  if (direction == "x") {
    tibble::tibble(
      name = .vars,
      x = .time,
      y = calculate_spread(n)
    )
  } else {
    tibble::tibble(
      name = .vars,
      x = calculate_spread(n),
      y = .time
    )
  }
}

calculate_spread <- function(n) {
  if (n == 0) {
    return(numeric(0))
  }

  spread <- seq(-floor(n / 2), ceiling(n / 2) - 1)
  if (n %% 2 == 0) {
    spread[spread >= 0] <- spread[spread >= 0] + 1
  }

  spread
}

# The axis a layout ordered time along -----------------------------------------

#' Record the direction a layout laid its layers out along
#'
#' `time_ordered_coords()` is where the direction is named, so it is where the
#' coordinates are marked with it. The layout engine's own tibble is left
#' alone: the pinned layouts and the invariance fixture compare it by value.
#'
#' @param coords A data frame of coordinates.
#' @param direction `"x"` or `"y"`.
#' @return `coords`, marked with the direction.
#' @noRd
record_layout_direction <- function(coords, direction) {
  attr(coords, "layout_direction") <- direction
  coords
}

#' The direction a layout laid its layers out along
#'
#' [time_ordered_coords()] records the direction on the coordinates it hands
#' back, [dagify()] and [tidy_dagitty()] copy it onto the `dagitty` object,
#' where the dplyr methods keep it, and `ggplot()` carries it onto the data a
#' plot is drawn from. Anything that has to know which axis the layers run
#' along asks here, whichever of those it is holding.
#'
#' @param x A `tidy_dagitty`, a `dagitty` object, a data frame of coordinates,
#'   or anything else, including `NULL`.
#' @return `"x"` or `"y"`, or `NULL` when no layout recorded a direction.
#' @noRd
layout_direction <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }

  if (is.tidy_dagitty(x)) {
    x <- pull_dag(x)
  }

  direction <- attr(x, "layout_direction", exact = TRUE)
  if (identical(direction, "x") || identical(direction, "y")) {
    direction
  } else {
    NULL
  }
}

# Layouts ggdag resolves itself ------------------------------------------------

#' Is this layout one ggdag resolves itself?
#'
#' A built-in layout is named by a string, like a `ggraph` layout, but it is
#' computed here rather than passed on, so its own arguments are ones ggdag
#' has to route to it.
#'
#' @param layout A layout name, data frame, or function.
#' @return `TRUE` for a built-in layout name.
#' @noRd
is_built_in_layout <- function(layout) {
  is.character(layout) &&
    length(layout) == 1 &&
    layout %in% built_in_layout_names
}

built_in_layout_names <- "time_ordered"

#' The function a built-in layout name stands for
#'
#' `layout = "time_ordered"` is shorthand for the layout function
#' [time_ordered_coords()] returns, so the arguments the string takes are the
#' ones that function takes.
#'
#' @param layout A built-in layout name.
#' @return The function the name stands for.
#' @noRd
built_in_layout_fn <- function(layout) {
  switch(layout, time_ordered = time_ordered_coords)
}

#' Build the layout a built-in name stands for
#'
#' @param layout A built-in layout name.
#' @param layout_args A named list of arguments for it.
#' @return A layout function, or a data frame of coordinates when the
#'   arguments ask for one.
#' @noRd
resolve_built_in_layout <- function(layout, layout_args = list()) {
  rlang::exec(built_in_layout_fn(layout), !!!layout_args)
}

#' Split `...` between a built-in layout and `ggraph::create_layout()`
#'
#' An argument named after one of the layout's own formals belongs to the
#' layout; everything else keeps going to `ggraph::create_layout()`, as the
#' documentation for `...` promises. Names match exactly, so an argument
#' neither one takes reaches `ggraph::create_layout()` and errors there,
#' rather than becoming a silent no-op.
#'
#' @param dots A list of the arguments in `...`.
#' @param layout A layout name, data frame, or function.
#' @return A list with the arguments for the `layout` and the `rest`.
#' @noRd
split_layout_args <- function(dots, layout) {
  if (!is_built_in_layout(layout)) {
    return(list(layout = list(), rest = dots))
  }

  layout_formals <- names(formals(built_in_layout_fn(layout)))
  dot_names <- names(dots) %||% rep("", length(dots))
  is_layout_arg <- nzchar(dot_names) & dot_names %in% layout_formals

  list(layout = dots[is_layout_arg], rest = dots[!is_layout_arg])
}

#' The layer axis a routed layer takes from the layout
#'
#' The edge router infers the axis its layers run along from the node
#' positions, and the inference reads a scene it cannot separate as layers
#' across the panel. A layout that ran down the panel is the case it can get
#' wrong, so that is the one it is told about; a layout across the panel is
#' what it assumes already.
#'
#' @param x Anything `layout_direction()` reads.
#' @return `"y"`, or `"auto"` to leave the axis to the router.
#' @noRd
layout_layer_axis <- function(x) {
  if (identical(layout_direction(x), "y")) {
    "y"
  } else {
    "auto"
  }
}

#' Coordinates for a `dagitty` object, keeping the direction they were laid
#' out along
#'
#' [coords2list()] builds a fresh list, so the direction the layout recorded
#' is copied onto it here.
#'
#' @param coords A data frame of coordinates.
#' @return A list of `x` and `y` coordinates named by node.
#' @noRd
layout_coords_list <- function(coords) {
  as_list <- coords2list(coords)
  direction <- layout_direction(coords)
  if (!is.null(direction)) {
    attr(as_list, "layout_direction") <- direction
  }
  as_list
}

#' Mark a `dagitty` object with the axis its layout ran its layers along
#'
#' The mark belongs to the coordinates, so it is written whenever they are:
#' the axis a new layout names replaces the one before it, and coordinates
#' that name no axis leave the object unmarked.
#'
#' @param x A `dagitty` object.
#' @param direction `"x"`, `"y"`, or `NULL` to leave it unmarked.
#' @return `x`, marked.
#' @noRd
set_layout_direction <- function(x, direction) {
  attr(x, "layout_direction") <- direction
  x
}

#' Carry the layout direction across a `dagitty` setter
#'
#' `dagitty`'s replacement functions rebuild the object from its text, which
#' drops the attributes ggdag keeps on it. The rebuilt object holds the node
#' positions the original did, either because the attribute being set says
#' nothing about where the nodes sit or because the coordinates written into
#' it are the ones the mark describes, so the axis the layout ran along still
#' describes the rebuilt object and goes back onto it.
#'
#' @param x The rebuilt `dagitty` object.
#' @param from The object it was built from.
#' @return `x`, marked as `from` was.
#' @noRd
keep_layout_direction <- function(x, from) {
  set_layout_direction(x, layout_direction(from))
}
