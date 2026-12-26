#' Create a dagitty DAG
#'
#' @description
#' `r lifecycle::badge("deprecated")`
#'
#' `dag()` is deprecated as of ggdag 0.3.0 and will be removed in ggdag 0.4.0.
#' It was a thin wrapper for [dagitty::dagitty()]: `dag("{x m} -> y")` is
#' `dagitty::dagitty("dag{ {x m} -> y }")`. Use [dagitty::dagitty()] directly,
#' or [dagify()] to write the DAG with R formulas.
#'
#' @param ... a character vector in the style of dagitty. See
#' \code{dagitty::\link[dagitty]{dagitty}} for details.
#'
#' @return a `dagitty`
#' @export
#' @keywords internal
#'
#' @examples
#' # instead of dag("{x m} -> y"), use
#' dagitty::dagitty("dag{ {x m} -> y }")
#'
#' # or
#' dagify(y ~ x + m)
#'
dag <- function(...) {
  deprecate_warn(
    "0.3.0",
    "dag()",
    details = c(
      "Use `dagitty::dagitty()`, writing the statements inside `dag{ }`, or `dagify()`.",
      "`dag()` will be removed in ggdag 0.4.0."
    )
  )
  dagitty_from_edges(...)
}

#' Build a `dagitty` DAG from dagitty statements
#'
#' @param ... Character vectors of dagitty statements, such as `"x -> y"`.
#' @return A `dagitty` object.
#' @noRd
dagitty_from_edges <- function(...) {
  #  `c()` flattens both call styles, so a single character vector collapses the
  #  same way several separate arguments do
  dag_string <- paste(c(...), collapse = "; ")
  dagitty::dagitty(paste0("dag{", dag_string, "}"))
}

#' Create a dagitty DAG using R-like syntax
#'
#' `dagify()` creates dagitty DAGs using a more R-like syntax. It currently
#' accepts formulas in the usual R style, e.g. `y ~ x + z`, which gets
#' translated to `y <- {x z}`, as well as using a double tilde (`~~`) to
#' graph bidirected variables, e.g. `x1 ~~ x2` is translated to `x1
#' <-> x2`.
#'
#' A single formula can mix the two: `y ~ x + ~z` gives `x -> y` and `y <-> z`.
#' R's parser lets a unary `~` take in the rest of the right-hand side, so
#' every term after the tilde is bidirected: `y ~ x + ~z + w` gives `x -> y`,
#' `y <-> z`, and `y <-> w`, and `y ~ ~x + z` leaves both `x` and `z`
#' bidirected. Parentheses limit how far the tilde reaches, so
#' `y ~ x + (~z) + w` gives `x -> y`, `y <-> z`, and `w -> y`.
#'
#' A term that is a call contributes one edge for each variable it mentions, so
#' both `y ~ f(x, z)` and `y ~ x:z` give `x -> y` and `z -> y`.
#'
#' @param ... formulas, which are converted to `dagitty` syntax
#' @param exposure a character vector for the exposure (must be a variable name
#'   in the DAG)
#' @param outcome a character vector for the outcome (must be a variable name in
#'   the DAG)
#' @param latent a character vector for any latent variables (must be a variable
#'   name in the DAG)
#' @param labels a named character vector, labels for variables in the DAG
#' @param coords coordinates for the DAG nodes. Can be a named list of `x` and
#'   `y` vectors, a `data.frame` with columns x, y, and name, or a layout
#'   function such as the one [time_ordered_coords()] returns
#'
#' @return a `dagitty` DAG
#' @export
#'
#' @examples
#'
#' dagify(y ~ x + z, x ~ z)
#'
#' coords <- list(
#'   x = c(A = 1, B = 2, D = 3, C = 3, J = 3, E = 4, G = 5, H = 5, I = 5),
#'   y = c(A = 0, B = 0, D = 1, C = 0, J = -1, E = 0, G = 1, H = 0, I = -1)
#' )
#'
#' dag <- dagify(
#'   G ~ ~H,
#'   G ~ ~I,
#'   I ~ ~G,
#'   H ~ ~I,
#'   D ~ B,
#'   C ~ B,
#'   I ~ C + J,
#'   J ~ B,
#'   B ~ A,
#'   H ~ E,
#'   C ~ E + G,
#'   G ~ D,
#'   coords = coords
#' )
#'
#' dagitty::is.dagitty(dag)
#'
#' ggdag(dag)
#'
#' dag2 <- dagify(
#'   y ~ x + z2 + w2 + w1,
#'   x ~ z1 + w1,
#'   z1 ~ w1 + v,
#'   z2 ~ w2 + v,
#'   w1 ~ ~w2,
#'   exposure = "x",
#'   outcome = "y"
#' )
#'
#' ggdag(dag2)
#'
#' @seealso [dagitty::dagitty()], [coords2df()], [coords2list()]
dagify <- function(
  ...,
  exposure = NULL,
  outcome = NULL,
  latent = NULL,
  labels = NULL,
  coords = NULL
) {
  fmlas <- list(...)

  validate_dag_inputs(
    fmlas,
    exposure,
    outcome,
    latent,
    call = rlang::current_env()
  )

  has_any_curved <- any(vapply(
    fmlas,
    function(f) {
      is.call(f[[3]]) && length(find_curved_calls(f[[3]])) > 0
    },
    logical(1)
  ))

  if (has_any_curved) {
    curved_edges <- extract_curved_edges(fmlas)
    fmlas <- lapply(fmlas, strip_curved)
  } else {
    curved_edges <- tibble::tibble(
      name = character(),
      to = character(),
      edge_curvature = numeric()
    )
  }

  # `vapply()` rather than `purrr::map_chr()` so that a formula ggdag cannot
  # write out raises its own condition rather than an indexing wrapper's
  dag_txt <- vapply(
    fmlas,
    formula2char,
    character(1),
    call = rlang::current_env()
  )
  dag_txt <- paste(dag_txt, collapse = "; ") |>
    (\(x) paste("dag {", x, "}"))()
  dgty <- dagitty::dagitty(dag_txt)
  if (!is.null(exposure)) {
    dagitty::exposures(dgty) <- exposure
  }
  if (!is.null(outcome)) {
    dagitty::outcomes(dgty) <- outcome
  }
  if (!is.null(latent)) {
    dagitty::latents(dgty) <- latent
  }
  # A layout records the axis it ordered time along on the coordinates it
  # returns; coordinates from anywhere else name no axis.
  coord_direction <- NULL
  if (!is.null(coords)) {
    if (is.data.frame(coords)) {
      coord_direction <- layout_direction(coords)
      dagitty::coordinates(dgty) <- coords2list(coords)
    } else if (is.list(coords)) {
      coord_direction <- layout_direction(coords)
      dagitty::coordinates(dgty) <- coords
    } else if (is.function(coords)) {
      computed <- compute_layout_coords(
        coords,
        get_dagitty_edges(dgty),
        names(dgty),
        dag = dgty
      )
      coord_direction <- layout_direction(computed)
      dagitty::coordinates(dgty) <- computed
    } else {
      abort(
        c(
          "{.arg coords} must be a named list, data.frame, or function.",
          "x" = "You provided a {.cls {class(coords)}} object."
        ),
        error_class = "ggdag_type_error"
      )
    }
  }
  if (!is.null(labels)) {
    label(dgty) <- labels
  }
  if (nrow(curved_edges) > 0) {
    attr(dgty, "curved_edges") <- curved_edges
  }
  # `dagitty::coordinates<-` strips custom attributes, so the direction is
  # written after the coordinates it describes.
  if (!is.null(coord_direction)) {
    attr(dgty, "layout_direction") <- coord_direction
  }
  dgty
}

validate_dag_formula_type <- function(fmla, call = rlang::caller_env()) {
  if (rlang::is_formula(fmla, lhs = TRUE)) {
    return(invisible(TRUE))
  }

  detail <- if (rlang::is_formula(fmla)) {
    "{.code {deparse(fmla)}} has no left-hand side."
  } else {
    "You provided {.obj_type_friendly {fmla}}."
  }

  abort(
    c(
      "Each argument to {.fun dagify} must be a two-sided formula.",
      "x" = detail,
      "i" = "For example: {.code dagify(y ~ x + z, x ~ z)}."
    ),
    error_class = "ggdag_type_error",
    call = call
  )
}

validate_dag_formula <- function(fmla, call = rlang::caller_env()) {
  vars <- all.vars(fmla, unique = FALSE)

  if (length(vars) >= 2) {
    lhs <- vars[1]
    rhs <- vars[-1]

    # Check for self-loops
    if (lhs %in% rhs) {
      abort(
        c(
          "Self-loops are not allowed in DAGs.",
          "x" = "Variable {.val {lhs}} cannot depend on itself.",
          "i" = "Remove the self-referencing formula."
        ),
        error_class = "ggdag_dag_error",
        call = call
      )
    }
  }

  invisible(TRUE)
}

validate_dag_inputs <- function(
  fmlas,
  exposure = NULL,
  outcome = NULL,
  latent = NULL,
  call = rlang::caller_env()
) {
  # Every argument must be a two-sided formula before anything indexes into it.
  # A plain loop keeps the condition itself at the top of the chain, rather than
  # under a purrr indexing wrapper.
  for (fmla in fmlas) {
    validate_dag_formula_type(fmla, call = call)
  }

  # Validate each formula, in a plain loop for the same reason
  for (fmla in fmlas) {
    validate_dag_formula(fmla, call = call)
  }

  # Check that exposure and outcome are different
  if (!is.null(exposure) && !is.null(outcome)) {
    if (any(exposure %in% outcome)) {
      abort(
        c(
          "A variable cannot be both exposure and outcome.",
          "x" = "Found: {.val {intersect(exposure, outcome)}}"
        ),
        error_class = "ggdag_dag_error"
      )
    }
  }

  # Check that latent variables aren't also exposure or outcome
  if (!is.null(latent)) {
    if (!is.null(exposure) && any(latent %in% exposure)) {
      abort(
        c(
          "Latent variables cannot also be exposures.",
          "x" = "Found: {.val {intersect(latent, exposure)}}"
        ),
        error_class = "ggdag_dag_error"
      )
    }
    if (!is.null(outcome) && any(latent %in% outcome)) {
      abort(
        c(
          "Latent variables cannot also be outcomes.",
          "x" = "Found: {.val {intersect(latent, outcome)}}"
        ),
        error_class = "ggdag_dag_error"
      )
    }
  }

  # Collect all variables mentioned in formulas
  all_vars_in_dag <- unique(unlist(purrr::map(fmlas, ~ all.vars(.x))))

  # Validate that exposure, outcome, and latent are in the DAG
  if (!is.null(exposure) && !all(exposure %in% all_vars_in_dag)) {
    missing <- setdiff(exposure, all_vars_in_dag)
    abort(
      c(
        "Exposure variable(s) not found in DAG.",
        "x" = "Missing: {.val {missing}}",
        "i" = "Available variables: {.val {all_vars_in_dag}}"
      ),
      error_class = "ggdag_missing_error"
    )
  }

  if (!is.null(outcome) && !all(outcome %in% all_vars_in_dag)) {
    missing <- setdiff(outcome, all_vars_in_dag)
    abort(
      c(
        "Outcome variable(s) not found in DAG.",
        "x" = "Missing: {.val {missing}}",
        "i" = "Available variables: {.val {all_vars_in_dag}}"
      ),
      error_class = "ggdag_missing_error"
    )
  }

  if (!is.null(latent) && !all(latent %in% all_vars_in_dag)) {
    missing <- setdiff(latent, all_vars_in_dag)
    abort(
      c(
        "Latent variable(s) not found in DAG.",
        "x" = "Missing: {.val {missing}}",
        "i" = "Available variables: {.val {all_vars_in_dag}}"
      ),
      error_class = "ggdag_missing_error"
    )
  }

  invisible(TRUE)
}

#' Mark an edge as curved in dagify formulas
#'
#' Use `curved()` inside [dagify()] formulas to specify per-edge curvature.
#' This function should only be used inside `dagify()` formulas; calling it
#' directly will result in an error, similar to [dplyr::n()].
#'
#' @param var A variable name (unquoted) representing the parent node.
#' @param curvature A numeric curvature value. Positive values curve edges
#'   in one direction, negative in the other. Default is `0.3`.
#'
#' @section Curvature sign convention:
#' Per-edge curvature is drawn by the **ggarrow** edge engine only. Set it with
#' `edge_engine = "ggarrow"` on [geom_dag()], [ggdag()], and the quick plots
#' that take `edge_engine`, or globally, for every quick plot, with
#' `ggdag_options_set(edge_engine = "ggarrow")`; the default
#' **ggraph** engine draws every edge with the curvature of its own edge type
#' and warns when it is handed a per-edge value it cannot draw.
#'
#' ggarrow follows the `grid::curveGrob()` convention, so positive curvature
#' curves *below* (to the right of) a left-to-right edge and negative curvature
#' curves *above* it. ggdag passes the value through untouched.
#'
#' A bidirected edge has no direction of its own, so ggdag draws it from the
#' endpoint dagitty stores first. Naming its endpoints the other way round,
#' as in `curve_edge(dag, "y", "x", 0.5)` for an edge stored as `x <-> y`,
#' curves the edge to the same side of the page: the sign is flipped to match
#' the direction the edge is drawn in.
#'
#' Curving one edge leaves the others alone. An edge you do not curve keeps an
#' unset (`NA`) curvature rather than a zero, and each layer decides what that
#' means: a directed layer draws it as a chord, and a bidirected layer draws
#' it at the layer's own curvature, so it keeps the arc a bidirected edge is
#' read by. An unset curvature is also the one a routed edge is free to detour
#' around a node in its way; an explicit `0` pins an edge straight through
#' whatever sits on it. See the `edge_route` option in [ggdag_options_set()].
#'
#' @return This function is not intended to be called directly. It is detected
#'   in the formula AST by [dagify()].
#'
#' @examples
#' # Curve the edge from m to y
#' dagify(
#'   y ~ x + curved(m, 0.5),
#'   m ~ x
#' )
#'
#' @export
curved <- function(var, curvature = 0.3) {
  abort(
    c(
      "{.fun curved} can only be used inside {.fun dagify} formulas.",
      "i" = 'Example: {.code dagify(y ~ x + curved(m, 0.5))}'
    ),
    error_class = "ggdag_error"
  )
}

#' Add or update curvature for a single edge
#'
#' `curve_edge()` sets the curvature for a single edge on a `dagitty` or
#' `tidy_dagitty` object. Use [set_curve_edges()] to set multiple edges at once.
#'
#' @param .dag A `dagitty` or `tidy_dagitty` object.
#' @param from Character. The name of the source node.
#' @param to Character. The name of the target node.
#' @param curvature Numeric. The curvature value for the edge.
#'
#' @inheritSection curved Curvature sign convention
#'
#' @return The modified `.dag` object with updated curvature.
#'
#' @examples
#' dag <- dagify(y ~ x + m, m ~ x)
#' dag <- curve_edge(dag, from = "m", to = "y", curvature = 0.5)
#'
#' @export
curve_edge <- function(.dag, from, to, curvature = 0.3) {
  UseMethod("curve_edge")
}

# A string of dagitty syntax is parsed, and anything else that is not a DAG
# gets the package's type error from `pull_dag()`
#' @export
curve_edge.default <- function(.dag, from, to, curvature = 0.3) {
  curve_edge(pull_dag(.dag), from = from, to = to, curvature = curvature)
}

#' @export
curve_edge.dagitty <- function(.dag, from, to, curvature = 0.3) {
  node_names <- names(.dag)
  if (!from %in% node_names) {
    abort(
      c(
        "{.arg from} must be a valid node name.",
        "x" = "{.val {from}} is not in the DAG."
      ),
      error_class = "ggdag_dag_error"
    )
  }
  if (!to %in% node_names) {
    abort(
      c(
        "{.arg to} must be a valid node name.",
        "x" = "{.val {to}} is not in the DAG."
      ),
      error_class = "ggdag_dag_error"
    )
  }
  validate_edges_exist(.dag, from, to)

  # Curvature is kept in an attribute of its own rather than written to the
  # DAG as a dagitty edge control point. Besides being a relative measure
  # rather than an absolute coordinate, a control point at x = 0 does not
  # survive dagitty's DOT writer (see `ctrl_point_to_curvature()` in
  # R/tidy_dag.R), so a curve set here would silently straighten.
  curved_edges <- attr(.dag, "curved_edges") %||%
    tibble::tibble(
      name = character(),
      to = character(),
      edge_curvature = numeric()
    )

  # An edge keeps one record, so that curving it a second time replaces the
  # first curvature rather than sitting behind it. A bidirected edge has no
  # direction, so its record may have been written with the endpoints the other
  # way round, and the record is rewritten in the orientation named here.
  existing <- curved_edges$name == from & curved_edges$to == to
  if (!any(existing) && is_undirected_pair(.dag, from, to)) {
    existing <- curved_edges$name == to & curved_edges$to == from
  }

  if (any(existing)) {
    curved_edges$name[existing] <- from
    curved_edges$to[existing] <- to
    curved_edges$edge_curvature[existing] <- curvature
  } else {
    curved_edges <- dplyr::bind_rows(
      curved_edges,
      tibble::tibble(name = from, to = to, edge_curvature = curvature)
    )
  }

  attr(.dag, "curved_edges") <- curved_edges
  .dag
}

#' @export
curve_edge.tidy_dagitty <- function(.dag, from, to, curvature = 0.3) {
  dag <- pull_dag(.dag)
  dag <- curve_edge.dagitty(dag, from = from, to = to, curvature = curvature)
  update_dag(.dag) <- dag

  dag_data <- pull_dag_data(.dag)
  dag_data$edge_curvature <- NULL
  dag_data$edge_curvature <- match_edge_curvature(
    dag_data,
    attr(dag, "curved_edges")
  )
  update_dag_data(.dag) <- dag_data

  .dag
}

#' Set curvature for multiple edges at once
#'
#' `set_curve_edges()` replaces all edge curvatures on a `dagitty` or
#' `tidy_dagitty` object from a data frame. Use [curve_edge()] to set a
#' single edge.
#'
#' @param .dag A `dagitty` or `tidy_dagitty` object.
#' @param edges A data frame with columns `from`, `to`, and `curvature`.
#'
#' @inheritSection curved Curvature sign convention
#'
#' @return The modified `.dag` object with updated curvatures.
#'
#' @examples
#' dag <- dagify(y ~ x + m, m ~ x)
#' edges <- data.frame(
#'   from = c("x", "m"),
#'   to = c("y", "y"),
#'   curvature = c(0.3, -0.4)
#' )
#' dag <- set_curve_edges(dag, edges)
#'
#' @export
set_curve_edges <- function(.dag, edges) {
  UseMethod("set_curve_edges")
}

# see `curve_edge.default()`
#' @export
set_curve_edges.default <- function(.dag, edges) {
  set_curve_edges(pull_dag(.dag), edges = edges)
}

#' @export
set_curve_edges.dagitty <- function(.dag, edges) {
  required_cols <- c("from", "to", "curvature")
  missing_cols <- setdiff(required_cols, names(edges))
  if (length(missing_cols) > 0) {
    abort(
      c(
        "{.arg edges} must have columns {.val {required_cols}}.",
        "x" = "Missing: {.val {missing_cols}}."
      ),
      error_class = "ggdag_type_error"
    )
  }

  node_names <- names(.dag)
  invalid_from <- setdiff(edges$from, node_names)
  if (length(invalid_from) > 0) {
    abort(
      c(
        "Invalid node names in {.arg from}.",
        "x" = "{.val {invalid_from}} not in the DAG."
      ),
      error_class = "ggdag_dag_error"
    )
  }
  invalid_to <- setdiff(edges$to, node_names)
  if (length(invalid_to) > 0) {
    abort(
      c(
        "Invalid node names in {.arg to}.",
        "x" = "{.val {invalid_to}} not in the DAG."
      ),
      error_class = "ggdag_dag_error"
    )
  }
  keys <- edge_keys(.dag)
  validate_edges_exist(.dag, edges$from, edges$to, keys = keys)
  validate_edges_distinct(.dag, edges$from, edges$to, keys = keys)

  curved_edges <- tibble::tibble(
    name = edges$from,
    to = edges$to,
    edge_curvature = edges$curvature
  )

  attr(.dag, "curved_edges") <- curved_edges
  .dag
}

#' @export
set_curve_edges.tidy_dagitty <- function(.dag, edges) {
  dag <- pull_dag(.dag)
  dag <- set_curve_edges.dagitty(dag, edges)
  update_dag(.dag) <- dag

  curved_edges <- attr(dag, "curved_edges")
  dag_data <- pull_dag_data(.dag)

  # Remove existing edge_curvature and re-match
  dag_data$edge_curvature <- NULL
  dag_data$edge_curvature <- match_edge_curvature(dag_data, curved_edges)
  update_dag_data(.dag) <- dag_data

  .dag
}

#' Match recorded curvatures to the edge rows of a tidy DAG
#'
#' A bidirected edge is stored by dagitty in the order it was written, which is
#' not always the order the curvature was recorded in: `dagify()` records a
#' `curved()` term as (parent, child), and a user calling [curve_edge()] may
#' name either endpoint first. Matching a bidirected edge in both orientations
#' keeps the curvature the user asked for. Curvature is measured relative to the
#' direction the edge is drawn in, so a match found the other way round has its
#' sign flipped and the arc keeps the side of the page it was asked for.
#'
#' @param dag_data The data of a `tidy_dagitty`.
#' @param curved_edges A tibble of `name`, `to`, and `edge_curvature`.
#' @return A numeric vector, one value per row of `dag_data`, `NA` where no
#'   curvature was recorded.
#' @noRd
match_edge_curvature <- function(dag_data, curved_edges) {
  recorded <- edge_pair_key(curved_edges$name, curved_edges$to)
  curvature <- curved_edges$edge_curvature[
    match(edge_pair_key(dag_data$name, dag_data$to), recorded)
  ]

  swapped <- match(edge_pair_key(dag_data$to, dag_data$name), recorded)
  reversed <- is_bidirected_edge(dag_data) & is.na(curvature) & !is.na(swapped)
  curvature[reversed] <- -curved_edges$edge_curvature[swapped[reversed]]

  curvature
}

edge_pair_key <- function(from, to) {
  ifelse(is.na(from) | is.na(to), NA_character_, paste(from, to, sep = "\r"))
}

# Rows holding a bidirected edge. Bidirected edges keep whatever curvature they
# were given rather than being flattened with the directed ones, so that the
# arc an edge layer draws them with survives another edge being curved.
is_bidirected_edge <- function(dag_data) {
  !is.na(dag_data$to) &
    !is.na(dag_data$direction) &
    dag_data$direction == "<->"
}

#' Does a pair of node names name a bidirected or undirected edge?
#'
#' Such an edge has no direction of its own, so either orientation of its
#' endpoints names it, and a curvature recorded for one orientation is a
#' curvature for the other.
#'
#' @param .dag A `dagitty` object.
#' @param from,to Length-one character vectors of node names.
#' @return A length-one logical vector.
#' @noRd
is_undirected_pair <- function(.dag, from, to) {
  .edges <- dagitty::edges(.dag)
  if (nrow(.edges) == 0) {
    return(FALSE)
  }

  any(
    .edges$e %in%
      c("<->", "--") &
      ((.edges$v == from & .edges$w == to) |
        (.edges$v == to & .edges$w == from))
  )
}

#' Check that every requested edge is actually in the DAG
#'
#' Curvature is stored per edge, so a pair of node names that names no edge
#' would set the curvature of nothing while still flattening every other edge to
#' zero curvature. Bidirected and undirected edges have no direction, so either
#' orientation of one names the same edge.
#'
#' @param .dag A `dagitty` object.
#' @param from,to Character vectors of node names, paired element by element.
#' @param call The calling environment, for the error message.
#' @param keys The edge keys of `.dag`, from `edge_keys()`.
#' @return `TRUE`, invisibly.
#' @noRd
validate_edges_exist <- function(
  .dag,
  from,
  to,
  call = rlang::caller_env(),
  keys = edge_keys(.dag)
) {
  from <- as.character(from)
  to <- as.character(to)

  # the DAG's edges are read once here rather than once per pair, so that a
  # large `edges` data frame does not turn into a scan per row
  directed <- edge_pair_key(from, to) %in% keys$directed
  symmetric <- edge_pair_key(pmin(from, to), pmax(from, to)) %in%
    keys$undirected

  found <- directed | symmetric
  if (all(found)) {
    return(invisible(TRUE))
  }

  missing_edges <- paste(from[!found], "->", to[!found])
  abort(
    c(
      "{length(missing_edges)} edge{?s} not found in the DAG.",
      "x" = "Missing: {.val {missing_edges}}",
      "i" = "Did you swap {.arg from} and {.arg to}?"
    ),
    error_class = "ggdag_dag_error",
    call = call
  )
}

#' One key per edge of a DAG
#'
#' Both kinds of key come from a single read of the DAG's edges, since asking
#' dagitty for them costs a call into its JavaScript engine and the two
#' validators that consult them run back to back.
#'
#' A directed edge is named in its own direction only, so its endpoints go into
#' its key in the order the DAG holds them. A bidirected or undirected edge has
#' no direction of its own, so its endpoints go into its key in a fixed order
#' and a pair named either way round is looked up under the same key.
#'
#' @param .dag A `dagitty` object.
#' @return A list of the `directed` and `undirected` keys, both character and
#'   empty when the DAG has no edge of that kind.
#' @noRd
edge_keys <- function(.dag) {
  .edges <- dagitty::edges(.dag)
  # dagitty returns a zero-column data frame for a DAG with no edges
  if (nrow(.edges) == 0 || ncol(.edges) == 0) {
    return(list(directed = character(), undirected = character()))
  }

  v <- as.character(.edges$v)
  w <- as.character(.edges$w)
  directed <- .edges$e == "->"
  symmetric <- .edges$e %in% c("<->", "--")

  list(
    directed = keys_or_empty(v[directed], w[directed]),
    undirected = keys_or_empty(
      pmin(v[symmetric], w[symmetric]),
      pmax(v[symmetric], w[symmetric])
    )
  )
}

#' @rdname edge_keys
#' @noRd
keys_or_empty <- function(from, to) {
  if (length(from) == 0) {
    return(character())
  }

  edge_pair_key(from, to)
}

#' Check that no edge is named twice
#'
#' An edge keeps one curvature, so a data frame that names the same edge twice
#' asks for two. A bidirected or undirected edge has no direction of its own, so
#' the two orientations of one name the same edge.
#'
#' @param .dag A `dagitty` object.
#' @param from,to Character vectors of node names, paired element by element.
#' @param call The calling environment, for the error message.
#' @param keys The edge keys of `.dag`, from `edge_keys()`.
#' @return `TRUE`, invisibly.
#' @noRd
validate_edges_distinct <- function(
  .dag,
  from,
  to,
  call = rlang::caller_env(),
  keys = edge_keys(.dag)
) {
  from <- as.character(from)
  to <- as.character(to)

  # the DAG's edges are read once here rather than once per pair, so that a
  # large `edges` data frame does not turn into a scan per row
  either_way <- edge_pair_key(pmin(from, to), pmax(from, to))
  is_undirected <- either_way %in% keys$undirected

  row_keys <- ifelse(is_undirected, either_way, edge_pair_key(from, to))
  repeated_rows <- duplicated(row_keys)
  if (!any(repeated_rows)) {
    return(invisible(TRUE))
  }

  named <- ifelse(
    is_undirected,
    paste(pmin(from, to), "<->", pmax(from, to)),
    paste(from, "->", to)
  )
  repeated <- unique(named[repeated_rows])

  abort(
    c(
      "{length(repeated)} edge{?s} named more than once in {.arg edges}.",
      "x" = "Repeated: {.val {repeated}}",
      "i" = "An edge takes one curvature, and a bidirected edge is the same \\
             edge whichever way round it is named."
    ),
    error_class = "ggdag_dag_error",
    call = call
  )
}

#' Extract curved edge specifications from formula list
#'
#' Walks the AST of each formula to find `curved()` calls and extracts
#' the variable name and curvature value.
#'
#' @param fmlas A list of formulas from `dagify()`.
#' @return A tibble with columns `name`, `to`, and `edge_curvature`.
#'   Empty tibble if no `curved()` calls are found.
#' @noRd
extract_curved_edges <- function(fmlas) {
  rows <- list()
  for (fmla in fmlas) {
    # the node names, not the deparsed left-hand side: a backticked name
    # deparses with its backticks, and the DAG holds the bare name
    lhs <- dag_term_names(fmla[[2]])
    rhs <- fmla[[3]]
    curved_calls <- find_curved_calls(rhs)
    for (cc in curved_calls) {
      rows <- c(
        rows,
        list(tibble::tibble(
          name = cc$var,
          to = lhs,
          edge_curvature = cc$curvature
        ))
      )
    }
  }

  if (length(rows) == 0) {
    return(tibble::tibble(
      name = character(),
      to = character(),
      edge_curvature = numeric()
    ))
  }

  dplyr::bind_rows(rows)
}

#' Name the function a call invokes
#'
#' A call head is not always a symbol: `ggdag::curved(m, 0.5)` has a `::` call
#' as its head, and `as.character()` on that returns three elements, which is a
#' hard error in `if ()`. Namespace-qualified `curved()` names the same
#' function, so it resolves to `"curved"`; any other non-symbol head resolves to
#' the empty string, which matches nothing.
#'
#' @param expr A call.
#' @return A length-one character vector.
#' @noRd
call_fn_name <- function(expr) {
  fn <- expr[[1]]

  if (is.name(fn)) {
    return(as.character(fn))
  }

  is_ggdag_qualified <- is.call(fn) &&
    length(fn) == 3 &&
    identical(fn[[1]], quote(`::`)) &&
    identical(fn[[2]], quote(ggdag)) &&
    is.name(fn[[3]])

  if (is_ggdag_qualified) {
    return(as.character(fn[[3]]))
  }

  ""
}

#' Recursively find curved() calls in a formula expression
#' @noRd
find_curved_calls <- function(expr) {
  if (!is.call(expr)) {
    return(list())
  }

  fn_name <- call_fn_name(expr)

  if (fn_name == "curved") {
    var_name <- as.character(expr[[2]])
    curvature <- if (length(expr) >= 3) {
      raw <- expr[[3]]
      val <- if (is.numeric(raw)) {
        raw
      } else if (
        is.call(raw) &&
          identical(raw[[1]], as.name("-")) &&
          length(raw) == 2 &&
          is.numeric(raw[[2]])
      ) {
        -raw[[2]]
      } else {
        abort(
          c(
            "{.arg curvature} in {.fn curved} must be a numeric literal.",
            "i" = "Example: {.code curved(x, 0.5)} or {.code curved(x, -0.3)}"
          ),
          error_class = "ggdag_type_error"
        )
      }
      val
    } else {
      0.3
    }
    return(list(list(var = var_name, curvature = curvature)))
  }

  # Recurse into sub-expressions (e.g., `+`, `~`)
  results <- list()
  for (i in seq_along(expr)[-1]) {
    results <- c(results, find_curved_calls(expr[[i]]))
  }
  results
}

#' Strip curved() wrappers from a formula
#'
#' Recursively walks the formula AST and replaces `curved(x, ...)` with `x`,
#' producing a formula without `curved()` wrappers for `formula2char()`.
#'
#' @param fmla A formula that may contain `curved()` calls.
#' @return The formula with `curved()` wrappers removed.
#' @noRd
strip_curved <- function(fmla) {
  fmla[[3]] <- strip_curved_expr(fmla[[3]])
  fmla
}

#' Recursively strip curved() from an expression
#' @noRd
strip_curved_expr <- function(expr) {
  if (!is.call(expr)) {
    return(expr)
  }

  fn_name <- call_fn_name(expr)
  if (fn_name == "curved") {
    return(expr[[2]])
  }

  # Recurse into sub-expressions
  for (i in seq_along(expr)[-1]) {
    expr[[i]] <- strip_curved_expr(expr[[i]])
  }
  expr
}

get_dagitty_edges <- function(.dag) {
  # `edge_ctrl_x` is never exactly 0: dagitty drops an edge control point at
  # that coordinate when it writes the DAG out (see `ctrl_point_to_curvature()`
  # in R/tidy_dag.R).
  .edges <- dagitty::edges(.dag)

  # Handle empty edges (DAG with no edges)
  if (nrow(.edges) == 0 || ncol(.edges) == 0) {
    return(tibble::tibble(
      name = character(),
      to = character(),
      direction = character(),
      edge_ctrl_x = numeric(),
      edge_ctrl_y = numeric()
    ))
  }

  .edges |>
    dplyr::rename(
      name = "v",
      to = "w",
      direction = "e",
      edge_ctrl_x = "x",
      edge_ctrl_y = "y"
    )
}

edges2df <- function(.edges) {
  # a DAG with no edges at all can arrive with an all-`NA` logical `to` column,
  # which cannot bind to the character `to` of the node-only rows below, so the
  # edge frame is coerced before the two are combined
  .to <- as.character(.edges$to)
  no_outgoing_edges <- unique(.to[!(.to %in% .edges$name)])
  no_outgoing_edges <- no_outgoing_edges[!is.na(no_outgoing_edges)]
  dplyr::bind_rows(
    dplyr::mutate(.edges, to = .to),
    tibble::tibble(
      name = no_outgoing_edges,
      to = rep(NA_character_, length(no_outgoing_edges))
    )
  )
}

#' Add node-only rows for nodes that take part in no edge
#'
#' The time-ordering pipeline works from an edge list, which never mentions
#' isolated nodes. Adding them as `to = NA` rows is how the rest of the pipeline
#' already represents nodes without outgoing edges.
#'
#' @param .edges_df A data frame with `name` and `to` columns.
#' @param .nodes A character vector of every node in the DAG.
#' @return `.edges_df`, with a row added for each node it did not mention.
#' @noRd
add_isolated_nodes <- function(.edges_df, .nodes) {
  isolated <- setdiff(.nodes, all_node_names(.edges_df))
  if (length(isolated) == 0) {
    return(.edges_df)
  }

  dplyr::bind_rows(
    .edges_df,
    tibble::tibble(name = isolated, to = rep(NA_character_, length(isolated)))
  )
}
