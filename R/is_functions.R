#' Test DAG properties
#'
#' @description
#' These functions test various properties of DAGs:
#' - `is_acyclic()` tests whether a DAG is acyclic
#' - `is_adjustment_set()` tests whether a set of variables is a valid adjustment set
#' - `is_d_separated()` tests whether two sets of variables are d-separated
#' - `is_d_connected()` tests whether two sets of variables are d-connected
#'
#' @inheritParams dag_params
#' @inheritParams path_params
#' @param Z The set of variables `is_adjustment_set()` tests, as a character
#'   vector of variable names, or `NULL` for the empty set.
#'
#' @return A logical value indicating whether the tested property holds
#'
#' @examples
#' dag <- dagify(
#'   y ~ x + z,
#'   x ~ z,
#'   exposure = "x",
#'   outcome = "y"
#' )
#'
#' is_acyclic(dag)
#' is_adjustment_set(dag, "z")
#' is_d_separated(dag, "x", "y", "z")
#' is_d_connected(dag, "x", "y")
#'
#' @name is_dag_properties
NULL

#' @rdname is_dag_properties
#' @export
is_acyclic <- function(.dag) {
  .dag <- pull_dag(.dag)
  if (dagitty::graphType(.dag) != "dag") {
    return(dagitty::isAcyclic(.dag))
  }
  directed_edges_acyclic(.dag)
}

#' Whether the directed edges of a DAG form no cycle
#'
#' Kahn's topological sort: a queue holds the nodes no remaining directed
#' edge points into, and taking a node off it removes the edges it sends,
#' which can free its children. The edges form a cycle exactly when some
#' nodes never reach the queue. Every node and every edge is handled once,
#' where `dagitty::isAcyclic()` can take more than a minute on a densely
#' joined DAG of a few dozen nodes. Only directed edges can form a cycle, as
#' for `dagitty::isAcyclic()`.
#'
#' @param .dag A `dagitty` object of graph type `"dag"`.
#' @return `TRUE` or `FALSE`.
#' @noRd
directed_edges_acyclic <- function(.dag) {
  dag_edges <- dagitty::edges(.dag)
  directed <- dag_edges$e == "->"
  if (!any(directed)) {
    return(TRUE)
  }

  nodes <- names(.dag)
  n <- length(nodes)
  from <- match(as.character(dag_edges$v[directed]), nodes)
  to <- match(as.character(dag_edges$w[directed]), nodes)
  children <- split(to, factor(from, levels = seq_len(n)))

  # Each node waits on the directed edges that point into it. dagitty holds
  # an edge between two nodes once, so removing a node's edges below takes
  # one from each child's count
  waiting <- tabulate(to, n)
  queue <- integer(n)
  ready <- which(waiting == 0L)
  queue[seq_along(ready)] <- ready
  tail <- length(ready)
  head <- 0L
  while (head < tail) {
    head <- head + 1L
    kids <- children[[queue[[head]]]]
    if (length(kids) == 0L) {
      next
    }
    waiting[kids] <- waiting[kids] - 1L
    freed <- kids[waiting[kids] == 0L]
    queue[tail + seq_along(freed)] <- freed
    tail <- tail + length(freed)
  }

  tail == n
}

#' @rdname is_dag_properties
#' @export
is_adjustment_set <- function(.dag, Z, exposure = NULL, outcome = NULL) {
  .dag <- pull_dag(.dag)
  endpoints <- resolve_endpoints(.dag, exposure, outcome)
  dagitty::isAdjustmentSet(
    .dag,
    Z,
    exposure = endpoints$exposure,
    outcome = endpoints$outcome
  )
}

# Helper function to handle from/to/controlling_for arguments
.prepare_d_separation_args <- function(
  .dag,
  from,
  to,
  controlling_for,
  call = rlang::caller_env()
) {
  # Handle NULL values for from/to using exposure/outcome
  if (is.null(from)) {
    from <- dagitty::exposures(.dag)
  }
  if (is.null(to)) {
    to <- dagitty::outcomes(.dag)
  }

  if (is_empty_or_null(from) || is_empty_or_null(to)) {
    abort(
      c(
        "Both {.arg from} and {.arg to} must be set.",
        "i" = "Pass them directly, or set an exposure and an outcome on the DAG for them to default to."
      ),
      error_class = "ggdag_missing_error",
      call = call
    )
  }

  validate_nodes_exist(.dag, c(from, to), arg = c("from", "to"), call = call)

  # dagitty checks each element of `Z` on its own, so a list element holding
  # more than one name must be flattened first
  controlling_for <- flatten_node_names(controlling_for)
  if (!is.null(controlling_for)) {
    validate_nodes_exist(
      .dag,
      controlling_for,
      arg = "controlling_for",
      call = call
    )
  }

  Z <- if (is.null(controlling_for)) {
    list()
  } else {
    as.list(controlling_for)
  }

  list(from = from, to = to, Z = Z)
}

#' @rdname is_dag_properties
#' @export
is_d_separated <- function(
  .dag,
  from = NULL,
  to = NULL,
  controlling_for = NULL
) {
  .dag <- pull_dag(.dag)
  args <- .prepare_d_separation_args(.dag, from, to, controlling_for)
  dagitty::dseparated(.dag, args$from, args$to, args$Z)
}

#' @rdname is_dag_properties
#' @export
is_d_connected <- function(
  .dag,
  from = NULL,
  to = NULL,
  controlling_for = NULL
) {
  .dag <- pull_dag(.dag)
  args <- .prepare_d_separation_args(.dag, from, to, controlling_for)
  dagitty::dconnected(.dag, args$from, args$to, args$Z)
}

#' Test node properties
#'
#' @description
#' These functions test various properties of nodes in a DAG:
#' - `is_exogenous()` tests whether a variable is exogenous (has no parents)
#' - `is_instrumental()` tests whether a variable is instrumental
#' - `is_exposure()`, `is_outcome()`, `is_latent()` test variable status
#'
#' @inheritParams dag_params
#' @param .var A character string specifying the variable to test
#' @param exposure,outcome For `is_instrumental()`, a single exposure and a
#'   single outcome variable name. Instrumental variables need exactly one of
#'   each. If `NULL`, the default, the DAG's exposure or outcome is used, which
#'   must then be a single variable.
#'
#' @return A logical value indicating whether the tested property holds
#'
#' @examples
#' dag <- dagify(
#'   y ~ x + z,
#'   x ~ z,
#'   exposure = "x",
#'   outcome = "y",
#'   latent = "z"
#' )
#'
#' is_exogenous(dag, "z")
#' is_exposure(dag, "x")
#' is_outcome(dag, "y")
#' is_latent(dag, "z")
#'
#' @name is_node_properties
NULL

#' @rdname is_node_properties
#' @export
is_exogenous <- function(.dag, .var) {
  .dag <- pull_dag(.dag)
  validate_nodes_exist(.dag, .var, arg = ".var")
  .var %in% dagitty::exogenousVariables(.dag)
}

#' @rdname is_node_properties
#' @export
is_instrumental <- function(.dag, .var, exposure = NULL, outcome = NULL) {
  .dag <- pull_dag(.dag)
  validate_nodes_exist(.dag, .var, arg = ".var")

  endpoints <- resolve_single_endpoints(.dag, exposure, outcome)

  ivs <- dagitty::instrumentalVariables(
    .dag,
    exposure = endpoints$exposure,
    outcome = endpoints$outcome
  )
  if (length(ivs) == 0) {
    return(FALSE)
  }

  # each result names the instrument in `I` and, for an instrument that holds
  # only conditionally, its conditioning set in `Z`. A conditioning variable
  # is required for the instrument to work, not an instrument itself
  purrr::some(ivs, \(iv) .var %in% iv$I)
}

#' @rdname is_node_properties
#' @export
is_exposure <- function(.dag, .var) {
  .dag <- pull_dag(.dag)
  validate_nodes_exist(.dag, .var, arg = ".var")
  .var %in% dagitty::exposures(.dag)
}

#' @rdname is_node_properties
#' @export
is_outcome <- function(.dag, .var) {
  .dag <- pull_dag(.dag)
  validate_nodes_exist(.dag, .var, arg = ".var")
  .var %in% dagitty::outcomes(.dag)
}

#' @rdname is_node_properties
#' @export
is_latent <- function(.dag, .var) {
  .dag <- pull_dag(.dag)
  validate_nodes_exist(.dag, .var, arg = ".var")
  .var %in% dagitty::latents(.dag)
}

#' Test node relationships
#'
#' @description
#' These functions test relationships between nodes in a DAG:
#' - `is_parent()` tests whether `.var` is a parent of `.node`
#' - `is_child()` tests whether `.var` is a child of `.node`
#' - `is_ancestor()` tests whether `.var` is an ancestor of `.node`
#' - `is_descendant()` tests whether `.var` is a descendant of `.node`
#' - `is_adjacent()` tests whether `.var` and `.node` are joined by an edge
#'
#' @inheritParams dag_params
#' @param .var A character string specifying the variable to test
#' @param .node A character string specifying the reference node
#'
#' @return A logical value indicating whether the relationship holds
#'
#' @examples
#' dag <- dagify(
#'   y ~ x + z,
#'   x ~ z
#' )
#'
#' is_parent(dag, "z", "x")
#' is_child(dag, "x", "z")
#' is_ancestor(dag, "z", "y")
#' is_descendant(dag, "y", "z")
#' is_adjacent(dag, "x", "y")
#'
#' @name is_node_relationships
NULL

#' @rdname is_node_relationships
#' @export
is_parent <- function(.dag, .var, .node) {
  .dag <- pull_dag(.dag)
  validate_nodes_exist(.dag, c(.var, .node), arg = c(".var", ".node"))
  .var %in% dagitty::parents(.dag, .node)
}

#' @rdname is_node_relationships
#' @export
is_child <- function(.dag, .var, .node) {
  .dag <- pull_dag(.dag)
  validate_nodes_exist(.dag, c(.var, .node), arg = c(".var", ".node"))
  .var %in% dagitty::children(.dag, .node)
}

#' @rdname is_node_relationships
#' @export
is_ancestor <- function(.dag, .var, .node) {
  .dag <- pull_dag(.dag)
  validate_nodes_exist(.dag, c(.var, .node), arg = c(".var", ".node"))
  ancestors <- dagitty::ancestors(.dag, .node)
  # ancestors includes the node itself, so we need to exclude it
  .var %in% setdiff(ancestors, .node)
}

#' @rdname is_node_relationships
#' @export
is_descendant <- function(.dag, .var, .node) {
  .dag <- pull_dag(.dag)
  validate_nodes_exist(.dag, c(.var, .node), arg = c(".var", ".node"))
  descendants <- dagitty::descendants(.dag, .node)
  # descendants includes the node itself, so we need to exclude it
  .var %in% setdiff(descendants, .node)
}

#' @rdname is_node_relationships
#' @export
is_adjacent <- function(.dag, .var, .node) {
  .dag <- pull_dag(.dag)
  validate_nodes_exist(.dag, c(.var, .node), arg = c(".var", ".node"))
  .var %in% dagitty::adjacentNodes(.dag, .node)
}
