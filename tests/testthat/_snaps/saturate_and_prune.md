# missing edges produce an informative message

    Code
      expr
    Condition <ggdag_missing_edges_error>
      Error in `dag_prune()`:
      ! `edges` must name edges that are in the DAG.
      x Not in the DAG: "y -> x".
      i Name each element of `edges` for its starting node and give its end node as the value, as in `c(x = "y")` for `x -> y`.

# unnamed edges produce an informative message

    Code
      expr
    Condition <ggdag_type_error>
      Error in `dag_prune()`:
      ! Every element of `edges` must be named.
      i Use the form `c("from" = "to")`.

---

    Code
      expr
    Condition <ggdag_type_error>
      Error in `dag_prune()`:
      ! Every element of `edges` must be named.
      i Use the form `c("from" = "to")`.

# dag_prune() reports what a bare spec matched

    Code
      expr
    Condition <ggdag_ambiguous_edge_error>
      Error in `dag_prune()`:
      ! Every edge in `edges` must name one edge.
      x More than one edge matches: "x -> y" and "x <-> y".
      i Name the direction as well, with a data frame such as `data.frame(name = "x", to = "y", direction = "->")`.

