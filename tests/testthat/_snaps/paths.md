# dag_paths() errors informatively without endpoints

    Code
      expr
    Condition <ggdag_missing_error>
      Error in `dag_paths()`:
      ! Both `from` (exposure) and `to` (outcome) must be set.
      i Set them with `dag_paths(dag, from = "x", to = "y")`, or set an exposure and an outcome on the DAG.

