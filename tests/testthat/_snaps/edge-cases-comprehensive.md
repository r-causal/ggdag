# dag_label edge cases

    Code
      expr
    Condition <ggdag_warning>
      Warning in `dag_label()`:
      No labels were given, and the DAG has none to reuse.
    Output
      # DAG:
      # A `dagitty` DAG with: 2 nodes and 1 edge
      #
      # Data:
      # A tibble: 2 x 7
        name      x     y direction to     xend  yend
        <chr> <int> <int> <fct>     <chr> <int> <int>
      1 x         1     0 ->        y         2     0
      2 y         2     0 <NA>      <NA>     NA    NA
      #
      # i Use `pull_dag()` to retrieve the DAG object and `pull_dag_data()` for the data frame

# pull functions edge cases

    Code
      expr
    Condition <ggdag_type_error>
      Error in `pull_dag()`:
      ! `pull_dag()` requires a <tidy_dagitty> or <dagitty> object or a single string of dagitty syntax.
      x You provided a <data.frame> object.

# tidy_dag additional edge cases

    Code
      expr
    Condition <ggdag_type_error>
      Error in `tidy_dagitty()`:
      ! Input must be a <dagitty> object or a single string of dagitty syntax.
      x You provided a <data.frame> object.

---

    Code
      expr
    Condition <ggdag_type_error>
      Error in `pull_dag()`:
      ! `pull_dag()` requires a <tidy_dagitty> or <dagitty> object or a single string of dagitty syntax.
      x You provided a <list> object.

---

    Code
      expr
    Condition <ggdag_type_error>
      Error in `pull_dag_data()`:
      ! `pull_dag_data()` requires a <tidy_dagitty> or <dagitty> object or a single string of dagitty syntax.
      x You provided a <list> object.

