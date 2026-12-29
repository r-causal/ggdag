# relations functions handle edge cases

    Code
      expr
    Condition <ggdag_dag_error>
      Error in `dagify()`:
      ! Self-loops are not allowed in DAGs.
      x Variable "x" cannot depend on itself.
      i Remove the self-referencing formula.

---

    Code
      expr
    Condition <ggdag_missing_nodes_error>
      Error in `node_children()`:
      ! Every node in `.var` must be in the DAG.
      x Not in the DAG: "z".
      i Nodes in the DAG: "x" and "y".

