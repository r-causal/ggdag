# node_d*() name the offending argument when a node is missing

    Code
      expr
    Condition <ggdag_missing_nodes_error>
      Error in `node_dconnected()`:
      ! Every node in `from` and `to` must be in the DAG.
      x Not in the DAG: "nope".
      i Nodes in the DAG: "m", "x", and "y".

---

    Code
      expr
    Condition <ggdag_missing_nodes_error>
      Error in `node_dseparated()`:
      ! Every node in `from` and `to` must be in the DAG.
      x Not in the DAG: "nope".
      i Nodes in the DAG: "m", "x", and "y".

---

    Code
      expr
    Condition <ggdag_missing_nodes_error>
      Error in `node_drelationship()`:
      ! Every node in `controlling_for` must be in the DAG.
      x Not in the DAG: "nope".
      i Nodes in the DAG: "m", "x", and "y".

