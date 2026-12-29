# control_for handles non-existent nodes

    Code
      expr
    Condition <ggdag_missing_nodes_error>
      Error in `control_for()`:
      ! Every node in `var` must be in the DAG.
      x Not in the DAG: "non_existent".
      i Nodes in the DAG: "x", "y", and "z".

---

    Code
      expr
    Condition <ggdag_missing_nodes_error>
      Error in `control_for()`:
      ! Every node in `var` must be in the DAG.
      x Not in the DAG: "non_existent".
      i Nodes in the DAG: "x", "y", and "z".

# dag_adjustment_sets handles edge cases

    Code
      expr
    Condition <ggdag_failed_to_close_backdoor_warning>
      Warning in `dag_adjustment_sets()`:
      No adjustment set closes every backdoor path.
      ! Common reasons include:
      * The graph has a cycle.
      * A bidirected edge, which marks an unmeasured common cause, joins the exposure and the outcome.
      * Variables needed to close the backdoor paths are latent (unmeasured).

# is_collider and is_downstream_collider work correctly

    Code
      expr
    Condition <ggdag_missing_nodes_error>
      Error in `is_collider()`:
      ! Every node in `.var` must be in the DAG.
      x Not in the DAG: "non_existent".
      i Nodes in the DAG: "m", "w", "x", "y", and "z".

---

    Code
      expr
    Condition <ggdag_missing_nodes_error>
      Error in `is_downstream_collider()`:
      ! Every node in `.var` must be in the DAG.
      x Not in the DAG: "non_existent".
      i Nodes in the DAG: "m", "w", "x", "y", and "z".

