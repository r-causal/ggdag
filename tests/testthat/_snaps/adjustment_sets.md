# dag_adjustment_sets handles no valid adjustment sets with warning

    Code
      expr
    Condition <ggdag_failed_to_close_backdoor_warning>
      Warning in `dag_adjustment_sets()`:
      No adjustment set closes every backdoor path.
      ! Common reasons include:
      * The graph has a cycle.
      * A bidirected edge, which marks an unmeasured common cause, joins the exposure and the outcome.
      * Variables needed to close the backdoor paths are latent (unmeasured).

# adjustment set guards are informative

    Code
      expr
    Condition <ggdag_missing_error>
      Error in `dag_adjustment_sets()`:
      ! Both `exposure` and `outcome` must be set.
      i Set them in `dagify()` or `dagitty::dagitty()`.
      i Or pass `exposure` and `outcome` directly.

---

    Code
      expr
    Condition <ggdag_missing_error>
      Error in `dag_adjustment_sets()`:
      ! Both `exposure` and `outcome` must be set.
      i Set them in `dagify()` or `dagitty::dagitty()`.
      i Or pass `exposure` and `outcome` directly.

---

    Code
      expr
    Condition <ggdag_missing_error>
      Error in `ggdag_adjust()`:
      ! Choose at least one variable to adjust for.
      i Pass it as `var`, or adjust for it first with `control_for()`.

---

    Code
      expr
    Condition <ggdag_missing_error>
      Error in `ggdag_adjust()`:
      ! Choose at least one variable to adjust for.
      i Pass it as `var`, or adjust for it first with `control_for()`.

# control_for handles var with no matches

    Code
      expr
    Condition <ggdag_missing_nodes_error>
      Error in `control_for()`:
      ! Every node in `var` must be in the DAG.
      x Not in the DAG: "z".
      i Nodes in the DAG: "x" and "y".

# ggdag_adjust handles node styling

    Code
      expr
    Condition <lifecycle_warning_deprecated>
      Warning:
      Passing a column name to `use_labels` was deprecated in ggdag 0.3.0.
      i Set `use_labels = TRUE` and `label = label`.

---

    Code
      expr
    Condition <lifecycle_warning_deprecated>
      Warning:
      Passing a logical to `text` was deprecated in ggdag 0.3.0.
      i Set `use_text = FALSE`. To use a variable other than node names, set `text = variable_name`.

