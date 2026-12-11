# form.R: the extraction form used by both conditions (sourced by 03-run.R and 05-score.R).

# One study-level form: study characteristics plus the primary binary outcome.
f <- medrev::form("sr",
  drop = c("setting", "period", "population", "age", "female_pct", "outcomes", "funding"),
  add = data.frame(
    field = c("primary_outcome", "group_e", "group_c", "events_e", "n_e",
              "events_c", "n_c", "measure", "estimate", "ci_low", "ci_high", "p_value"),
    kind = c("text", "text", "text", "integer", "integer", "integer", "integer",
             "choice", "number", "number", "number", "number"),
    description = c(
      "primary outcome as stated",
      "intervention group label", "comparator group label",
      "participants with the primary outcome event, intervention group",
      "participants analysed for the primary outcome, intervention group",
      "participants with the primary outcome event, comparator group",
      "participants analysed for the primary outcome, comparator group",
      "effect measure reported for the primary outcome",
      "reported effect estimate for the primary outcome",
      "lower bound of its 95% confidence interval",
      "upper bound of its 95% confidence interval",
      "p-value for the primary comparison"),
    choices = c(rep("", 7), "OR;RR;RD;HR;MD;SMD", rep("", 4))))
