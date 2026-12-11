# form.R: the extraction form of both conditions and the plain prompt (sourced by 03, 05 and 09).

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

# The naive arm asks for the same keys with the same descriptions, as a user
# would write it: no quotes, no null rule, no "as written" rule, no choices.
naive_prompt <- function(abstract) {
  d <- as.data.frame(f)
  paste0(
    "Extract the following information from this randomized controlled trial ",
    "abstract and return it as JSON.\n\n",
    paste(sprintf("- %s: %s", d$field, d$description), collapse = "\n"),
    "\n\nABSTRACT:\n", abstract)
}
