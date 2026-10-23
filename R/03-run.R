# 03-run.R: run the extraction experiment for one tool.
# Usage (from medrev-paper/): Rscript R/03-run.R claude 3
#   arm "medrev": form + extract() (typed schema, verbatim quotes, null rule,
#                 "report as written"), then verify() on the result;
#   arm "naive":  a plain prompt asking for the same fields as JSON.
# Both arms see the same abstract text, and both responses are parsed with
# the same parser (medrev's), so the arms differ only in the prompt contract
# and the downstream checks. Arms alternate within each repetition.
# Add "smoke" as a third argument for a 2-trial test run.
# Output: results/runs/<tool>-<arm>-r<rep>.rds (skipped if already present).

suppressMessages(library(medrev))
source("R/llm.R")

args <- commandArgs(trailingOnly = TRUE)
tool <- args[[1]]
reps <- if (length(args) > 1) as.integer(args[[2]]) else 3L
smoke <- length(args) > 2 && args[[3]] == "smoke"   # 2 trials, scratch output
outdir <- if (smoke) "results/smoke" else "results/runs"
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

cand <- read.csv("data/candidates.csv", colClasses = c(pmid = "character"))
gold <- read.csv("data/gold.csv")
s <- cand[cand$order %in% gold$order, ]
s <- s[match(gold$order, s$order), ]
if (smoke) s <- s[1:2, ]

r <- medrev(data.frame(title = s$title, pmid = s$pmid, doi = s$doi,
                       journal = s$journal, year = s$year, abstract = s$abstract),
            source = "europepmc")
ch <- chunk(r, size = 2000, overlap = 100, which = "all")
key <- data.frame(record_id = paste0("pmid:", s$pmid), order = s$order)
stopifnot(all(key$record_id %in% as.data.frame(ch)$record_id))

# One study-level form: study characteristics plus the primary binary outcome.
f <- form("sr",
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
if (!smoke) saveRDS(f, "results/form.rds")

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

run_medrev <- function(llm) {
  t0 <- Sys.time()
  ins <- extract(ch, llm = llm, form = f, model = tool)
  iss <- verify(ins, ch)
  list(insights = ins, issues = iss, seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

run_naive <- function(llm) {
  d <- as.data.frame(ch)
  resp <- vapply(key$record_id, function(id) {
    llm(naive_prompt(paste(d$text[d$record_id == id], collapse = " ")))
  }, character(1))
  parsed <- lapply(resp, function(x) medrev:::mr_parse_form(x, f))
  list(responses = resp, parsed = parsed)
}

llm <- llm_for(tool)
for (rep in seq_len(reps)) {
  arms <- if (rep %% 2 == 1) c("medrev", "naive") else c("naive", "medrev")
  for (arm in arms) {
    out <- sprintf("%s/%s-%s-r%d.rds", outdir, tool, arm, rep)
    if (file.exists(out)) next
    .calls$log <- list()
    cat(sprintf("[%s] %s %s rep %d\n", format(Sys.time(), "%H:%M:%S"), tool, arm, rep))
    res <- if (arm == "medrev") run_medrev(llm) else run_naive(llm)
    res$calls <- do.call(rbind, .calls$log)
    # extract() calls records in sorted id order, the naive loop in key order.
    res$calls$record_id <- if (arm == "medrev") sort(key$record_id) else key$record_id
    res$key <- key
    res$meta <- list(tool = tool, arm = arm, rep = rep, model = .models[[tool]]$model,
                     cli = system2(.models[[tool]]$cli, "--version", stdout = TRUE),
                     at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"))
    saveRDS(res, out)
    if (smoke) print(list(calls = res$calls[, 1:5], issues = res$issues,
                          parsed = if (arm == "naive") res$parsed else extractions(res$insights)))
  }
}
cat("done\n")
