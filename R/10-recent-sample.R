# 10-recent-sample.R: trials published after both models were in use, so not in their training data.
# Same query and pre-filter as 01-sample.R, for records first published from 20 October 2026 on.
# The same model versions had already been run on 19 October 2026, in the discarded first runs.
# Output: data/recent-candidates.csv (pre-filtered, randomly ordered records).
# Fourteen records pass; all were screened with the same criteria and 9 are eligible (data/recent-screening.csv).

library(medrev)
here <- function(...) file.path(...)  # run from medrev-paper/

query <- paste(
  'PUB_TYPE:"Randomized Controlled Trial" AND OPEN_ACCESS:Y AND HAS_ABSTRACT:Y',
  'AND ABSTRACT:"95% CI" AND (ABSTRACT:"primary outcome" OR ABSTRACT:"primary endpoint")',
  'AND LANG:eng AND (FIRST_PDATE:[2026-10-20 TO 2026-12-11])'
)
r <- pubmed(query = query, n = 3000, sort = "relevance")
d <- as.data.frame(r)

strip_html <- function(x) {
  x <- gsub("<h4>([^<]*)</h4>", "\\1: ", x)
  x <- gsub("<[^>]+>", " ", x)
  trimws(gsub("\\s+", " ", x))
}
d$abstract <- strip_html(d$abstract)

# Pre-filter: per-arm binary results in the abstract ("12/100" or "12 (10.5%)"
# at least twice) and a two-group comparison.
n_pairs <- lengths(regmatches(d$abstract, gregexpr("\\b\\d+ ?/ ?\\d+\\b|\\b\\d+ \\(\\d+(\\.\\d+)?%\\)", d$abstract)))
keep <- n_pairs >= 2 & nchar(d$abstract) <= 3500 &
  !grepl("cluster|crossover|cross-over|three arms|three groups|four groups|factorial|protocol|secondary analysis|post hoc|post-hoc|subgroup|exploratory analysis|follow-up of|long-term outcomes|meta-analysis|cadaver",
         paste(d$title, d$abstract), ignore.case = TRUE)
cand <- d[keep, c("id", "pmid", "pmcid", "doi", "title", "journal", "year", "abstract")]

set.seed(20261212)
cand <- cand[sample(nrow(cand)), ]
cand$order <- seq_len(nrow(cand))
write.csv(cand, here("data", "recent-candidates.csv"), row.names = FALSE)
cat(sprintf("retrieved %d, candidates %d (retrieved %s)\n", nrow(d), nrow(cand), Sys.Date()))
