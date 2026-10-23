# 01-sample.R: draw the evaluation sample of RCT abstracts with medrev.
# Output: data/candidates.csv (pre-filtered, randomly ordered records).
# Screening against the eligibility criteria (protocol section 2) is done on
# this ordered list; the first 30 eligible records form the sample.

library(medrev)
here <- function(...) file.path(...)  # run from medrev-paper/

query <- paste(
  'PUB_TYPE:"Randomized Controlled Trial" AND OPEN_ACCESS:Y AND HAS_ABSTRACT:Y',
  'AND ABSTRACT:"95% CI" AND (ABSTRACT:"primary outcome" OR ABSTRACT:"primary endpoint")',
  'AND LANG:eng AND (PUB_YEAR:2024 OR PUB_YEAR:2025)'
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

set.seed(20261019)
cand <- cand[sample(nrow(cand)), ]
cand$order <- seq_len(nrow(cand))
write.csv(cand, here("data", "candidates.csv"), row.names = FALSE)
cat(sprintf("retrieved %d, candidates %d (retrieved %s)\n", nrow(d), nrow(cand), Sys.Date()))
