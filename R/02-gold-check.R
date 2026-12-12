# 02-gold-check.R: check that every gold value is traceable to its abstract.
# Numbers are matched against all numbers in the abstract (after mapping
# Unicode minus/middle dot); registrations are matched as substrings.
# Output: results/gold-check.csv (one row per gold value not found).

# SET=recent in the environment runs the same step on the recent trials (10-recent-sample.R).
SET <- if (Sys.getenv("SET") == "recent") "recent-" else ""
here <- function(...) file.path(...)  # run from medrev-paper/
cand <- read.csv(here("data", paste0(SET, "candidates.csv")))
gold <- read.csv(here("data", paste0(SET, "gold.csv")), colClasses = c(registration = "character"))

norm_text <- function(x) {
  x <- gsub("−|–", "-", x)
  gsub("·", ".", x)
}
numbers_in <- function(x) {
  m <- regmatches(x, gregexpr("-?\\d+(\\.\\d+)?|-?\\.\\d+", x))[[1]]
  as.numeric(m)
}

num_fields <- c("n_total", "events_e", "n_e", "events_c", "n_c", "estimate",
                "ci_low", "ci_high", "p_value", "alt_estimate", "alt_ci_low", "alt_ci_high")
out <- list()
for (i in seq_len(nrow(gold))) {
  g <- gold[i, ]
  txt <- norm_text(cand$abstract[cand$order == g$order])
  nums <- numbers_in(txt)
  for (f in num_fields) {
    v <- g[[f]]
    if (is.na(v)) next
    ok <- any(abs(nums - v) < 1e-9) || any(abs(abs(nums) - abs(v)) < 1e-9)
    if (!ok) out[[length(out) + 1]] <- data.frame(order = g$order, field = f, value = v)
  }
  if (nzchar(g$registration) && !grepl(g$registration, txt, fixed = TRUE))
    out[[length(out) + 1]] <- data.frame(order = g$order, field = "registration", value = NA)
}
miss <- do.call(rbind, out)
# Values checked by hand: written in words or with a thousands separator.
manual <- data.frame(
  order = c(5, 10, 35, 40, 51, 64),
  field = c("events_e", "n_total", "n_total", "n_e", "events_c", "n_total"),
  reason = c("'Nine'", "'Two hundred and sixty-two'", "'Two hundred'",
             "'Two hundred twenty-nine'", "'Two of the placebo group'", "'1,225'")
)
if (nzchar(SET)) manual <- data.frame(order = 11, field = "n_total", reason = "'One hundred thirty-four'")
if (!is.null(miss)) {
  miss <- merge(miss, manual, all.x = TRUE)
  cat(sprintf("%d values confirmed by hand (words or separators)\n", sum(!is.na(miss$reason))))
  miss <- miss[is.na(miss$reason), c("order", "field", "value")]
}
if (is.null(miss)) miss <- data.frame(order = integer(), field = character(), value = numeric())
write.csv(miss, here("results", paste0(SET, "gold-check.csv")), row.names = FALSE)
cat(sprintf("%d trials, %d gold values not found verbatim\n", nrow(gold), nrow(miss)))
print(miss)
