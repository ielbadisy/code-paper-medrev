# 07-validate.R: deterministic checks of medrev, no model (protocol section 5).
# (a) effect sizes from medrev's internals vs metafor::escalc() on the gold counts,
#     and CI-derived log effects vs a hand formula;
# (b) seeded-error test of verify(): corrupt correct medrev-arm extractions, re-run verify().
#     arm_swap exchanges whole e/c objects (value and quote), so only the
#     effect_direction rule can see it, and only when the reported CI excludes 1.
# (c) the rules of verify() on the hand-built reference standard, read with manual().
# Input:  data/gold.csv, data/candidates.csv, results/extractions.csv, results/issues.csv
# Output: results/tab-escalc.csv, results/tab-seeded.csv, results/tab-hand.csv

suppressMessages(library(medrev))
set.seed(20261211)
mr <- function(n) getFromNamespace(n, "medrev")
eff_row <- mr("mr_effect_row"); Z <- qnorm(.975)
gold <- read.csv("data/gold.csv"); cand <- read.csv("data/candidates.csv", colClasses = c(pmid = "character"))

# ---- (a) effect sizes ------------------------------------------------------------
cnt <- gold[complete.cases(gold[c("events_e", "n_e", "events_c", "n_c")]), ]
row_of <- function(g, m) data.frame(measure = m, events_e = g$events_e, n_e = g$n_e, events_c = g$events_c,
                                    n_c = g$n_c, mean_e = NA, sd_e = NA, mean_c = NA, sd_c = NA,
                                    estimate = NA, ci_low = NA, ci_high = NA, p_value = NA)
escalc_tab <- do.call(rbind, lapply(c("OR", "RR", "RD"), function(m) {
  mv <- do.call(rbind, lapply(seq_len(nrow(cnt)), function(i) eff_row(row_of(cnt[i, ], m), "computed", Z, .5)))
  ref <- metafor::escalc(m, ai = events_e, n1i = n_e, ci = events_c, n2i = n_c, data = cnt)
  data.frame(measure = m, trials = nrow(cnt), max_dyi = max(abs(mv$yi - ref$yi)),
             max_dsei = max(abs(mv$sei - sqrt(ref$vi))))
}))
ci <- gold[gold$measure %in% c("OR", "RR", "HR") & complete.cases(gold[c("estimate", "ci_low", "ci_high")]) &
          gold$ci_low > 0, ]  # a CI reported as "0.00 to ..." has no log scale
mv <- do.call(rbind, lapply(seq_len(nrow(ci)), function(i) {
  g <- ci[i, ]; eff_row(transform(row_of(g, g$measure), estimate = g$estimate, ci_low = g$ci_low,
                                  ci_high = g$ci_high, events_e = NA, events_c = NA), "reported", Z, .5)
}))
escalc_tab <- rbind(escalc_tab, data.frame(
  measure = "ratio from CI", trials = nrow(ci), max_dyi = max(abs(mv$yi - log(ci$estimate))),
  max_dsei = max(abs(mv$sei - (log(ci$ci_high) - log(ci$ci_low)) / (2 * Z)))))
write.csv(escalc_tab, "results/tab-escalc.csv", row.names = FALSE)

# ---- (b) seeded-error test of verify() -------------------------------------------
# Pool: medrev-arm extractions of every run whose target fields equal the gold
# and raise no verify() error or warning. Each corruption edits one JSON object,
# verify() runs on it alone, and the corruption counts as detected when any
# error or warning is raised.
new_ins <- mr("new_medrev_insights"); pnum <- mr("mr_number_in")
s <- cand[cand$order %in% gold$order, ]
r <- medrev(data.frame(title = s$title, pmid = s$pmid, doi = s$doi, journal = s$journal,
                       year = s$year, abstract = s$abstract), source = "europepmc")
ch <- suppressMessages(chunk(r, size = 2000, overlap = 100, which = "all"))
gold$record_id <- paste0("pmid:", s$pmid[match(gold$order, s$order)])
NUMF <- c("n_total", "events_e", "n_e", "events_c", "n_c", "estimate", "ci_low", "ci_high", "p_value")

ok_val <- function(o, g, fd) !is.null(o[[fd]]$value) && !is.na(g[[fd]]) &&
  isTRUE(abs(as.numeric(o[[fd]]$value) - g[[fd]]) < 1e-6)
corrupt <- function(o, g, type) switch(type,
  number = {
    fd <- Filter(function(k) ok_val(o, g, k) && !is.null(o[[k]]$quote), NUMF)
    if (!length(fd)) return(NULL); fd <- sample(fd, 1); x <- o[[fd]]$value
    y <- if (x == round(x)) x + sample(c(1:3, -1), 1) else round(x * 1.13, 2)
    if (pnum(y, o[[fd]]$quote)) return(NULL); o[[fd]]$value <- y; o
  },
  quote = {
    fd <- Filter(function(k) ok_val(o, g, k), NUMF)
    if (!length(fd)) return(NULL); fd <- sample(fd, 1)
    o[[fd]]$quote <- sprintf("The %s was %s in the primary analysis.", gsub("_", " ", fd), o[[fd]]$value); o
  },
  ci_swap = {
    if (!ok_val(o, g, "ci_low") || !ok_val(o, g, "ci_high")) return(NULL)
    tmp <- o$ci_low; o$ci_low <- o$ci_high; o$ci_high <- tmp; o
  },
  arm_swap = {
    f4 <- c("events_e", "n_e", "events_c", "n_c")
    if (!all(vapply(f4, function(k) ok_val(o, g, k), TRUE))) return(NULL)
    o[f4] <- o[c("events_c", "n_c", "events_e", "n_e")]; o
  },
  events_n = {
    arm <- sample(c("e", "c"), 1); ev <- paste0("events_", arm); n <- paste0("n_", arm)
    if (!ok_val(o, g, ev) || !ok_val(o, g, n)) return(NULL)
    o[[ev]]$value <- g[[n]] + sample(1:5, 1); o
  })
flagged <- function(row, o) {
  row$data <- as.character(jsonlite::toJSON(o, auto_unbox = TRUE, null = "null", na = "null", digits = NA))
  iss <- as.data.frame(suppressMessages(verify(new_ins(row), ch)))
  iss <- iss[iss$severity %in% c("error", "warning"), ]
  c(detected = nrow(iss) > 0, checks = paste(sort(unique(iss$check)), collapse = ";"))
}

ext <- read.csv("results/extractions.csv")
iss <- read.csv("results/issues.csv")
bad <- with(iss[iss$severity %in% c("error", "warning"), ], paste(tool, rep, order))
ext$order <- gold$order[match(ext$record_id, gold$record_id)]
pool <- transform(ext[!paste(ext$tool, ext$rep, ext$order) %in% bad & !is.na(ext$data), ],
                  run = paste(tool, rep), text = NA_character_)
pool <- pool[c(.mr_cols <- c("insight_id", "type", "record_id", "chunk_ids", "n_chunks", "text", "data",
                             "model", "at"), "run")]
TYPES <- c(number = 50, quote = 50, ci_swap = 50, events_n = 50, arm_swap = 50)
seeded <- do.call(rbind, lapply(names(TYPES), function(type) {
  out <- list()
  for (i in sample(nrow(pool), nrow(pool) * 4, replace = TRUE)) {
    if (length(out) == TYPES[[type]]) break
    row <- pool[i, .mr_cols]
    o <- jsonlite::fromJSON(row$data, simplifyVector = FALSE)
    o2 <- corrupt(o, gold[gold$record_id == row$record_id, ], type)
    if (is.null(o2) || !identical(flagged(row, o)[["detected"]], "FALSE")) next
    out[[length(out) + 1]] <- data.frame(type = type, run = pool$run[i], record_id = row$record_id,
                                         t(flagged(row, o2)))
  }
  do.call(rbind, out)
}))
# A swap is visible to effect_direction only for a ratio whose CI excludes 1.
gs <- gold[match(seeded$record_id, gold$record_id), ]
seeded$eligible <- seeded$type != "arm_swap" |
  (gs$measure %in% c("OR", "RR", "HR") & (gs$ci_low > 1 | gs$ci_high < 1) %in% TRUE)
write.csv(seeded, "results/seeded-errors.csv", row.names = FALSE)
sd <- transform(seeded, detected = detected == "TRUE")
rate <- function(x) c(n = length(x), detected = sum(x), rate = mean(x))
tab <- merge(do.call(data.frame, aggregate(detected ~ type, sd, rate)),
             setNames(do.call(data.frame, aggregate(detected ~ type, sd[sd$eligible, ], rate)),
                      c("type", "eligible.n", "eligible.detected", "eligible.rate")))
write.csv(tab, "results/tab-seeded.csv", row.names = FALSE)

# (c) data extracted by hand, through the same rules
hand <- manual(gold[intersect(c("record_id", form("ma", "binary")$field), names(gold))], form("ma", "binary"))
ih <- as.data.frame(verify(hand))
write.csv(data.frame(order = gold$order[match(ih$record_id, gold$record_id)],
                     ih[c("field", "check", "severity", "value", "message")]),
          "results/tab-hand.csv", row.names = FALSE)
