# 06-analyse.R: summary metrics of protocol sections 4 and 6.
# Input:  results/values.csv, results/responses.csv (from 05-score.R), data/gold.csv
# Output: results/tab-*.csv (one table per metric family)

# SET=recent in the environment runs the same step on the recent trials (10-recent-sample.R).
SET <- if (Sys.getenv("SET") == "recent") "recent-" else ""
set.seed(20261211)
v <- read.csv(paste0("results/", SET, "values.csv")); r <- read.csv(paste0("results/", SET, "responses.csv"))
gold <- read.csv(paste0("data/", SET, "gold.csv"))
B <- 2000L
SCORED <- c("registration", "n_total", "events_e", "n_e", "events_c", "n_c",
            "measure", "estimate", "ci_low", "ci_high", "p_value")
CELLS <- c("tool", "arm")
s <- v[v$field %in% SCORED, ]

# Trial-clustered bootstrap: resample trials, recompute a mean of x over their rows.
boot_ci <- function(x, trial) {
  ids <- unique(trial); idx <- split(seq_along(x), trial)
  bs <- replicate(B, mean(x[unlist(idx[as.character(sample(ids, replace = TRUE))])], na.rm = TRUE))
  c(est = mean(x, na.rm = TRUE), quantile(bs, c(.025, .975), na.rm = TRUE, names = FALSE))
}
by_cell <- function(d, f, ...) {
  out <- lapply(split(d, d[CELLS], drop = TRUE), function(g) f(g, ...))
  cbind(unique(d[CELLS])[match(names(out), do.call(paste, c(unique(d[CELLS]), sep = "."))), ],
        do.call(rbind, out), row.names = NULL)
}
ci_tab <- function(d, col) by_cell(d, function(g) {
  b <- boot_ci(as.numeric(g[[col]]), g$order); data.frame(est = b[1], lo = b[2], hi = b[3])
})

# ---- 4.1 validity, 4.2 accuracy and errors ---------------------------------------
parse <- aggregate(parsed ~ tool + arm, r, mean)
acc <- ci_tab(s, "correct")
acc_field <- aggregate(correct ~ tool + arm + field, s, mean)
err <- as.data.frame.matrix(table(paste(s$tool, s$arm), factor(s$error)))
trial_exact <- ci_tab(aggregate(correct ~ tool + arm + rep + order, s, all), "correct")

# Paired difference medrev - naive within tool: same trial, run and field.
w <- reshape(s[, c("tool", "rep", "order", "field", "arm", "correct")], direction = "wide",
             idvar = c("tool", "rep", "order", "field"), timevar = "arm")
w$d <- w$correct.medrev - w$correct.naive
diff <- do.call(rbind, lapply(split(w, w$tool), function(g) {
  b <- boot_ci(g$d, g$order)
  mc <- mcnemar.test(table(factor(g$correct.medrev, c(FALSE, TRUE)),
                           factor(g$correct.naive, c(FALSE, TRUE))))
  data.frame(tool = g$tool[1], diff = b[1], lo = b[2], hi = b[3], mcnemar_p = mc$p.value)
}))

# ---- effect-size deviation on the pooling scale -----------------------------------
# Ratio measures from estimate and CI (log scale, se from the CI width).
es <- function(est, lo, hi) {
  ok <- !is.na(est) & !is.na(lo) & !is.na(hi) & est > 0 & lo > 0 & hi > lo
  yi <- sei <- rep(NA_real_, length(est))
  yi[ok] <- log(est[ok]); sei[ok] <- (log(hi[ok]) - log(lo[ok])) / (2 * qnorm(.975))
  data.frame(yi = yi, sei = sei)
}
num <- function(fd) {
  x <- s[s$field == fd, c("tool", "arm", "rep", "order", "value")]
  names(x)[5] <- fd; x[[fd]] <- suppressWarnings(as.numeric(x[[fd]])); x
}
p <- Reduce(function(a, b) merge(a, b), lapply(c("estimate", "ci_low", "ci_high"), num))
p <- cbind(p, es(p$estimate, p$ci_low, p$ci_high))
gk <- cbind(order = gold$order, setNames(es(gold$estimate, gold$ci_low, gold$ci_high), c("yi_g", "sei_g")))
p <- merge(p, gk, by = "order")
p$dyi <- abs(p$yi - p$yi_g); p$dsei <- abs(p$sei - p$sei_g)
esdev <- aggregate(cbind(dyi, dsei) ~ tool + arm, p, function(x) c(median = median(x), max = max(x)))
es_ok <- aggregate(cbind(ok = !is.na(yi) & !is.na(yi_g) & dyi < 1e-6) ~ tool + arm, p, mean)

# ---- 4.3 verbosity, 4.9 cost and time ----------------------------------------------
verb <- aggregate(cbind(chars, outside_json, prompt_tokens, output_tokens, seconds) ~ tool + arm,
                  r, median)
verb$any_outside <- aggregate(outside_json > 0 ~ tool + arm, r, mean)[, 3]

# ---- 4.4 traceability, 4.5 guideline fidelity ---------------------------------------
hv <- v[v$has_value, ]
trace <- by_cell(hv, function(g) data.frame(
  quote_coverage = mean(g$has_quote),
  quote_fidelity = mean(g$quote_found, na.rm = TRUE),
  num_in_quote = mean(g$num_in_quote, na.rm = TRUE),
  grounded = mean(g$grounded, na.rm = TRUE)))
fid <- by_cell(s, function(g) data.frame(
  as_written = mean(g$grounded[g$has_value & g$numeric], na.rm = TRUE),
  null_when_absent = mean(!g$has_value[g$gold_na]),
  vocab = mean(g$measure_code_ok, na.rm = TRUE),
  completeness = mean(g$has_value[!g$gold_na])))

# ---- 4.6 error detectability, 4.7 reviewer burden (medrev arm) ----------------------
m <- s[s$arm == "medrev", ]
detect <- do.call(rbind, lapply(split(m, m$tool), function(g) data.frame(
  tool = g$tool[1], errors = sum(!g$correct), flagged = sum(g$flagged),
  sensitivity = mean(g$flagged[!g$correct]), ppv = mean(!g$correct[g$flagged]),
  flags_per_trial = sum(g$flagged) / nrow(unique(g[c("rep", "order")])),
  residual_error = mean(!g$correct[!g$flagged]))))
burden <- do.call(rbind, lapply(split(v, v[CELLS], drop = TRUE), function(g) {
  trials <- nrow(unique(g[c("rep", "order")])); h <- g[g$has_value, ]
  auto <- if (g$arm[1] == "medrev") h$has_quote & h$quote_found %in% TRUE & !h$flagged else rep(FALSE, nrow(h))
  data.frame(tool = g$tool[1], arm = g$arm[1], auto_verified = mean(auto),
             to_check_per_trial = sum(!auto) / trials)
}))

# ---- 4.8 reproducibility ----------------------------------------------------------
agree <- aggregate(value ~ tool + arm + order + field,
                   transform(s, value = ifelse(is.na(value), "<NA>", value)),
                   function(x) length(unique(x)) == 1)
agree <- aggregate(value ~ tool + arm, agree, mean)
acc_sd <- aggregate(correct ~ tool + arm, aggregate(correct ~ tool + arm + rep, s, mean), sd)
# Fleiss kappa for measure across the 3 runs (raters = runs, subjects = trials).
fleiss <- function(lab) {
  lab <- trimws(lab); k <- sort(unique(as.vector(lab))); n <- ncol(lab)  # as.matrix pads strings
  cnt <- t(apply(lab, 1, function(z) table(factor(z, k))))
  pj <- colSums(cnt) / sum(cnt); Pi <- (rowSums(cnt^2) - n) / (n * (n - 1))
  (mean(Pi) - sum(pj^2)) / (1 - sum(pj^2))
}
kap <- by_cell(s[s$field == "measure", ], function(g) {
  g$value[is.na(g$value)] <- "<NA>"
  data.frame(kappa = fleiss(as.matrix(reshape(g[c("order", "rep", "value")], direction = "wide",
                                              idvar = "order", timevar = "rep")[, -1])))
})

tabs <- list(parse = parse, accuracy = acc, accuracy_field = acc_field, errors = err,
             trial_exact = trial_exact, diff = diff, esdev = esdev, es_ok = es_ok, verbosity = verb,
             traceability = trace, fidelity = fid, detect = detect, burden = burden,
             agreement = agree, acc_sd = acc_sd, kappa = kap)
for (n in names(tabs)) write.csv(tabs[[n]], sprintf("results/%stab-%s.csv", SET, n),
                                 row.names = n == "errors")
