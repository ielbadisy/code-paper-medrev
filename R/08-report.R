# 08-report.R: figures and tables of the manuscript (the two diagrams are drawn in LaTeX).
# Input:  results/tab-*.csv (06-analyse.R), results/values.csv, results/tab-escalc.csv, results/tab-seeded.csv
# Output: manuscript/figures/{accuracy,errors,fidelity}.pdf, manuscript/tables/{tab-main,tab-valid,tabS1,tabS2}.tex,
#         manuscript/numbers.tex, results/session-info.txt

for (d in c("figures", "tables")) dir.create(file.path("manuscript", d), recursive = TRUE, showWarnings = FALSE)

TABS <- c("accuracy", "accuracy_field", "trial_exact", "diff", "fidelity", "traceability", "agreement",
          "kappa", "burden", "verbosity")
x <- setNames(lapply(TABS, function(n) read.csv(sprintf("results/tab-%s.csv", n))), TABS)
v <- read.csv("results/values.csv"); gold <- read.csv("data/gold.csv")
dir.create("manuscript/figures", showWarnings = FALSE); dir.create("manuscript/tables", showWarnings = FALSE)

COL <- c(medrev = "#2A78D6", naive = "#EB6834"); INK <- "#191919"; INK2 <- "#666666"; GRID <- "#E6E6E6"
TOOL <- c(claude = "Claude Sonnet 5.5", codex = "GPT-6 Astra")
ARM <- c(medrev = "medrev", naive = "Plain prompt")
CELLS <- data.frame(tool = rep(c("claude", "codex"), each = 2), arm = rep(c("medrev", "naive"), 2))
FIELD <- c(registration = "Registration", n_total = "Total N", events_e = "Events (int.)",
           n_e = "N (int.)", events_c = "Events (comp.)", n_c = "N (comp.)", measure = "Measure",
           estimate = "Estimate", ci_low = "CI lower", ci_high = "CI upper", p_value = "p-value")
pct <- function(p, d = 1) formatC(100 * p, format = "f", digits = d)
ci <- function(e, l, h) sprintf("%s (%s--%s)", pct(e), pct(l), pct(h))
get <- function(tab, col, t, a) tab[[col]][tab$tool == t & tab$arm == a]
# Vector PDF at the printed size (144 mm text width), so 8 pt here is 8 pt on the page.
pdf_fig <- function(f, h, expr) {
  pdf(file.path("manuscript/figures", f), 5.67, h, family = "Helvetica", pointsize = 8); on.exit(dev.off())
  par(mgp = c(2, .5, 0), tcl = -.25, col.axis = INK2, col.lab = INK2, fg = INK2, las = 1, cex = 1); expr
}
key <- function(x, y, lab = ARM) { # legend for the two conditions, above the panels
  w <- c(0, cumsum(strwidth(lab, units = "user") + 4.5 * strwidth("m")))[seq_along(lab)]
  points(x + w, rep(y, length(lab)), pch = 19, col = COL[names(lab)], xpd = NA, cex = 1.2)
  text(x + w + strwidth("m"), y, lab, adj = c(0, .5), xpd = NA, col = INK)
}
ARM <- c(medrev = "medrev (quote and verify)", naive = "Plain prompt")
VS <- c("claude", "codex")

# ---- Figure: accuracy ----------------------------------------------------------------------
af <- x$accuracy_field; d <- x$diff
pdf_fig("accuracy.pdf", 4.5, {
  layout(matrix(c(1, 2, 3, 3), 2), widths = c(1, 1.12), heights = c(1.15, 1))
  # a: overall accuracy with bootstrap intervals
  par(mar = c(3.4, 7.2, 5, 1)); y <- c(4, 3, 1.7, .7)
  plot(NA, xlim = c(90, 100), ylim = c(.2, 4.5), axes = FALSE, xlab = "Accuracy, 11 fields (%)", ylab = "")
  abline(v = seq(90, 100, 2), col = GRID); axis(1, seq(90, 100, 2), col = NA, col.ticks = GRID)
  for (j in 1:4) with(merge(CELLS[j, ], x$accuracy), {
    segments(100 * lo, y[j], 100 * hi, y[j], lwd = 2, col = COL[arm], lend = 1)
    points(100 * est, y[j], pch = 21, bg = COL[arm], col = "white", cex = 1.7)
    text(100 * est, y[j] + .34, pct(est), col = INK)
  })
  text(89.5, c(3.5, 1.2), c("Claude\nSonnet 5.5", "GPT-6\nAstra"), adj = 1, xpd = NA, col = INK)
  text(86, 6.2, "a", font = 2, cex = 1.3, xpd = NA, col = INK); text(86.6, 6.2, "Overall", adj = 0, font = 2, xpd = NA, col = INK)
  key(86.9, 5.35)
  # b: paired difference
  par(mar = c(3.4, 7.2, 2.6, 1))
  plot(NA, xlim = c(-5, 5), ylim = c(.5, 2.6), axes = FALSE, ylab = "", xlab = "Difference, medrev - plain (points)")
  abline(v = seq(-4, 4, 2), col = GRID); abline(v = 0, col = INK2); axis(1, seq(-4, 4, 2), col = NA, col.ticks = GRID)
  with(d[match(VS, d$tool), ], {
    segments(100 * lo, 2:1, 100 * hi, 2:1, lwd = 2, col = INK, lend = 1)
    points(100 * diff, 2:1, pch = 21, bg = INK, col = "white", cex = 1.7)
    text(100 * diff, 2:1 + .28, sprintf("%+.1f", 100 * diff), col = INK)
  })
  text(-5.5, 2:1, c("Claude\nSonnet 5.5", "GPT-6\nAstra"), adj = 1, xpd = NA, col = INK)
  text(-9, 3.15, "b", font = 2, cex = 1.3, xpd = NA, col = INK); text(-8.4, 3.15, "Paired difference", adj = 0, font = 2, xpd = NA, col = INK)
  # c: by field, both models side by side
  par(mar = c(3.4, 7.2, 5, 1)); k <- length(FIELD); gap <- 18
  plot(NA, xlim = c(88, 100 + gap), ylim = c(.6, k + .4), axes = FALSE, xlab = "Accuracy by field (%)", ylab = "")
  for (m in 0:1) {
    segments(seq(90, 100, 5) + gap * m, .5, seq(90, 100, 5) + gap * m, k + .5, col = GRID)
    axis(1, seq(90, 100, 5) + gap * m, seq(90, 100, 5), col = NA, col.ticks = GRID)
    val <- sapply(names(COL), function(a) { z <- af[af$tool == VS[m + 1] & af$arm == a, ]; 100 * z$correct[match(names(FIELD), z$field)] })
    segments(val[, 1] + gap * m, k:1, val[, 2] + gap * m, k:1, lwd = 2, col = "#BDBDBD")
    same <- abs(val[, 1] - val[, 2]) < .05
    points(val[, 2] + gap * m, k:1, pch = 19, col = COL["naive"], cex = ifelse(same, 1.9, 1.3))  # ring when equal
    points(val[, 1] + gap * m, k:1, pch = 19, col = COL["medrev"], cex = ifelse(same, 1, 1.3))
    text(95 + gap * m, k + .95, TOOL[VS[m + 1]], xpd = NA, col = INK)
  }
  text(87.5, k:1, FIELD, adj = 1, xpd = NA, col = INK)
  text(74, k + 1.75, "c", font = 2, cex = 1.3, xpd = NA, col = INK); text(75.3, k + 1.75, "By field", adj = 0, font = 2, xpd = NA, col = INK)
})

# ---- Figure: kinds of error --------------------------------------------------------------------
s <- v[v$field %in% names(FIELD), ]
s$etype <- ifelse(s$error %in% c("hallucination", "derived value", "value not in source"), "Value not in abstract",
           ifelse(s$error %in% "omission", "Omission", ifelse(s$error %in% "arm swap", "Arm orientation",
           ifelse(is.na(s$error), NA, "Wrong value"))))
NV <- sum(s$tool == "claude" & s$arm == "medrev")  # scored values per condition
ETYPES <- c("Value not in abstract", "Wrong value", "Arm orientation", "Omission")
ESUB <- c("computed or stated nowhere", "another number of the abstract", "arms labelled the other way", "left empty")
et <- sapply(1:4, function(j) table(factor(s$etype[s$tool == CELLS$tool[j] & s$arm == CELLS$arm[j]], ETYPES)))
pdf_fig("errors.pdf", 2.85, {
  par(mar = c(.6, 1, 3.8, .4)); X <- c(30, 72); U <- .95   # U: user units per error
  plot(NA, xlim = c(0, 110), ylim = c(.4, 4.6), axes = FALSE, xlab = "", ylab = "", xaxs = "i")
  key(0, 5.45); text(X, 4.85, TOOL[VS], adj = 0, font = 2, xpd = NA, col = INK)
  for (e in 1:4) {
    yy <- 5 - e; if (e > 1) segments(0, yy + .5, 110, yy + .5, col = GRID)
    text(0, yy + .12, ETYPES[e], adj = 0, font = 2, col = INK); text(0, yy - .2, ESUB[e], adj = 0, cex = .85, col = INK2)
    for (j in 1:4) { x0 <- X[match(CELLS$tool[j], VS)]; y0 <- yy + if (CELLS$arm[j] == "medrev") .17 else -.17; n <- et[e, j]
      if (n > 0) rect(x0, y0 - .14, x0 + n * U, y0 + .14, col = COL[CELLS$arm[j]], border = NA)
      text(x0 + n * U + .8, y0, n, adj = 0, col = if (n == 0) INK2 else INK) }
  }
  segments(X, .55, X, 4.45, col = INK2)
})

# ---- Figure: fidelity and traceability ------------------------------------------------------------
fid <- merge(x$fidelity, x$traceability)
METRIC <- c(vocab = "Effect measure is a standard code", null_when_absent = "Empty when not reported",
            grounded = "Wording found in the abstract", as_written = "Number as written",
            completeness = "Reported value returned")
pdf_fig("fidelity.pdf", 2.5, {
  par(mar = c(3.2, 13.5, 3.4, 1)); k <- length(METRIC); gap <- 122
  plot(NA, xlim = c(0, 100 + gap), ylim = c(.5, k + .4), axes = FALSE, xlab = "Share of values (%)", ylab = "")
  for (m in 0:1) {
    segments(seq(0, 100, 25) + gap * m, .5, seq(0, 100, 25) + gap * m, k + .5, col = GRID)
    axis(1, seq(0, 100, 25) + gap * m, seq(0, 100, 25), col = NA, col.ticks = GRID)
    z <- sapply(names(COL), function(a) 100 * unlist(fid[fid$tool == VS[m + 1] & fid$arm == a, names(METRIC)]))
    segments(z[, 1] + gap * m, k:1, z[, 2] + gap * m, k:1, lwd = 2, col = "#BDBDBD")
    points(z[, 2] + gap * m, k:1, pch = 19, col = COL["naive"], cex = 1.4); points(z[, 1] + gap * m, k:1, pch = 19, col = COL["medrev"], cex = 1.4)
    lab <- abs(z[, 1] - z[, 2]) > 15
    text(z[lab, 2] + gap * m, (k:1)[lab] + .36, round(z[lab, 2]), col = INK); text(z[lab, 1] + gap * m, (k:1)[lab] + .36, round(z[lab, 1]), col = INK)
    text(50 + gap * m, k + .95, TOOL[VS[m + 1]], font = 2, xpd = NA, col = INK)
  }
  text(-6, k:1, METRIC, adj = 1, xpd = NA, col = INK); key(-100, k + 1.75)
})

# ---- Table 1: main results ------------------------------------------------------------
row <- function(lab, f) c(lab, vapply(1:4, function(j) f(CELLS$tool[j], CELLS$arm[j]), ""))
sh <- function(tab, col) function(t, a) { y <- get(tab, col, t, a); if (is.nan(y)) "--" else pct(y) }
rows <- list(
  "\\multicolumn{5}{@{}l}{\\textit{Accuracy, \\% (95\\% CI)}}",
  row("All 11 fields", function(t, a) with(x$accuracy[x$accuracy$tool == t & x$accuracy$arm == a, ], ci(est, lo, hi))),
  row("Trials with all fields correct", function(t, a)
    with(x$trial_exact[x$trial_exact$tool == t & x$trial_exact$arm == a, ], ci(est, lo, hi))),
  row("Paired difference, medrev $-$ plain", function(t, a)
    if (a == "naive") "" else with(d[d$tool == t, ], sprintf("%s (%s to %s)", pct(diff), pct(lo), pct(hi)))),
  "\\addlinespace\\multicolumn{5}{@{}l}{\\textit{Reproducibility over 3 runs}}",
  row("Cells identical in all runs, \\%", sh(x$agreement, "value")),
  row("Fleiss' $\\kappa$, effect measure", function(t, a) formatC(get(x$kappa, "kappa", t, a), format = "f", digits = 2)),
  "\\addlinespace\\multicolumn{5}{@{}l}{\\textit{Review and cost, per trial}}",
  row("Values left to check by hand", function(t, a) formatC(get(x$burden, "to_check_per_trial", t, a), format = "f", digits = 2)),
  row("Output tokens, median", function(t, a) format(round(get(x$verbosity, "output_tokens", t, a)))),
  row("Seconds, median", function(t, a) formatC(get(x$verbosity, "seconds", t, a), format = "f", digits = 1)))
tex_row <- function(r) if (length(r) == 1) paste0(r, "\\\\") else paste0(paste(r, collapse = " & "), "\\\\")
writeLines(c("\\begin{tabular}{@{}lcccc@{}}", "\\toprule",
             " & \\multicolumn{2}{c}{Claude Sonnet 5.5} & \\multicolumn{2}{c}{GPT-6 Astra}\\\\",
             "\\cmidrule(lr){2-3}\\cmidrule(l){4-5}", " & medrev & Plain & medrev & Plain\\\\", "\\midrule",
             vapply(rows, tex_row, ""), "\\bottomrule", "\\end{tabular}"), "manuscript/tables/tab-main.tex")

# ---- Table 2: deterministic validation -------------------------------------------------
sd <- read.csv("results/tab-seeded.csv"); es <- read.csv("results/tab-escalc.csv")
SEED <- c(number = "Changed number", quote = "Invented quote", ci_swap = "Swapped CI limits",
          events_n = "Events above arm size", arm_swap = "Swapped arms")
CHECK <- c(number = "\\code{number\\_not\\_in\\_quote}", quote = "\\code{quote\\_not\\_found}",
           ci_swap = "\\code{ci\\_order}", events_n = "\\code{events\\_exceed\\_n}", arm_swap = "\\code{effect\\_direction}")
sd <- sd[match(names(SEED), sd$type), ]
sci <- function(z) if (z == 0) "0" else sprintf("$%s$", sub("e(-?)0*(\\d+)", "\\\\times 10^{\\1\\2}", formatC(z, format = "e", digits = 0)))
writeLines(c("\\begin{tabular}{@{}lccc@{}}", "\\toprule",
             "\\multicolumn{4}{@{}l}{\\textit{A. Seeded errors in correct extractions}}\\\\",
             "Error & Check expected & Detected & Detected when visible\\\\", "\\midrule",
             sprintf("%s & %s & %d/%d & %d/%d\\\\", SEED, CHECK, sd$detected.detected, sd$detected.n,
                     sd$eligible.detected, sd$eligible.n),
             "\\midrule", "\\multicolumn{4}{@{}l}{\\textit{B. Effect sizes against \\code{metafor::escalc()}}}\\\\",
             "Effect & Trials & Max $|\\Delta y_i|$ & Max $|\\Delta \\mathrm{SE}_i|$\\\\", "\\midrule",
             sprintf("%s & %d & %s & %s\\\\", c("Log odds ratio", "Log risk ratio", "Risk difference",
                                                 "Log ratio from reported CI"),
                     es$trials, vapply(es$max_dyi, sci, ""), vapply(es$max_dsei, sci, "")),
             "\\bottomrule", "\\end{tabular}"), "manuscript/tables/tab-valid.tex")

# ---- Table S1: accuracy by field -----------------------------------------------------------
w <- reshape(transform(af, cell = paste(tool, arm))[c("field", "cell", "correct")], direction = "wide",
             idvar = "field", timevar = "cell")
w <- w[match(names(FIELD), w$field), ]
writeLines(c("\\begin{tabular}{@{}lcccc@{}}", "\\toprule",
             " & \\multicolumn{2}{c}{Claude Sonnet 5.5} & \\multicolumn{2}{c}{GPT-6 Astra}\\\\",
             "\\cmidrule(lr){2-3}\\cmidrule(l){4-5}", "Field & medrev & Plain & medrev & Plain\\\\", "\\midrule",
             sprintf("%s & %s & %s & %s & %s\\\\", FIELD, pct(w[["correct.claude medrev"]]), pct(w[["correct.claude naive"]]),
                     pct(w[["correct.codex medrev"]]), pct(w[["correct.codex naive"]])),
             "\\bottomrule", "\\end{tabular}"), "manuscript/tables/tabS1.tex")
writeLines(capture.output(sessionInfo()), "results/session-info.txt")

# ---- numbers.tex: every number cited in the manuscript text, as LaTeX macros ----------
TL <- c(claude = "Cl", codex = "Gp"); AL <- c(medrev = "M", naive = "P")
mac <- character()
def <- function(name, val) mac <<- c(mac, sprintf("\\newcommand{\\%s}{%s}", name, val))
for (j in 1:4) with(CELLS[j, ], {
  k <- paste0(TL[tool], AL[arm])
  a <- x$accuracy[x$accuracy$tool == tool & x$accuracy$arm == arm, ]
  def(paste0("acc", k), sprintf("%s\\%% (95\\%% CI %s--%s)", pct(a$est), pct(a$lo), pct(a$hi)))
  def(paste0("exact", k), paste0(pct(get(x$trial_exact, "est", tool, arm)), "\\%"))
  e <- s$error[s$tool == tool & s$arm == arm]
  def(paste0("notabs", k), sum(e %in% c("hallucination", "derived value", "value not in source")))
  def(paste0("omit", k), sum(e %in% "omission")); def(paste0("wrong", k), sum(e %in% "wrong value"))
  def(paste0("swap", k), sum(e %in% "arm swap"))
  for (m in c("as_written", "null_when_absent", "vocab", "completeness"))
    def(paste0(gsub("_", "", m), k), paste0(pct(get(fid, m, tool, arm)), "\\%"))
  def(paste0("grounded", k), paste0(pct(get(fid, "grounded", tool, arm)), "\\%"))
  def(paste0("agree", k), paste0(pct(get(x$agreement, "value", tool, arm)), "\\%"))
  def(paste0("kappa", k), formatC(get(x$kappa, "kappa", tool, arm), format = "f", digits = 2))
  def(paste0("check", k), formatC(get(x$burden, "to_check_per_trial", tool, arm), format = "f", digits = 2))
  def(paste0("tok", k), round(get(x$verbosity, "output_tokens", tool, arm)))
  def(paste0("sec", k), formatC(get(x$verbosity, "seconds", tool, arm), format = "f", digits = 1))
  def(paste0("outside", k), paste0(pct(get(x$verbosity, "any_outside", tool, arm), 0), "\\%"))
})
for (t in names(TL)) with(d[d$tool == t, ], {
  def(paste0("diff", TL[t]), sprintf("%s percentage points (95\\%% CI %s to %s)", pct(diff), pct(lo), pct(hi)))
  def(paste0("mcn", TL[t]), formatC(mcnemar_p, format = "f", digits = 3))
})
det <- read.csv("results/tab-detect.csv")
def("flagsTotal", sum(det$flagged)); def("errMedrev", sum(det$errors))
def("resid", sprintf("%s--%s\\%%", pct(min(det$residual_error)), pct(max(det$residual_error))))
def("nValues", NV); def("nCalls", nrow(read.csv("results/calls.csv")))
def("seedSwapVis", sprintf("%d of %d", sd$eligible.detected[sd$type == "arm_swap"], sd$eligible.n[sd$type == "arm_swap"]))
def("seedSwapAll", sprintf("%d of %d", sd$detected.detected[sd$type == "arm_swap"], sd$detected.n[sd$type == "arm_swap"]))
def("seedOther", sum(sd$detected.detected[sd$type != "arm_swap"]))
def("seedOtherN", sum(sd$detected.n[sd$type != "arm_swap"]))

# ---- recent trials (10-recent-sample.R; steps 4 to 6 run with SET=recent) --------------
rt <- function(n, ...) read.csv(sprintf("results/recent-tab-%s.csv", n), ...)
ra <- rt("accuracy"); rf <- rt("fidelity"); rd <- rt("diff"); re <- read.csv("results/recent-values.csv")
rows <- vapply(1:4, function(j) with(CELLS[j, ], {
  a <- ra[ra$tool == tool & ra$arm == arm, ]; e <- re$error[re$tool == tool & re$arm == arm]
  def(paste0("recacc", TL[tool], AL[arm]), paste0(pct(a$est), "\\%"))
  paste(c(claude = "Claude Sonnet 5.5", codex = "GPT-6 Astra")[[tool]], c(medrev = "medrev", naive = "Plain")[[arm]],
        sprintf("%s (%s--%s)", pct(a$est), pct(a$lo), pct(a$hi)), sum(e %in% "omission"), sum(e %in% "wrong value"),
        sum(e %in% c("hallucination", "derived value", "value not in source")),
        pct(get(rf, "vocab", tool, arm)), sep = " & ")
}), "")
for (t in names(TL)) with(rd[rd$tool == t, ],
  def(paste0("recdiff", TL[t]), sprintf("%s percentage points (95\\%% CI %s to %s)", pct(diff), pct(lo), pct(hi))))
writeLines(c("\\begin{tabular}{llccccc}", "\\toprule",
             "Model & Condition & Accuracy, \\% (95\\% CI) & Omitted & Wrong & Not in abstract & Standard code, \\% \\\\",
             "\\midrule", paste(rows, "\\\\"), "\\bottomrule", "\\end{tabular}"), "manuscript/tables/tabS2.tex")
writeLines(mac, "manuscript/numbers.tex")
