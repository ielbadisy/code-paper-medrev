# 08-report.R: figures and tables of the manuscript.
# Input:  results/tab-*.csv (06-analyse.R), results/values.csv, results/tab-escalc.csv, results/tab-seeded.csv,
#         results/issues.csv, data/gold.csv
# Output: manuscript/figures/fig{1..4}.pdf, manuscript/tables/tab{1..3}.tex

TABS <- c("accuracy", "accuracy_field", "trial_exact", "diff", "fidelity", "traceability", "agreement",
          "kappa", "burden", "verbosity")
x <- setNames(lapply(TABS, function(n) read.csv(sprintf("results/tab-%s.csv", n))), TABS)
v <- read.csv("results/values.csv"); gold <- read.csv("data/gold.csv")
dir.create("manuscript/figures", showWarnings = FALSE); dir.create("manuscript/tables", showWarnings = FALSE)

COL <- c(medrev = "#1F4E79", naive = "#D55E00")
PCH <- c(claude = 19, codex = 17)
TOOL <- c(claude = "Claude Sonnet 5.5", codex = "GPT-6 Astra")
ARM <- c(medrev = "medrev", naive = "Plain prompt")
CELLS <- data.frame(tool = rep(c("claude", "codex"), each = 2), arm = rep(c("medrev", "naive"), 2))
FIELD <- c(registration = "Registration", n_total = "Total N", events_e = "Events (int.)",
           n_e = "N (int.)", events_c = "Events (comp.)", n_c = "N (comp.)", measure = "Measure",
           estimate = "Estimate", ci_low = "CI lower", ci_high = "CI upper", p_value = "p-value")
pct <- function(p, d = 1) formatC(100 * p, format = "f", digits = d)
ci <- function(e, l, h) sprintf("%s (%s--%s)", pct(e), pct(l), pct(h))
get <- function(tab, col, t, a) tab[[col]][tab$tool == t & tab$arm == a]
pdf_fig <- function(f, w, h, expr) { pdf(f, w, h, family = "Helvetica"); on.exit(dev.off()); expr }
# Legend in the bottom margin, two columns, outside the data.
legend_cells <- function(dy = -.42) legend("bottom", inset = c(0, dy), xpd = NA, bty = "n", cex = .78, ncol = 2,
                                  pch = PCH[CELLS$tool], col = COL[CELLS$arm],
                                  legend = paste(TOOL[CELLS$tool], ARM[CELLS$arm], sep = ", "))

# ---- Figure 1: sample flow ----------------------------------------------------------
box <- function(x0, y0, lab, w = 3.4, h = .62) {
  rect(x0 - w / 2, y0 - h / 2, x0 + w / 2, y0 + h / 2, border = "grey30", col = "grey97")
  text(x0, y0, lab, cex = .78)
}
arrow <- function(y0, y1) arrows(2, y0, 2, y1, length = .07, col = "grey30")
pdf_fig("manuscript/figures/fig1.pdf", 6.2, 4.6, {
  par(mar = rep(.2, 4)); plot.new(); plot.window(c(0, 7), c(0, 6.2))
  ys <- c(5.7, 4.3, 2.9, 1.5)
  box(2, ys[1], "Europe PMC search, 19 October 2026\nRCTs, open access, 2024-2025: 1,813 records")
  box(2, ys[2], "Scripted pre-filter passed: 211 records\nput in random order")
  box(2, ys[3], "Screened in random order: 75 records")
  box(2, ys[4], "Included: 30 two-arm RCTs with a binary\nprimary outcome, 11 reference fields each")
  for (i in 1:3) arrow(ys[i] - .31, ys[i + 1] + .31)  # side boxes hang off these arrows
  box(5.4, 5.0, "Excluded by script: 1,602\n(count patterns, length,\ncluster/crossover/secondary)", w = 2.6, h = .9)
  box(5.4, 2.2, "Ineligible: 45\n(non-binary outcome, >2 arms,\nsecondary reports, ...)", w = 2.6, h = .9)
  segments(2, 5.0, 4.1, 5.0, col = "grey30"); segments(2, 2.2, 4.1, 2.2, col = "grey30")
  box(2, .45, "360 extractions: 30 trials x 2 conditions x 2 models x 3 runs", w = 4.6, h = .5)
  arrow(ys[4] - .31, .7)
})

# ---- Figure 2: accuracy by field ----------------------------------------------------
af <- x$accuracy_field
pdf_fig("manuscript/figures/fig2.pdf", 6.2, 4.8, {
  par(mar = c(6.5, 7.5, 1, 1)); k <- length(FIELD)
  plot(NA, xlim = c(.85, 1), ylim = c(.5, k + .5), yaxt = "n", xaxt = "n", xlab = "Accuracy (%)", ylab = "")
  axis(1, at = seq(.85, 1, .05), labels = seq(85, 100, 5), cex.axis = .8)
  axis(2, at = k:1, labels = FIELD, las = 1, cex.axis = .8, tick = FALSE)
  abline(h = 1:k, col = "grey92"); abline(v = seq(.85, 1, .05), col = "grey92")
  off <- c(-.24, -.08, .08, .24)
  for (j in 1:4) with(CELLS[j, ], {
    a <- af[af$tool == tool & af$arm == arm, ]
    points(a$correct[match(names(FIELD), a$field)], k:1 + off[j], pch = PCH[tool], col = COL[arm], cex = .9)
  })
  legend_cells()
})

# ---- Figure 3: error composition --------------------------------------------------------
s <- v[v$field %in% names(FIELD), ]
s$etype <- ifelse(s$error %in% c("hallucination", "derived value", "value not in source"), "Value not in abstract",
           ifelse(s$error %in% "omission", "Omission", ifelse(s$error %in% "arm swap", "Arm orientation",
           ifelse(is.na(s$error), NA, "Wrong value"))))
NV <- sum(s$tool == "claude" & s$arm == "medrev")  # scored values per condition
ETYPES <- c("Value not in abstract", "Wrong value", "Arm orientation", "Omission")
ECOL <- c("#B2182B", "#EF8A62", "#BDBDBD", "#67A9CF")
et <- sapply(1:4, function(j) table(factor(s$etype[s$tool == CELLS$tool[j] & s$arm == CELLS$arm[j]], ETYPES)))
pdf_fig("manuscript/figures/fig3.pdf", 6.2, 3.4, {
  par(mar = c(4, 11, 1, 1))
  barplot(et, horiz = TRUE, col = ECOL, border = NA, las = 1, cex.names = .8, cex.axis = .8,
          names.arg = paste(TOOL[CELLS$tool], ARM[CELLS$arm], sep = "\n"),
          xlab = sprintf("Incorrect values (of %d per condition)", NV), xlim = c(0, max(colSums(et)) * 1.35))
  legend("topright", ETYPES, fill = ECOL, border = NA, bty = "n", cex = .75)
})

# ---- Figure 4: fidelity and traceability profile -------------------------------------
fid <- merge(x$fidelity, x$traceability)
METRIC <- c(as_written = "Numbers as written", null_when_absent = "Null when not reported",
            completeness = "Reported values returned", vocab = "Allowed measure code",
            quote_coverage = "Value has a quote", quote_fidelity = "Quote found in abstract",
            grounded = "Value found in abstract")
pdf_fig("manuscript/figures/fig4.pdf", 6.2, 4.4, {
  par(mar = c(7, 10, 1, 1)); k <- length(METRIC)
  plot(NA, xlim = c(0, 1), ylim = c(.5, k + .5), yaxt = "n", xaxt = "n", xlab = "Share of values (%)", ylab = "")
  axis(1, at = seq(0, 1, .2), labels = seq(0, 100, 20), cex.axis = .8)
  axis(2, at = k:1, labels = METRIC, las = 1, cex.axis = .8, tick = FALSE)
  abline(h = 1:k, col = "grey92")
  for (t in c("claude", "codex")) {
    o <- if (t == "claude") .12 else -.12
    m <- unlist(fid[fid$tool == t & fid$arm == "medrev", names(METRIC)])
    n <- unlist(fid[fid$tool == t & fid$arm == "naive", names(METRIC)])
    # Quote metrics do not exist for the plain prompt (no quotes): plot medrev only.
    segments(n, k:1 + o, m, k:1 + o, col = "grey70")
    points(m, k:1 + o, pch = PCH[t], col = COL["medrev"]); points(n, k:1 + o, pch = PCH[t], col = COL["naive"])
  }
  legend_cells(-.5)
})

# ---- Table 1: main results ------------------------------------------------------------
row <- function(lab, f) c(lab, vapply(1:4, function(j) f(CELLS$tool[j], CELLS$arm[j]), ""))
cnt <- function(types) function(t, a) as.character(sum(s$error[s$tool == t & s$arm == a] %in% types))
sh <- function(tab, col) function(t, a) { y <- get(tab, col, t, a); if (is.nan(y)) "--" else pct(y) }
d <- x$diff
rows <- list(
  "\\multicolumn{5}{@{}l}{\\textit{Accuracy, \\% (95\\% CI)}}",
  row("All 11 fields", function(t, a) with(x$accuracy[x$accuracy$tool == t & x$accuracy$arm == a, ], ci(est, lo, hi))),
  row("Trials with all fields correct", function(t, a)
    with(x$trial_exact[x$trial_exact$tool == t & x$trial_exact$arm == a, ], ci(est, lo, hi))),
  row("Paired difference, medrev $-$ plain", function(t, a)
    if (a == "naive") "" else with(d[d$tool == t, ], sprintf("%s (%s to %s)", pct(diff), pct(lo), pct(hi)))),
  sprintf("\\multicolumn{5}{@{}l}{\\textit{Incorrect values, n (of %d)}}", NV),
  row("Value not in abstract", cnt(c("hallucination", "derived value", "value not in source"))),
  row("Wrong value", cnt("wrong value")),
  row("Arm orientation", cnt("arm swap")),
  row("Omission", cnt("omission")),
  "\\multicolumn{5}{@{}l}{\\textit{Fidelity and traceability, \\%}}",
  row("Numbers as written", sh(fid, "as_written")),
  row("Null when not reported", sh(fid, "null_when_absent")),
  row("Allowed measure code", sh(fid, "vocab")),
  row("Value has a verbatim quote", sh(fid, "quote_coverage")),
  "\\multicolumn{5}{@{}l}{\\textit{Reproducibility over 3 runs}}",
  row("Cells identical in all runs, \\%", sh(x$agreement, "value")),
  row("Fleiss' $\\kappa$, effect measure", function(t, a) formatC(get(x$kappa, "kappa", t, a), format = "f", digits = 2)),
  "\\multicolumn{5}{@{}l}{\\textit{Review and cost, per trial}}",
  row("Values left to check by hand", function(t, a) formatC(get(x$burden, "to_check_per_trial", t, a), format = "f", digits = 2)),
  row("Output tokens, median", function(t, a) format(round(get(x$verbosity, "output_tokens", t, a)))),
  row("Seconds, median", function(t, a) formatC(get(x$verbosity, "seconds", t, a), format = "f", digits = 1)))
tex_row <- function(r) if (length(r) == 1) paste0(r, "\\\\") else paste0(paste(r, collapse = " & "), "\\\\")
writeLines(c("\\begin{tabular}{@{}lcccc@{}}", "\\toprule",
             " & \\multicolumn{2}{c}{Claude Sonnet 5.5} & \\multicolumn{2}{c}{GPT-6 Astra}\\\\",
             "\\cmidrule(lr){2-3}\\cmidrule(l){4-5}", " & medrev & Plain & medrev & Plain\\\\", "\\midrule",
             vapply(rows, tex_row, ""), "\\bottomrule", "\\end{tabular}"), "manuscript/tables/tab1.tex")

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
             "\\bottomrule", "\\end{tabular}"), "manuscript/tables/tab2.tex")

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
writeLines(mac, "manuscript/numbers.tex")
