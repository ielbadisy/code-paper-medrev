# 04-score.R: score every extracted value against the reference standard.
# Input:  results/runs/*.rds, data/gold.csv, data/candidates.csv
# Output: results/values.csv    one row per tool x arm x run x trial x field
#         results/responses.csv one row per model call (verbosity, cost, time)
#         results/issues.csv    verify() issues of the medrev arm (re-run with installed medrev)
# Metric definitions: protocol section 4.

suppressMessages(library(medrev))
mr <- function(n) getFromNamespace(n, "medrev")
parse_form <- mr("mr_parse_form"); json_block <- mr("mr_json_block")
norm_text <- mr("mr_norm_text"); number_in <- mr("mr_number_in")

f <- readRDS("results/form.rds")
gold <- read.csv("data/gold.csv", colClasses = c(registration = "character"))
cand <- read.csv("data/candidates.csv", colClasses = c(pmid = "character"))
abstract <- setNames(cand$abstract, cand$order)

# verify() is deterministic, so it is re-run here on the stored extractions with
# the installed medrev, not read from the run files: flags reflect the released
# checks, while the model outputs stay fixed.
s <- cand[cand$order %in% gold$order, ]
ch <- suppressMessages(chunk(medrev(data.frame(title = s$title, pmid = s$pmid, doi = s$doi,
                                               journal = s$journal, year = s$year, abstract = s$abstract),
                                    source = "europepmc"), size = 2000, overlap = 100, which = "all"))

scored <- c("registration", "n_total", "events_e", "n_e", "events_c", "n_c",
            "measure", "estimate", "ci_low", "ci_high", "p_value")
numeric_f <- setdiff(scored, c("registration", "measure"))
text_f <- setdiff(f$field, scored)
codes <- c("OR", "RR", "RD", "HR", "MD", "SMD")

measure_code <- function(x) {
  if (is.na(x)) return(NA_character_)
  u <- toupper(trimws(x)); if (u %in% codes) return(u)
  l <- tolower(x)
  if (grepl("hazard", l)) return("HR")
  if (grepl("odds", l)) return("OR")
  if (grepl("risk ratio|relative risk|rate ratio|risk ratio", l)) return("RR")
  if (grepl("standardi[sz]ed mean", l)) return("SMD")
  if (grepl("mean difference", l)) return("MD")
  if (grepl("difference", l)) return("RD")
  NA_character_
}
reg_norm <- function(x) toupper(gsub("[^A-Za-z0-9-]", "", x))
in_source <- function(v, txt) !is.na(v) && number_in(v, txt)
eqn <- function(a, b) !is.na(a) && !is.na(b) && abs(a - b) <= 1e-6 * max(1, abs(b))

# ---- collect values ---------------------------------------------------------
files <- list.files("results/runs", pattern = "\\.rds$", full.names = TRUE)
vals <- list(); resp <- list(); iss <- list()
for (fl in files) {
  x <- readRDS(fl); m <- x$meta
  calls <- x$calls
  key <- x$key
  for (k in seq_len(nrow(calls))) {
    rid <- calls$record_id[[k]]
    ord <- key$order[key$record_id == rid]
    txt <- calls$response[[k]]
    p <- parse_form(txt, f)
    blk <- json_block(txt)
    resp[[length(resp) + 1]] <- data.frame(
      tool = m$tool, arm = m$arm, rep = m$rep, order = ord, parsed = !is.null(p),
      chars = nchar(txt), outside_json = nchar(txt) - if (is.null(blk)) 0 else nchar(blk),
      prompt_tokens = calls$prompt_tokens[[k]], output_tokens = calls$output_tokens[[k]],
      seconds = calls$seconds[[k]])
    o <- if (is.null(p)) NULL else p[[1]]
    vals[[length(vals) + 1]] <- data.frame(
      tool = m$tool, arm = m$arm, rep = m$rep, order = ord, field = f$field,
      value = vapply(f$field, function(fd) if (is.null(o)) NA_character_ else as.character(o[[fd]]$value), ""),
      quote = vapply(f$field, function(fd) if (is.null(o)) NA_character_ else as.character(o[[fd]]$quote), ""),
      parsed = !is.null(o), row.names = NULL)
  }
  if (m$arm == "medrev") x$issues <- suppressMessages(verify(x$insights, ch))
  if (m$arm == "medrev" && nrow(x$issues)) {
    i <- as.data.frame(x$issues)
    i$order <- key$order[match(i$record_id, key$record_id)]
    iss[[length(iss) + 1]] <- cbind(tool = m$tool, rep = m$rep, i[, c("order", "field", "check", "severity", "value")])
  }
}
v <- do.call(rbind, vals); r <- do.call(rbind, resp)
issues <- if (length(iss)) do.call(rbind, iss) else data.frame()

# A value not written in the abstract but computable from it: a total from the
# two arms, or an event count from a reported percentage and arm size.
derivable <- function(fd, x, g, txt) {
  if (is.na(x)) return(FALSE)
  if (fd == "n_total") return(eqn(x, sum(g$n_e, g$n_c)))
  if (fd %in% c("events_e", "events_c")) {
    n <- g[[sub("events", "n", fd)]]
    if (is.na(n)) return(FALSE)
    pct <- as.numeric(regmatches(txt, gregexpr("\\d+(\\.\\d+)?(?=\\s?%)", txt, perl = TRUE))[[1]])
    return(any(abs(round(pct * n / 100) - x) < 1e-9))
  }
  FALSE
}

# ---- score one trial's values ----------------------------------------------------
score_trial <- function(d) {
  g <- gold[gold$order == d$order[1], ]
  txt <- abstract[[as.character(d$order[1])]]
  pv <- setNames(d$value, d$field)
  num <- function(fd) suppressWarnings(as.numeric(pv[[fd]]))
  # orientation of arm-level fields
  arm_f <- c("events_e", "n_e", "events_c", "n_c"); sw <- c("events_c", "n_c", "events_e", "n_e")
  straight <- sum(mapply(function(a, b) eqn(num(a), g[[b]]), arm_f, arm_f))
  swapped <- sum(mapply(function(a, b) eqn(num(a), g[[b]]), arm_f, sw))
  is_swap <- swapped > straight
  # alternative reported measure accepted as a whole triple
  pm <- measure_code(pv[["measure"]])
  use_alt <- !is.na(g$alt_estimate) && eqn(num("estimate"), g$alt_estimate)
  gv <- function(fd) {
    if (use_alt && fd %in% c("estimate", "ci_low", "ci_high", "measure")) {
      return(g[[paste0("alt_", if (fd == "estimate") "estimate" else fd)]])
    }
    g[[fd]]
  }
  out <- lapply(scored, function(fd) {
    gval <- gv(fd)
    gna <- is.na(gval) || (is.character(gval) && !nzchar(gval))
    pna <- is.na(pv[[fd]])
    correct <- FALSE; err <- NA_character_
    if (fd == "registration") {
      correct <- if (gna) pna || !grepl("[0-9]{4}", pv[[fd]]) else (!pna && grepl(reg_norm(gval), reg_norm(pv[[fd]]), fixed = TRUE))
    } else if (fd == "measure") {
      correct <- if (gna) pna else identical(pm, gval)
    } else {
      correct <- if (gna) pna else eqn(num(fd), gval)
    }
    if (!correct) {
      p_in <- if (fd %in% numeric_f) in_source(num(fd), txt) else TRUE
      err <- if (!gna && pna) "omission"
        else if (gna && !p_in && derivable(fd, num(fd), g, txt)) "derived value"
        else if (gna && !p_in) "hallucination"
        else if (fd %in% arm_f && is_swap) "arm swap"
        else if (!p_in) "value not in source"
        else "wrong value"
    }
    data.frame(field = fd, gold = as.character(gval), gold_na = gna, correct = correct, error = err)
  })
  do.call(rbind, out)
}

v$key <- paste(v$tool, v$arm, v$rep, v$order)
sc <- do.call(rbind, lapply(split(v, v$key), function(d) cbind(d[1, c("tool", "arm", "rep", "order")], score_trial(d), row.names = NULL)))
v <- merge(v, sc, by = c("tool", "arm", "rep", "order", "field"), all.x = TRUE)

# ---- traceability and fidelity per value --------------------------------------------
v$abstract_norm <- NULL
v$has_value <- !is.na(v$value)
v$has_quote <- !is.na(v$quote) & nzchar(trimws(v$quote))
v$numeric <- v$field %in% numeric_f
v$quote_found <- NA; v$num_in_quote <- NA; v$grounded <- NA
for (i in which(v$has_value)) {
  txt <- abstract[[as.character(v$order[i])]]
  if (v$has_quote[i]) v$quote_found[i] <- grepl(norm_text(v$quote[i]), norm_text(txt), fixed = TRUE)
  if (v$numeric[i]) {
    x <- suppressWarnings(as.numeric(v$value[i]))
    v$grounded[i] <- in_source(x, txt)
    if (v$has_quote[i]) v$num_in_quote[i] <- number_in(x, v$quote[i])
  } else if (v$field[i] == "measure") {
    v$grounded[i] <- TRUE
  } else if (v$field[i] == "registration") {
    v$grounded[i] <- grepl(reg_norm(v$value[i]), reg_norm(txt), fixed = TRUE)
  } else {
    w <- unique(strsplit(norm_text(v$value[i]), " ")[[1]]); w <- w[nchar(w) >= 4]
    at <- norm_text(txt)
    v$grounded[i] <- if (!length(w)) TRUE else mean(vapply(w, function(z) grepl(z, at, fixed = TRUE), TRUE)) >= 0.8
  }
}
v$measure_code_ok <- ifelse(v$field == "measure" & v$has_value, toupper(trimws(v$value)) %in% codes, NA)

# verify() flags (error or warning) on scored values, medrev arm
if (nrow(issues)) {
  fl <- issues[issues$severity %in% c("error", "warning"), ]
  fl <- unique(fl[, c("tool", "rep", "order", "field")]); fl$flagged <- TRUE
  fl$arm <- "medrev"
  v <- merge(v, fl, by = c("tool", "arm", "rep", "order", "field"), all.x = TRUE)
}
if (!"flagged" %in% names(v)) v$flagged <- NA
v$flagged[v$arm == "medrev" & is.na(v$flagged)] <- FALSE

v$key <- NULL
write.csv(v, "results/values.csv", row.names = FALSE)
write.csv(r, "results/responses.csv", row.names = FALSE)
write.csv(issues, "results/issues.csv", row.names = FALSE)
cat(sprintf("%d values, %d responses, %d issues\n", nrow(v), nrow(r), nrow(issues)))
