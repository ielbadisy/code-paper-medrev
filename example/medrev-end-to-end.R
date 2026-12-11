# medrev-end-to-end.R: a complete worked example of medrev, from literature search to a pooled
# meta-analysis, on one question: does dexmedetomidine, compared with placebo, reduce postoperative
# delirium in adults?
#
# Steps: search Europe PMC -> deduplicate -> screen -> PRISMA counts -> find and download open-access
# PDFs -> extract outcome data with a language model (value + verbatim quote per field), from the
# abstracts first and from the full texts where counts are missing -> verify()
# -> effect sizes -> random-effects meta-analysis (metafor) -> forest plot -> bibliography.
#
# Needs: R >= 4.2, medrev, metafor; a language model reachable from R (see `llm` below).
# Optional: Sys.setenv(MEDREV_EMAIL = "you@example.org") lets resolve() also query Unpaywall.
# Output: example/output/ (PDFs, screening sheet, extraction tables, forest plot, references.bib)

library(medrev)
OUT <- "example/output"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

# ---- 1. Search ---------------------------------------------------------------------------
# Europe PMC indexes all of PubMed/MEDLINE. The query is ordinary Europe PMC syntax.
# The drug must be in the title: a trial that only mentions it as background is not about it.
r <- pubmed('TITLE:dexmedetomidine AND (TITLE:delirium OR ABSTRACT:delirium) AND
             (PUB_TYPE:"Randomized Controlled Trial") AND OPEN_ACCESS:Y AND HAS_ABSTRACT:Y',
            n = 150, years = c(2020, 2025))
searchlog(r)

# ---- 2. Deduplicate ------------------------------------------------------------------------
# Exact matches on DOI/PMID, then fuzzy title matching: near-duplicates are flagged for review.
r <- dedup(r, fuzzy = TRUE)

# ---- 3. Screen -----------------------------------------------------------------------------
# Rules work like subset() on the record table. Each rule is logged with its reason, and the
# log drives the PRISMA counts. A reviewer can also screen by hand in a CSV sheet:
#   screen(r, file = "screen.csv") writes it; fill in `decision`; r <- screen(r, sheet = "screen.csv").
r <- screen(r, exclude = !grepl("delirium", paste(title, abstract), ignore.case = TRUE),
            reason = "delirium not an outcome")
r <- screen(r, exclude = grepl("protocol|secondary analysis|post hoc|meta-analysis|children|pediatric",
                               title, ignore.case = TRUE),
            reason = "protocol, secondary report, review or paediatric")
r <- screen(r, exclude = !grepl("placebo|saline", paste(title, abstract), ignore.case = TRUE),
            reason = "no placebo comparator")
r <- screen(r, exclude = grepl("treatment of .*delirium|critically ill", title, ignore.case = TRUE),
            reason = "not prevention after surgery")
# A rule applies to every record, decided or not, so "include the rest" must say so explicitly.
r <- screen(r, include = is.na(decision))
prisma(r)

# ---- 4. Open-access full texts ------------------------------------------------------------
# resolve() finds a legal open-access PDF for each record; fetch() downloads them and logs
# every attempt. Closed-access records are logged, never scraped.
src <- if (nzchar(Sys.getenv("MEDREV_EMAIL"))) c("europepmc", "unpaywall", "citation_meta") else
  c("europepmc", "citation_meta")
r <- resolve(r, sources = src)
dl <- fetch(r, dir = file.path(OUT, "pdfs"), which = "included", name = "{year}_{pmid}")
with(as.data.frame(dl), table(status, reason, useNA = "ifany"))   # why a download failed

# ---- 5. Extract with a language model -------------------------------------------------------
# medrev calls any function(prompt, ...) that returns the model's text. This one uses the Claude
# Code CLI. Any other model works the same way, for example with the ellmer package:
#   chat <- ellmer::chat_openai(); llm <- function(prompt, ...) chat$clone()$chat(prompt, echo = "none")
llm <- function(prompt, ...) {
  out <- system2("claude", c("-p", "--model", "claude-sonnet-5-5", "--tools", shQuote("")),
                 input = prompt, stdout = TRUE)
  paste(out, collapse = "\n")
}

# First pass on the abstracts, which is fast. The "ma" form asks for one row per outcome with
# arm-level counts, the effect measure, estimate and CI; every value comes back with a verbatim quote.
ma_form <- form("ma", measure = "binary")
ch <- chunk(r, which = "included")
ma <- extract(ch, llm, form = ma_form, model = "claude-sonnet-5-5")

# Many abstracts give the outcome as percentages only. medrev never computes counts that are not
# written, so those values come back empty. Second pass: read the downloaded PDFs and extract again
# from the full text, only for trials with a delirium outcome but no arm counts.
num <- c("events_e", "n_e", "events_c", "n_c")
ab <- as.data.frame(extractions(ma, type = "effect"))
ab[num] <- lapply(ab[num], function(z) suppressWarnings(as.numeric(z)))
has_counts <- unique(ab$record_id[grepl("delirium", ab$outcome, ignore.case = TRUE) & complete.cases(ab[num])])
ft <- pdftext(r, dir = file.path(OUT, "pdfs"), name = "{year}_{pmid}")
ftd <- as.data.frame(ft)
need <- setdiff(ftd$id[ftd$status == "available"], has_counts)
chf <- chunk(r, which = "included", fulltext = ft)
chf <- chf[chf$record_id %in% need, ]
maf <- extract(chf, llm, form = ma_form, model = "claude-sonnet-5-5")

# ---- 6. Verify ----------------------------------------------------------------------------
# Deterministic checks, no model: quote found in the source, number found in its quote,
# CI order, events <= n, counts that point away from the reported ratio, and more.
issues <- rbind(as.data.frame(verify(ma, ch)), as.data.frame(verify(maf, chf)))
issues
# Full-text rows first, so they win over the abstract rows of the same trial below.
ex <- rbind(transform(as.data.frame(extractions(maf, type = "effect", quotes = TRUE)), source = "full text"),
            transform(as.data.frame(extractions(ma, type = "effect", quotes = TRUE)), source = "abstract"))
write.csv(ex, file.path(OUT, "extractions.csv"), row.names = FALSE)
write.csv(issues, file.path(OUT, "issues.csv"), row.names = FALSE)

# ---- 7. Effect sizes --------------------------------------------------------------------------
# One measure for every study: log odds ratios computed from the extracted arm counts with
# metafor::escalc(), whatever measure each paper reported. Keep the delirium outcome, one row per
# study, and set aside studies with a verify() error or warning until a reviewer has checked them.
ex[num] <- lapply(ex[num], function(z) suppressWarnings(as.numeric(z)))
d <- ex[grepl("delirium", ex$outcome, ignore.case = TRUE) & complete.cases(ex[num]), ]
# The contrast must be the one in the question: dexmedetomidine in the intervention arm only, and
# placebo in the other. Without this line a trial with the arms reversed would be pooled backwards.
dex <- "dexmedetomidine|\\bdex\\b"; pla <- "placebo|saline"
d <- d[grepl(dex, d$group_e, ignore.case = TRUE) & !grepl(dex, d$group_c, ignore.case = TRUE) &
         grepl(pla, d$group_c, ignore.case = TRUE), ]
# One row per study: the first outcome row listed. A trial with several doses or time points has
# several rows, and the choice matters: set it in the protocol. Here it is the lowest dose listed first.
d <- d[!duplicated(d$record_id), ]
d <- d[!d$record_id %in% issues$record_id[issues$severity %in% c("error", "warning")], ]
rec <- as.data.frame(r)[match(d$record_id, as.data.frame(r)$id), ]
d$study <- paste(sub("[ ,;].*", "", rec$authors), rec$year)
d <- metafor::escalc("OR", ai = events_e, n1i = n_e, ci = events_c, n2i = n_c, data = d, slab = study)
write.csv(d, file.path(OUT, "effectsizes.csv"), row.names = FALSE)
# Read this table before trusting the pooled estimate: right arms, right outcome, right counts?
d[c("study", "outcome", "group_e", "events_e", "n_e", "group_c", "events_c", "n_c", "source")]

# ---- 8. Meta-analysis -------------------------------------------------------------------------
fit <- metafor::rma(yi, vi, data = d, method = "REML")
fit
metafor::predict.rma(fit, transf = exp)
pdf(file.path(OUT, "forest.pdf"), 7, 2 + 0.3 * nrow(d))
metafor::forest(fit, atransf = exp, xlab = "Odds ratio, postoperative delirium (dexmedetomidine vs control)")
invisible(dev.off())

# ---- 9. Report -------------------------------------------------------------------------------
bibliography(r, file.path(OUT, "references.bib"), which = "included")
prisma(r)
