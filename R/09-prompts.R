# 09-prompts.R: the exact prompts of both conditions, for the supplement.
# Input:  data/candidates.csv, data/gold.csv; R/form.R
# Output: results/prompt-medrev.txt, results/prompt-plain.txt (first trial of the sample)

suppressMessages(library(medrev))
source("R/form.R")
mr <- function(n) getFromNamespace(n, "medrev")
cand <- read.csv("data/candidates.csv", colClasses = c(pmid = "character"))
gold <- read.csv("data/gold.csv")
s <- cand[cand$order == min(gold$order), ]
ch <- as.data.frame(suppressMessages(chunk(medrev(data.frame(title = s$title, pmid = s$pmid, abstract = s$abstract),
                                                  source = "europepmc"), size = 2000, overlap = 100, which = "all")))
# As extract() builds it: evidence block "[chunk id] text", then the form schema.
evidence <- paste(sprintf("[%s] %s", ch$chunk_id, ch$text), collapse = "\n\n")
p <- gsub("{schema}", mr("mr_form_prompt_schema")(f),
          mr("mr_render_prompt")(mr(".mr_extract_prompt"), evidence), fixed = TRUE)
writeLines(p, "results/prompt-medrev.txt")
writeLines(naive_prompt(paste(ch$text, collapse = " ")), "results/prompt-plain.txt")
