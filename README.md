# code-paper-medrev

Code and data for the medrev paper: LLM data extraction from RCT abstracts,
with and without the [medrev](https://github.com/ielbadisy/medrev) extraction
contract.

- `R/01-sample.R`: build the sample from Europe PMC
- `R/02-gold-check.R`: check the reference standard
- `R/03-run.R`: run the extractions (`R/llm.R` holds the model calls)
- `R/04-score.R`: score the runs against the reference standard
- `data/`: candidates, screening decisions, reference standard
- `results/`: extraction runs and scores
- `manuscript/`: paper sources
