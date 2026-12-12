# code-paper-medrev

Code and data for the paper *A quote-and-verify contract for data extraction with large language
models: a paired evaluation on randomised trial abstracts*.

The study extracts 11 fields from 30 randomised trial abstracts with two models (Claude Sonnet 5.5,
GPT-6 Astra), with and without the [medrev](https://CRAN.R-project.org/package=medrev) extraction
contract, three runs each (360 extractions), and scores every value against a hand-built reference
standard.

## Reproduce

Run every script from this folder, in order. Steps 4 to 8 read only the CSV files in `data/` and
`results/`, so the full analysis reproduces without model access:

```sh
Rscript R/05-score.R && Rscript R/06-analyse.R && Rscript R/07-validate.R && Rscript R/08-report.R
```

| Step | Script | Input | Output |
|---|---|---|---|
| 1 | `01-sample.R` | Europe PMC (network) | `data/candidates.csv` |
| 2 | `02-gold-check.R` | `data/gold.csv`, `data/candidates.csv` | `results/gold-check.csv` |
| 3 | `03-run.R <tool> 3` | model CLIs (`claude`, `codex`) | `results/runs/*.rds` (local only) |
| 4 | `04-export.R` | `results/runs/*.rds` | `results/calls.csv`, `results/extractions.csv` |
| 5 | `05-score.R` | `results/calls.csv`, `results/extractions.csv`, `data/` | `results/values.csv`, `results/responses.csv`, `results/issues.csv` |
| 6 | `06-analyse.R` | step 5 output | `results/tab-*.csv` |
| 7 | `07-validate.R` | `data/`, `results/extractions.csv`, `results/issues.csv` | `results/tab-escalc.csv`, `results/tab-seeded.csv`, `results/seeded-errors.csv`, `results/tab-hand.csv` |
| 8 | `08-report.R` | `results/` | figures, tables, `results/session-info.txt` |
| 9 | `09-prompts.R` | `data/`, `R/form.R` | `results/prompt-medrev.txt`, `results/prompt-plain.txt` |
| 10 | `10-recent-sample.R` | Europe PMC (network) | `data/recent-candidates.csv` |

**Recent trials.** Nine trials first published after both models were in use repeat the evaluation on
text that cannot be in the training data. Steps 2 to 6 run on them with `SET=recent`, and every file
then starts with `recent-`:

```sh
SET=recent Rscript R/05-score.R && SET=recent Rscript R/06-analyse.R
```

Shared code: `R/form.R` (the extraction form of both conditions and the plain prompt), `R/llm.R`
(model calls through the vendor CLIs, used by step 3 only).

## Worked example

`example/medrev-end-to-end.R` runs medrev on a new question, from search to a pooled estimate:
does dexmedetomidine, compared with placebo, reduce postoperative delirium? It searches Europe PMC, deduplicates, screens,
reports PRISMA counts, downloads the open-access PDFs, extracts outcome data with a language model
(abstracts first, full texts where counts are missing), runs `verify()`, computes log odds ratios
with `metafor::escalc()`, fits a random-effects model and draws a forest plot. Run it from this
folder with `Rscript example/medrev-end-to-end.R`; it needs network access and a language model
(see the `llm` function at step 5).

## Data

- `data/candidates.csv`: 211 pre-filtered records in random order (seed 20261019), with abstracts.
- `data/screening.csv`: eligibility decisions on the first 75 records.
- `data/gold.csv`: reference standard, 30 trials x 11 fields, values as written in the abstract.
- `data/recent-*.csv`: the same three files for the recent trials (14 candidates, 9 eligible). These
  reference values were drafted by an AI assistant before any model call.
- `results/calls.csv`: one row per model call (360): model, CLI version, time of run, tokens,
  seconds and the raw reply.
- `results/extractions.csv`: medrev condition, the extraction stored by `extract()` for each call
  (JSON, one value and one verbatim quote per field).
- `results/values.csv`: one row per extracted value, scored (correct, error type, quote and
  grounding checks, `verify()` flag).

## Software

R 4.5.1, medrev 0.9.0, metafor 4.8.0, basetable 1.5.1. `results/session-info.txt` lists every
package version. Step 5 re-runs `verify()` with the installed medrev on the stored extractions; the
model outputs are fixed.
