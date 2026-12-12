# 04-export.R: export the model runs to plain CSV, the input of every later script.
# Input:  results/runs/<tool>-<arm>-r<rep>.rds (from 03-run.R; kept local, not in the repository)
# Output: results/calls.csv        one row per model call: run metadata, tokens, seconds, raw reply
#         results/extractions.csv  medrev condition: the parsed extraction of each call, as
#                                  stored by extract() (JSON with a value and a quote per field)

# SET=recent in the environment runs the same step on the recent trials (10-recent-sample.R).
SET <- if (Sys.getenv("SET") == "recent") "recent-" else ""
files <- list.files(paste0("results/", SET, "runs"), pattern = "\\.rds$", full.names = TRUE)
runs <- lapply(files, readRDS)
calls <- do.call(rbind, lapply(runs, function(x) with(x$meta, data.frame(
  tool, arm, rep, model, cli, run_at = at,
  order = x$key$order[match(x$calls$record_id, x$key$record_id)], record_id = x$calls$record_id,
  prompt_tokens = x$calls$prompt_tokens, output_tokens = x$calls$output_tokens,
  seconds = round(x$calls$seconds, 2), response = x$calls$response))))
ext <- do.call(rbind, lapply(Filter(function(x) x$meta$arm == "medrev", runs), function(x) {
  d <- as.data.frame(x$insights)
  data.frame(tool = x$meta$tool, rep = x$meta$rep, d[c("insight_id", "type", "record_id", "chunk_ids",
                                                       "n_chunks", "data", "model", "at")])
}))
o <- with(calls, order(tool, arm, rep, order)); calls <- calls[o, ]
ext <- ext[with(ext, order(tool, rep, record_id)), ]
write.csv(calls, paste0("results/", SET, "calls.csv"), row.names = FALSE)
write.csv(ext, paste0("results/", SET, "extractions.csv"), row.names = FALSE)
