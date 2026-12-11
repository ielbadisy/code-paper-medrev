# llm.R: model callbacks used by both arms, run through the vendors' CLIs.
# Each call runs in an empty directory with no tools, no project files and no
# session persistence, so the prompt is the only input. Every call is logged
# (model, tokens, seconds, raw response) to `.calls` for verbosity and runtime.

`%||%` <- function(a, b) if (is.null(a)) b else a

.calls <- new.env()
.calls$log <- list()

.sandbox <- file.path(tempdir(), "llm-empty")
dir.create(.sandbox, showWarnings = FALSE)

.models <- list(
  claude = list(cli = "claude", model = "claude-sonnet-5-5"),
  codex  = list(cli = "codex",  model = "gpt-6-astra", effort = "low")
)

log_call <- function(tool, model, prompt_tokens, output_tokens, seconds, response) {
  .calls$log[[length(.calls$log) + 1L]] <- data.frame(
    tool = tool, model = model, prompt_tokens = prompt_tokens %||% NA_real_,
    output_tokens = output_tokens %||% NA_real_, seconds = seconds,
    response = response, stringsAsFactors = FALSE)
}

# Empty output means the CLI failed (usage limit, network), not a model answer:
# retry with backoff, then stop so a failed call never enters the results.
run_cli <- function(cmd, args, input, tries = 4L) {
  pf <- tempfile(fileext = ".txt"); writeLines(input, pf, useBytes = TRUE)
  on.exit(unlink(pf))
  for (i in seq_len(tries)) {
    out <- paste(suppressWarnings(system2(cmd, args, stdin = pf, stdout = TRUE, stderr = FALSE)),
                 collapse = "\n")
    if (ok_out(cmd, out)) return(out)
    Sys.sleep(30 * i)
  }
  stop(cmd, " returned no usable output after ", tries, " tries")
}

ok_out <- function(cmd, out) {
  if (!nzchar(trimws(out))) return(FALSE)
  if (cmd != "claude") return(grepl('"agent_message"', out, fixed = TRUE))
  j <- tryCatch(jsonlite::fromJSON(out, simplifyVector = FALSE), error = function(e) list())
  !isTRUE(j$is_error) && nzchar(j$result %||% "")
}

claude_cli <- function(model = .models$claude$model) {
  function(prompt, ...) {
    force(prompt)
    t0 <- Sys.time()
    old <- setwd(.sandbox); on.exit(setwd(old))
    raw <- run_cli("claude", c("-p", "--model", model, "--output-format", "json",
                               "--tools", shQuote(""), "--setting-sources", shQuote(""),
                               "--strict-mcp-config", "--no-session-persistence",
                               "--system-prompt", shQuote("You are a careful assistant.")),
                   prompt)
    j <- tryCatch(jsonlite::fromJSON(raw, simplifyVector = FALSE), error = function(e) list())
    u <- j$usage %||% list()
    txt <- j$result %||% ""
    log_call("claude", model,
             sum(unlist(u[c("input_tokens", "cache_creation_input_tokens", "cache_read_input_tokens")])),
             u$output_tokens, as.numeric(difftime(Sys.time(), t0, units = "secs")), txt)
    txt
  }
}

codex_cli <- function(model = .models$codex$model, effort = .models$codex$effort) {
  function(prompt, ...) {
    force(prompt)
    t0 <- Sys.time()
    raw <- run_cli("codex", c("exec", "--skip-git-repo-check", "--ephemeral",
                              "--sandbox", "read-only", "--json", "-C", .sandbox,
                              "-m", model, "-c", shQuote(sprintf("model_reasoning_effort=\"%s\"", effort)),
                              "-"),
                   prompt)
    ev <- lapply(strsplit(raw, "\n")[[1]], function(l)
      tryCatch(jsonlite::fromJSON(l, simplifyVector = FALSE), error = function(e) NULL))
    ev <- Filter(Negate(is.null), ev)
    msgs <- vapply(Filter(function(e) identical(e$type, "item.completed") &&
                            identical(e$item$type, "agent_message"), ev),
                   function(e) e$item$text %||% "", character(1))
    usage <- Filter(function(e) identical(e$type, "turn.completed"), ev)
    u <- if (length(usage)) usage[[length(usage)]]$usage else list()
    txt <- paste(msgs, collapse = "\n")
    log_call("codex", model, u$input_tokens,
             sum(unlist(u[c("output_tokens", "reasoning_output_tokens")])),
             as.numeric(difftime(Sys.time(), t0, units = "secs")), txt)
    txt
  }
}

llm_for <- function(tool) switch(tool, claude = claude_cli(), codex = codex_cli())
