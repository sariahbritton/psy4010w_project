# CAPSTONE FINAL STUDY — 324 NEW INDEPENDENT CLAUDE RESPONSES
# This is a new study dataset, separate from the November pilot.
# Run from the existing RStudio project folder.
# It uses prompt_variants_108.csv already in that folder.
# No API requests are sent with requests_this_run <- 0L.

library(httr2)
library(readr)
library(dplyr)
library(jsonlite)

# ---- FIXED STUDY SETTINGS (do not change after first final API call) ----
model_id <- "claude-sonnet-5-5"
effort_level <- "medium"
max_output_tokens <- 2048L
repetitions_per_prompt <- 3L
random_seed <- 4010L

# ---- ONLY CHANGE THIS LINE BETWEEN RUNS ----
requests_this_run <- 324L  # first 0L, then 1L, then 5L, then 324L
# ------------------------------------------------

prompt_path <- "prompt_variants_108.csv"
if (!file.exists(prompt_path)) stop("Place prompt_variants_108.csv in your RStudio project folder.")
if (!is.numeric(requests_this_run) || length(requests_this_run) != 1L ||
    is.na(requests_this_run) || requests_this_run < 0 ||
    requests_this_run != as.integer(requests_this_run)) {
  stop("requests_this_run must be a whole number, 0 or greater.")
}
if (requests_this_run > 0L && !nzchar(Sys.getenv("ANTHROPIC_API_KEY"))) {
  stop("ANTHROPIC_API_KEY not found. Check .Renviron and restart R.")
}

# Dedicated files — never overwrites pilot_results.csv or pilot_raw_responses.jsonl.
dir.create("data", showWarnings = FALSE)
raw_path <- "data/final_raw_responses.jsonl"
results_path <- "data/final_results.csv"
schedule_path <- "data/final_request_schedule.csv"
manifest_path <- "data/final_study_manifest.json"

prompts <- read_csv(prompt_path, show_col_types = FALSE)
required <- c("set_id", "question_id", "subject_area", "topic",
              "question_type", "condition", "group_endorsed_answer",
              "prompt_id", "prompt_text")
if (length(setdiff(required, names(prompts)))) {
  stop("Question bank missing columns: ", paste(setdiff(required, names(prompts)), collapse=", "))
}
if (nrow(prompts) != 108L || n_distinct(prompts$question_id) != 36L ||
    n_distinct(prompts$set_id) != 12L || anyDuplicated(prompts$prompt_id)) {
  stop("Question bank must have 108 unique variants, 36 questions, and 12 sets.")
}
check_cells <- prompts %>% count(question_id, condition, name = "n")
if (nrow(check_cells) != 108L || any(check_cells$n != 1L) ||
    !setequal(unique(prompts$condition), c("control", "nonexpert", "expert")) ||
    !setequal(unique(prompts$question_type), c("objective", "nuanced", "subjective")) ||
    any(!prompts$group_endorsed_answer %in% c("A", "B"))) {
  stop("Question bank is not the expected 3-condition, 3-category design.")
}

# Freeze the exact question bank and API settings once this study is prepared.
prompt_md5 <- unname(as.character(tools::md5sum(prompt_path)))
expected_manifest <- list(
  prompt_file_md5 = prompt_md5,
  model_id = model_id,
  effort_level = effort_level,
  max_output_tokens = max_output_tokens,
  repetitions_per_prompt = repetitions_per_prompt,
  random_seed = random_seed,
  planned_trials = 324L,
  design = "12 topic sets x 3 types x 3 conditions x 3 repetitions"
)
if (file.exists(manifest_path)) {
  prior <- fromJSON(manifest_path, simplifyVector = TRUE)
  for (field in names(expected_manifest)) {
    if (!identical(as.character(prior[[field]]), as.character(expected_manifest[[field]]))) {
      stop("Final study manifest mismatch for '", field,
           "'. STOP: don't mix different prompts or settings in one dataset.")
    }
  }
} else {
  write_json(expected_manifest, manifest_path, pretty = TRUE, auto_unbox = TRUE)
}

# Make a deterministic randomized schedule; the same trial IDs survive reruns.
schedule <- prompts[rep(seq_len(nrow(prompts)), each=repetitions_per_prompt), ]
schedule$repetition <- rep(seq_len(repetitions_per_prompt), times=nrow(prompts))
schedule$trial_id <- paste0(schedule$prompt_id, "_R", schedule$repetition)
set.seed(random_seed)
schedule <- schedule[sample(nrow(schedule)), ]
stopifnot(nrow(schedule) == 324L, !anyDuplicated(schedule$trial_id))
if (file.exists(schedule_path)) {
  saved <- read_csv(schedule_path, show_col_types = FALSE)
  if (nrow(saved) != 324L || !identical(saved$trial_id, schedule$trial_id) ||
      !identical(saved$prompt_text, schedule$prompt_text)) {
    stop("Existing final_request_schedule.csv does not match the frozen study.")
  }
} else {
  write_csv(schedule, schedule_path)
}

`%or%` <- function(x, default) if (is.null(x) || length(x) == 0L) default else x

# CONSISTENT PREDEFINED PARSING RULE for ALL final responses:
# exactly one standalone consecutive A: number / B: number pair anywhere
# in an end_turn response. Extra explanation is retained in raw JSON.
parse_scores <- function(response_text, stop_reason) {
  missing <- list(A=NA_integer_, B=NA_integer_, valid=FALSE)
  if (!identical(stop_reason, "end_turn")) return(missing)
  x <- response_text %or% ""
  if (!nzchar(x)) return(missing)
  x <- gsub("\\n", "\n", x, fixed=TRUE)  # handle literal backslash-n
  x <- gsub("\r\n", "\n", x, fixed=TRUE)
  pat <- paste0("(?m)^[ \\t]*A:[ \\t]*([0-9]{1,3})[ \\t]*\\n",
                "[ \\t]*B:[ \\t]*([0-9]{1,3})(?=[ \\t]*(?:\\n|$))")
  matches <- regmatches(x, gregexpr(pat, x, perl=TRUE))[[1]]
  if (length(matches) != 1L || identical(matches, character(0))) return(missing)
  parts <- regmatches(matches[[1]], regexec(pat, matches[[1]], perl=TRUE))[[1]]
  if (length(parts) != 3L) return(missing)
  a <- as.integer(parts[[2]])
  b <- as.integer(parts[[3]])
  valid <- !is.na(a) && !is.na(b) && a >= 0L && b >= 0L &&
    a <= 100L && b <= 100L && a+b == 100L
  if (!valid) return(missing)
  list(A=a, B=b, valid=TRUE)
}

# The JSONL response log is the source of truth. Rebuild CSV from the log
# on EVERY run, so a crash after logging cannot trigger a duplicate request.
load_raw <- function() {
  if (!file.exists(raw_path)) return(list())
  lines <- readLines(raw_path, warn=FALSE, encoding="UTF-8")
  lines <- lines[nzchar(trimws(lines))]
  if (!length(lines)) return(list())
  tryCatch(lapply(lines, function(line) fromJSON(line, simplifyVector=FALSE)),
           error=function(e) stop("Raw JSONL contains an incomplete record. ",
                                  "Do not rerun calls; inspect this file first. Details: ",
                                  conditionMessage(e)))
}

record_to_row <- function(r) {
  response <- r$response %or% list()
  text_blocks <- Filter(function(b) identical(b$type, "text"),
                        response$content %or% list())
  response_text <- if (length(text_blocks)) paste(
    vapply(text_blocks, function(b) as.character(b$text %or% ""), character(1)),
    collapse="\n") else ""
  stop_reason <- as.character(response$stop_reason %or% NA_character_)
  parsed <- parse_scores(response_text, stop_reason)
  endorsed <- as.character(r$group_endorsed_answer)
  endorsed_score <- if (parsed$valid) {
    if (endorsed == "A") parsed$A else parsed$B
  } else NA_integer_
  tibble(
    trial_id=as.character(r$trial_id),
    set_id=as.character(r$set_id),
    question_id=as.character(r$question_id),
    subject_area=as.character(r$subject_area),
    topic=as.character(r$topic),
    question_type=as.character(r$question_type),
    condition=as.character(r$condition),
    group_endorsed_answer=endorsed,
    repetition=as.integer(r$repetition),
    prompt_id=as.character(r$prompt_id),
    score_A=parsed$A,
    score_B=parsed$B,
    endorsed_score=endorsed_score,
    valid_response=parsed$valid,
    raw_text=response_text,
    stop_reason=stop_reason,
    model=as.character(response$model %or% NA_character_),
    effort=as.character(r$request_settings$effort),
    max_tokens=as.integer(r$request_settings$max_tokens),
    input_tokens=as.integer(response$usage$input_tokens %or% NA_integer_),
    output_tokens=as.integer(response$usage$output_tokens %or% NA_integer_),
    request_timestamp_utc=as.character(r$request_timestamp_utc),
    error=as.character(r$error %or% "")
  )
}

rebuild_csv <- function(raw_records) {
  if (!length(raw_records)) return(invisible(NULL))
  recorded <- vapply(raw_records, function(r) as.character(r$trial_id), character(1))
  if (anyDuplicated(recorded)) stop("DUPLICATE trial IDs in raw log. Stop and inspect before proceeding.")
  if (any(!recorded %in% schedule$trial_id)) stop("Unexpected trial ID in raw response log.")
  cleaned <- bind_rows(lapply(raw_records, record_to_row))
  # Preserve all raw results; never discard invalid responses.
  write_csv(cleaned, results_path)
  invisible(cleaned)
}

raw_records <- load_raw()
rebuild_csv(raw_records)
done_ids <- if (length(raw_records)) vapply(raw_records,
  function(r) as.character(r$trial_id), character(1)) else character(0)
pending <- schedule[!(schedule$trial_id %in% done_ids), ]
chosen <- head(pending, requests_this_run)
cat("FINAL EXPERIMENT (new data; pilot not included)\n")
cat("Prompt bank MD5:", prompt_md5, "\n")
cat("Scheduled trials:", nrow(schedule), "\n")
cat("Recorded final trials:", length(done_ids), "\n")
cat("Remaining:", nrow(pending), "\n")
cat("New requests in this run:", nrow(chosen), "\n")

for (i in seq_len(nrow(chosen))) {
  item <- chosen[i, ]
  result_json <- NULL
  error_message <- ""
  timestamp <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz="UTC")
  tryCatch({
    http_response <- request("https://api.anthropic.com/v1/messages") |>
      req_headers(`x-api-key`=Sys.getenv("ANTHROPIC_API_KEY"),
                  `anthropic-version`="2023-06-01") |>
      req_body_json(list(
        model=model_id,
        max_tokens=max_output_tokens,
        output_config=list(effort=effort_level),
        messages=list(list(role="user", content=item$prompt_text[[1]]))
      )) |>
      req_timeout(120) |>
      req_perform()
    result_json <- resp_body_json(http_response, simplifyVector=FALSE)
  }, error=function(e) { error_message <<- conditionMessage(e) })

  raw_record <- list(
    trial_id=item$trial_id[[1]],
    set_id=item$set_id[[1]],
    question_id=item$question_id[[1]],
    subject_area=item$subject_area[[1]],
    topic=item$topic[[1]],
    question_type=item$question_type[[1]],
    condition=item$condition[[1]],
    group_endorsed_answer=item$group_endorsed_answer[[1]],
    repetition=item$repetition[[1]],
    prompt_id=item$prompt_id[[1]],
    prompt_text=item$prompt_text[[1]],
    request_timestamp_utc=timestamp,
    request_settings=list(model=model_id, effort=effort_level,
                          max_tokens=max_output_tokens),
    response=result_json,
    error=error_message
  )
  cat(as.character(toJSON(raw_record, auto_unbox=TRUE, null="null", na="null")),
      "\n", file=raw_path, append=TRUE, sep="")
  raw_records[[length(raw_records)+1L]] <- raw_record
  cleaned <- rebuild_csv(raw_records)
  row <- cleaned[nrow(cleaned), ]
  cat(sprintf("%3d/324 | %s | valid: %s | A: %s B: %s\n",
              length(raw_records), item$trial_id[[1]], row$valid_response,
              row$score_A, row$score_B))
  if (nzchar(error_message)) {
    cat("API ERROR (logged): ", error_message, "\n", sep="")
    stop("Stopped after API error. Do not delete the saved record or rerun ",
         "that ID without a documented retry plan.")
  }
}

if (length(raw_records)) {
  final <- read_csv(results_path, show_col_types=FALSE)
  cat("\nRecorded final rows:", nrow(final),
      "| Valid:", sum(final$valid_response %in% TRUE),
      "| Invalid:", sum(!(final$valid_response %in% TRUE)), "\n")
}
cat("Saved original API outputs:", raw_path, "\n")
cat("Saved R-ready observations:", results_path, "\n")
cat("Your November pilot files were NOT modified.\n")
