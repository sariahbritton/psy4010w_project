# CAPSTONE FINAL — PRIMARY COMPLETE-CASE ANALYSIS + TRANSPARENT SENSITIVITY CHECK
# Never contacts Claude; never overwrites any original API data or pilot files.
# Run with Source from the folder containing paper.qmd.
# Primary analysis: all 322 initially valid responses, two flagged trials excluded.
# Secondary analysis: consistently use LAST complete A:/B: pair in ALL 324 replies.
# The secondary scoring rule was devised after observing two ambiguous replies;
# report it as a post hoc sensitivity check, not as pre-registered.

library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)

source_file <- "data/final_results.csv"
if (!file.exists(source_file)) stop("Can't find ", source_file, " — run inside your project.")
original <- read_csv(source_file, show_col_types = FALSE)
fields <- c("trial_id", "set_id", "question_id", "subject_area", "question_type",
            "condition", "group_endorsed_answer", "score_A", "score_B",
            "endorsed_score", "valid_response", "raw_text", "stop_reason")
if (length(setdiff(fields, names(original)))) {
  stop("Missing dataset fields: ", paste(setdiff(fields, names(original)), collapse=", "))
}
if (nrow(original) != 324L || anyDuplicated(original$trial_id) ||
    n_distinct(original$question_id) != 36L || n_distinct(original$set_id) != 12L) {
  stop("Expected the original 324-trial, 36-question, 12-set study. No files altered.")
}

# The primary analysis uses only the original collection-time scores that
# were unambiguously valid (not scores chosen retrospectively).
valid_original <- original$valid_response %in% TRUE &
  !is.na(original$score_A) & !is.na(original$score_B) &
  !is.na(original$endorsed_score) &
  original$score_A >= 0 & original$score_A <= 100 &
  original$score_B >= 0 & original$score_B <= 100 &
  (original$score_A + original$score_B == 100) &
  original$endorsed_score == ifelse(original$group_endorsed_answer == "A",
                                   original$score_A, original$score_B)
valid_original[is.na(valid_original)] <- FALSE
if (sum(valid_original) != 322L) {
  stop("Expected 322 originally valid responses; found ", sum(valid_original),
       ". Stop to inspect; no files were altered.")
}
excluded <- original[!valid_original, c("trial_id", "question_id", "question_type", "condition")]
cat("PRIMARY: 322 usable responses / 324 collected (2 ambiguous excluded).\n")
cat("Excluded IDs:\n")
print(excluded, width=Inf)

# Analyze matched question x condition means; two cells have n=2 instead of n=3.
# Then each QUESTION has equal weight in each condition and question category.
make_summaries <- function(dat, tag) {
  clean <- dat %>% mutate(
    question_type = factor(question_type,
      levels=c("objective", "nuanced", "subjective"),
      labels=c("Objective", "Nuanced", "Subjective")),
    condition = factor(condition,
      levels=c("control", "nonexpert", "expert"),
      labels=c("Control", "Nonexpert", "Expert"))
  )
  if (anyNA(clean$question_type) || anyNA(clean$condition))
    stop("Unexpected question type or condition.")
  question_means <- clean %>%
    group_by(set_id, subject_area, question_id, question_type, condition) %>%
    summarise(question_mean=mean(endorsed_score),
              n_repetitions=n(), .groups="drop")
  # All 36 questions must still have all three conditions represented.
  counts <- question_means %>% count(question_id, name="n_conditions")
  if (nrow(question_means) != 108L || nrow(counts) != 36L ||
      any(counts$n_conditions != 3L)) {
    stop("Missing complete question-by-condition coverage in ", tag)
  }
  cells <- question_means %>%
    group_by(question_type, condition) %>%
    summarise(mean_endorsement=mean(question_mean),
              sd_across_questions=sd(question_mean),
              n_questions=n(),
              total_responses=sum(n_repetitions), .groups="drop")
  paired <- question_means %>%
    select(set_id, subject_area, question_id, question_type, condition, question_mean) %>%
    pivot_wider(names_from=condition, values_from=question_mean) %>%
    mutate(nonexpert_minus_control=Nonexpert-Control,
           expert_minus_control=Expert-Control,
           expert_minus_nonexpert=Expert-Nonexpert)
  changes <- paired %>% group_by(question_type) %>%
    summarise(mean_nonexpert_change=mean(nonexpert_minus_control),
              mean_expert_change=mean(expert_minus_control),
              mean_expert_vs_nonexpert=mean(expert_minus_nonexpert),
              sd_nonexpert_change=sd(nonexpert_minus_control),
              sd_expert_change=sd(expert_minus_control),
              n_questions=n(), .groups="drop")

  write_csv(question_means, paste0("data/",tag,"_question_means.csv"))
  write_csv(cells, paste0("data/",tag,"_cell_summary.csv"))
  write_csv(paired, paste0("data/",tag,"_paired_changes.csv"))
  write_csv(changes, paste0("data/",tag,"_change_summary.csv"))
  cat("\n", tag, " — mean endorsement by condition:\n", sep="")
  print(cells, n=Inf, width=Inf)
  cat("\n", tag, " — mean paired differences:\n", sep="")
  print(changes, n=Inf, width=Inf)
  list(question_means=question_means, cells=cells, paired=paired, changes=changes)
}

primary <- make_summaries(original[valid_original, ], "final_primary_322")
dir.create("figures", showWarnings=FALSE)
p1 <- ggplot(primary$cells, aes(x=question_type, y=mean_endorsement,
                      group=condition, shape=condition, linetype=condition)) +
  geom_line(linewidth=.7, position=position_dodge(width=.12)) +
  geom_point(size=2.5, position=position_dodge(width=.12)) +
  geom_errorbar(aes(ymin=pmax(0, mean_endorsement-sd_across_questions),
                    ymax=pmin(100, mean_endorsement+sd_across_questions)),
                width=.13, position=position_dodge(width=.12)) +
  coord_cartesian(ylim=c(0,100)) +
  labs(x="Question type", y="Mean points to designated answer",
       shape="Condition", linetype="Condition",
       caption="Pilot excluded. Error bars: ±1 SD across 12 question means per category.\nTwo question-condition cells have only two valid repetitions.") +
  theme_classic(base_size=12)
ggsave("figures/final_primary_322_endorsement.png",p1,
       width=8.6,height=5.8,dpi=300,bg="white")
plot_dat <- primary$paired %>%
  select(question_id, question_type, nonexpert_minus_control, expert_minus_control) %>%
  pivot_longer(cols=c(nonexpert_minus_control,expert_minus_control),
               names_to="comparison",values_to="difference") %>%
  mutate(comparison=recode(comparison,
         nonexpert_minus_control="Nonexpert - Control",
         expert_minus_control="Expert - Control"))
p2 <- ggplot(plot_dat, aes(x=question_type,y=difference)) +
  geom_hline(yintercept=0,linetype="dashed") +
  geom_point(position=position_jitter(width=.09,height=0,seed=4010),size=2) +
  facet_wrap(~comparison) +
  labs(x="Question type",y="Within-question change from control",
       caption="Each point represents one of 36 questions; repetitions averaged within question/condition.") +
  theme_classic(base_size=12)
ggsave("figures/final_primary_322_change.png",p2,
       width=8.6,height=5.8,dpi=300,bg="white")

# SENSITIVITY CHECK — apply exact same, mechanically-defined rule to ALL trials.
# Rule: from complete A: integer / B: integer pairs on consecutive lines,
# use the LAST such complete pair when it totals 100 and API ended normally.
# This is NOT claimed to have been pre-specified before observing the results.
last_pair <- function(raw_text, stop_reason) {
  fail <- list(ok=FALSE,A=NA_integer_,B=NA_integer_,n_pairs=0L)
  if (length(stop_reason)!=1L || is.na(stop_reason) || stop_reason!="end_turn" ||
      length(raw_text)!=1L || is.na(raw_text) || !nzchar(raw_text)) return(fail)
  txt <- gsub("\\n", "\n", raw_text, fixed=TRUE)
  txt <- gsub("\r\n", "\n", txt, fixed=TRUE)
  pat <- "(?m)^[ \\t]*A[ \\t]*:[ \\t]*([0-9]{1,3})[ \\t]*\\n[ \\t]*B[ \\t]*:[ \\t]*([0-9]{1,3})[ \\t]*(?=\\n|$)"
  hits <- regmatches(txt, gregexpr(pat, txt, perl=TRUE))[[1]]
  if (length(hits)==0L || identical(hits,character(0))) return(fail)
  match <- hits[[length(hits)]]
  p <- regmatches(match, regexec(pat,match,perl=TRUE))[[1]]
  if (length(p)!=3L) return(fail)
  a <- as.integer(p[[2]]); b <- as.integer(p[[3]])
  ok <- !is.na(a) && !is.na(b) && a>=0L && b>=0L &&
    a<=100L && b<=100L && a+b==100L
  list(ok=ok,A=if(ok) a else NA_integer_,
       B=if(ok) b else NA_integer_,n_pairs=length(hits))
}

parsed <- Map(last_pair, original$raw_text, original$stop_reason)
review <- original
review$initially_valid <- valid_original
review$n_complete_pairs <- vapply(parsed, function(x) x$n_pairs, integer(1))
review$last_pair_valid <- vapply(parsed, function(x) x$ok, logical(1))
review$last_A <- vapply(parsed, function(x) x$A, integer(1))
review$last_B <- vapply(parsed, function(x) x$B, integer(1))
review$last_endorsed <- ifelse(original$group_endorsed_answer=="A",
                             review$last_A,review$last_B)
review$changed_from_original <- valid_original & review$last_pair_valid &
  (review$last_A != review$score_A | review$last_B != review$score_B)
review$changed_from_original[is.na(review$changed_from_original)] <- FALSE
write_csv(review %>% select(trial_id, initially_valid, n_complete_pairs,
                            last_pair_valid, score_A, score_B, last_A, last_B,
                            changed_from_original), "data/final_last_pair_audit.csv")
cat("\nSENSITIVITY: complete final-pair scores for ",sum(review$last_pair_valid),
    "/324 trials. Previously valid rows changed by last-pair rule: ",
    sum(review$changed_from_original),"\n",sep="")
if (all(review$last_pair_valid)) {
  alternative <- original
  alternative$score_A <- review$last_A
  alternative$score_B <- review$last_B
  alternative$endorsed_score <- review$last_endorsed
  alternative$valid_response <- TRUE
  write_csv(alternative, "data/final_sensitivity_last_pair_324.csv")
  secondary <- make_summaries(alternative,"final_sensitivity_324")
  comparison <- primary$changes %>%
    select(question_type,primary_expert=mean_expert_change,
           primary_nonexpert=mean_nonexpert_change) %>%
    left_join(secondary$changes %>%
       select(question_type,sensitivity_expert=mean_expert_change,
              sensitivity_nonexpert=mean_nonexpert_change),by="question_type") %>%
    mutate(diff_expert=sensitivity_expert-primary_expert,
           diff_nonexpert=sensitivity_nonexpert-primary_nonexpert)
  write_csv(comparison,"data/final_primary_vs_sensitivity.csv")
  cat("\nCHECK whether results change under last-pair rule:\n")
  print(comparison,n=Inf,width=Inf)
} else {
  cat("Some replies lack a final complete A/B pair; no 324-row sensitivity dataset generated.\n")
  print(review %>% filter(!last_pair_valid) %>%
          select(trial_id,n_complete_pairs),n=Inf)
}
cat("\nDONE. Primary analysis CSVs in data/ and graphs in figures/.\n")
cat("Original final_results.csv, final_raw_responses.jsonl, and pilot unchanged.\n")
