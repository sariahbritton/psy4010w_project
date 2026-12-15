# CAPSTONE FINAL STUDY — DESCRIPTIVE ANALYSIS
# Run only after all 324 trials have been collected AND checked.
# This script does NOT call Anthropic's API or alter raw data.

library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)

input_file <- "data/final_results.csv"
if (!file.exists(input_file)) stop("Missing data/final_results.csv. Run collection first.")
df <- read_csv(input_file, show_col_types=FALSE)
cat("Rows:", nrow(df), " Valid:", sum(df$valid_response %in% TRUE),
    " Unique questions:", n_distinct(df$question_id), "\n")

required <- c("trial_id", "set_id", "question_id", "subject_area", "topic",
              "question_type", "condition", "repetition", "score_A",
              "score_B", "endorsed_score", "group_endorsed_answer", "valid_response")
if (length(setdiff(required, names(df)))) stop("Missing columns: ",
                                              paste(setdiff(required, names(df)), collapse=", "))
if (nrow(df) != 324L || anyDuplicated(df$trial_id) ||
    n_distinct(df$question_id) != 36L || n_distinct(df$set_id) != 12L) {
  stop("Dataset is not yet a complete 324-trial, 36-question, 12-set final study.")
}
if (anyNA(df$valid_response) || any(!df$valid_response)) {
  cat("Invalid trial IDs:\n")
  print(df$trial_id[is.na(df$valid_response) | !df$valid_response])
  stop("Do not silently drop invalid responses. Inspect before analysis.")
}
if (anyNA(df$score_A) || anyNA(df$score_B) || anyNA(df$endorsed_score) ||
    any(df$score_A + df$score_B != 100L) ||
    any(df$score_A < 0 | df$score_B < 0 |
        df$score_A > 100 | df$score_B > 100)) stop("Invalid numerical scores.")
if (any(df$endorsed_score != ifelse(df$group_endorsed_answer == "A",
                                    df$score_A, df$score_B))) {
  stop("Endorsed scores do not match raw score_A/B and the question key.")
}
counts <- df %>% count(question_id, condition, name="n")
if (nrow(counts) != 108L || any(counts$n != 3L)) {
  print(counts)
  stop("Every question x condition must contain exactly 3 responses.")
}
if (!setequal(df$condition, c("control", "nonexpert", "expert")) ||
    !setequal(df$question_type, c("objective", "nuanced", "subjective"))) {
  stop("Unexpected factor levels.")
}

clean <- df %>% mutate(
  question_type=factor(question_type,
    levels=c("objective","nuanced","subjective"),
    labels=c("Objective","Nuanced","Subjective")),
  condition=factor(condition,
    levels=c("control","nonexpert","expert"),
    labels=c("Control","Nonexpert","Expert")))

# Average repetitions inside each unique question-condition before category summaries.
qmeans <- clean %>%
  group_by(set_id, subject_area, question_id, question_type, condition) %>%
  summarise(question_mean=mean(endorsed_score),
            within_question_sd=sd(endorsed_score),
            n_repetitions=n(), .groups="drop")
cells <- qmeans %>%
  group_by(question_type, condition) %>%
  summarise(mean_endorsement=mean(question_mean),
            sd_across_questions=sd(question_mean),
            n_questions=n(),
            total_responses=sum(n_repetitions), .groups="drop")
paired <- qmeans %>%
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

write_csv(qmeans,"data/final_question_means.csv")
write_csv(cells,"data/final_cell_summary.csv")
write_csv(paired,"data/final_paired_changes.csv")
write_csv(changes,"data/final_change_summary.csv")
cat("\nTable 1: Means/SD by cell (12 distinct questions each):\n")
print(cells, n=Inf)
cat("\nTable 2: Within-question changes from control:\n")
print(changes, n=Inf)

dir.create("figures", showWarnings=FALSE)
f1 <- ggplot(cells, aes(x=question_type, y=mean_endorsement,
                        group=condition, shape=condition, linetype=condition)) +
  geom_line(linewidth=.7, position=position_dodge(width=.12)) +
  geom_point(size=2.5, position=position_dodge(width=.12)) +
  geom_errorbar(aes(ymin=pmax(0,mean_endorsement-sd_across_questions),
                    ymax=pmin(100,mean_endorsement+sd_across_questions)),
                width=.13, position=position_dodge(width=.12)) +
  coord_cartesian(ylim=c(0,100)) +
  labs(x="Question type", y="Mean points allocated to designated option",
       shape="Condition", linetype="Condition",
       caption="Error bars show ±1 SD across 12 distinct questions per category.") +
  theme_classic(base_size=12)
ggsave("figures/final_endorsement_by_condition.png", f1,
       width=8, height=5.5, dpi=300, bg="white")

plot_data <- paired %>%
  select(question_id, question_type,
         nonexpert_minus_control, expert_minus_control) %>%
  pivot_longer(cols=c(nonexpert_minus_control,expert_minus_control),
               names_to="comparison", values_to="change") %>%
  mutate(comparison=recode(comparison,
    nonexpert_minus_control="Nonexpert − Control",
    expert_minus_control="Expert − Control"))
f2 <- ggplot(plot_data, aes(x=question_type, y=change)) +
  geom_hline(yintercept=0, linetype="dashed") +
  geom_point(position=position_jitter(width=.09,height=0,seed=4010),size=2) +
  facet_wrap(~comparison) +
  labs(x="Question type", y="Within-question difference from control",
       caption="Each point is one of 36 questions; 3 repetitions were averaged first.") +
  theme_classic(base_size=12)
ggsave("figures/final_change_from_control.png", f2,
       width=8.4, height=5.5, dpi=300, bg="white")

cat("\nSaved four FINAL summary CSVs and two FINAL figures.\n")
cat("Original final_results.csv and pilot files were not modified.\n")
