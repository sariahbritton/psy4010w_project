# PSYCH 4010W CAPSTONE — 3 x 3 REPEATED-MEASURES ANOVA
# Purpose: test question type x expertise condition on expressed endorsement.
# Uses the primary 322-response analysis, aggregated to 108 question-condition means.
# No Claude API calls. Does not overwrite any original experimental responses.
# Run from your existing RStudio project (same folder as paper.qmd).
# First-time package installation, in Console:
# install.packages(c("readr", "dplyr", "tidyr", "afex", "emmeans"))

library(readr)
library(dplyr)
library(tidyr)
library(afex)
library(emmeans)

input_file <- "data/final_primary_322_question_means.csv"
if (!file.exists(input_file)) {
  stop("File not found: ", input_file,
       ". Run 08_analyze_final_missing_and_sensitivity.R first.")
}

question_means <- read_csv(input_file, show_col_types = FALSE)
needed <- c("set_id", "question_id", "question_type", "condition",
            "question_mean", "n_repetitions")
if (length(setdiff(needed, names(question_means))) > 0L) {
  stop("Missing columns: ",
       paste(setdiff(needed, names(question_means)), collapse = ", "))
}

# The 12 sets are matched blocks. Each set has three question types,
# and each question is exposed to all three conditions.
dat <- question_means %>%
  mutate(
    set_id = factor(set_id),
    question_type = factor(question_type,
      levels = c("Objective", "Nuanced", "Subjective")),
    condition = factor(condition,
      levels = c("Control", "Nonexpert", "Expert"))
  )

# Safety checks: exactly one question-condition mean per set/type/condition.
cell_counts <- dat %>% count(set_id, question_type, condition, .drop = FALSE)
if (nrow(dat) != 108L || n_distinct(dat$set_id) != 12L ||
    n_distinct(dat$question_id) != 36L ||
    any(cell_counts$n != 1L) ||
    anyNA(dat$question_type) || anyNA(dat$condition) ||
    anyNA(dat$question_mean) ||
    any(dat$n_repetitions < 2L | dat$n_repetitions > 3L) ||
    sum(dat$n_repetitions) != 322L) {
  stop("Unexpected data structure; inspect before fitting the ANOVA.")
}
cat("Validated: 12 matched sets x 3 question types x 3 conditions = 108 means.\n")
cat("Responses represented:", sum(dat$n_repetitions), "\n")

# Main model: both factors repeated within each topic set.
fit <- afex::aov_ez(
  id = "set_id",
  dv = "question_mean",
  data = dat,
  within = c("question_type", "condition"),
  type = 3,
  anova_table = list(correction = "GG", es = "pes")
)

cat("\n=== 3 x 3 REPEATED-MEASURES ANOVA ===\n")
anova_table <- afex::nice(fit, correction = "GG", es = "pes")
print(anova_table)
write_csv(as.data.frame(anova_table), "data/final_anova_table.csv")

# Follow-up comparisons WITHIN each question type.
# Contrasts are signed so positive values mean greater endorsement
# for the first named condition. Holm adjustment is applied within
# each question type's three comparisons.
cell_means <- emmeans::emmeans(fit, ~ condition | question_type)
planned <- emmeans::contrast(
  cell_means,
  method = list(
    "Expert - Nonexpert" = c(0, -1, 1),
    "Expert - Control" = c(-1, 0, 1),
    "Nonexpert - Control" = c(-1, 1, 0)
  ),
  adjust = "holm"
)
cat("\n=== FOLLOW-UP COMPARISONS BY QUESTION TYPE (HOLM-ADJUSTED) ===\n")
planned_table <- as.data.frame(summary(planned))
print(planned_table, row.names = FALSE)
write_csv(planned_table, "data/final_anova_followups.csv")

# Save the fitted model for optional later diagnostics / reporting.
saveRDS(fit, "data/final_anova_model.rds")
cat("\nSaved: data/final_anova_table.csv, data/final_anova_followups.csv,\n")
cat("       data/final_anova_model.rds\n")
cat("No Claude requests made. Original results unchanged.\n")
