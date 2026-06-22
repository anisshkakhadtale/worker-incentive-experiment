# =============================================================================
# Worker Incentive Field Experiment
# Nudging Output Online: A Bonus vs. Fixed-Wage Experiment
# =============================================================================
# This script reproduces the t-test and OLS regression analysis originally
# run in Excel for a natural field experiment on Prolific (n = 40) testing
# whether a piece-rate bonus contract increases worker output (quantity)
# and/or output quality relative to a flat-rate contract.
#
# Design:
#   Control ("Contract A"):   flat pay of $2.00
#   Treatment ("Contract B"): $1.50 base + $0.10 per correctly recalled word
#                              (max 10 words)
#
# Task: workers listened to a 10-word audio list under light time pressure,
# then had 2 minutes to write down everything they could remember.
#   Quantity = word count recalled
#   Quality  = subjective quality score of the recall
# =============================================================================

library(tidyverse)

# -----------------------------------------------------------------------------
# 1. Load and clean raw Qualtrics export
# -----------------------------------------------------------------------------
raw <- read_csv("data/raw_responses.csv", show_col_types = FALSE)

# Qualtrics exports columns with long question text as headers; we select by
# position and rename for clarity. Column 16 ("Control (0)") contains the
# treatment indicator but with inconsistent labels across export batches
# ("Control (0)", "0", "1") - all rows where the value is "1" are Treatment,
# everything else is Control.
data <- tibble(
  prolific_id   = raw[[1]],
  quantity      = as.numeric(raw[[3]]),
  quality       = as.numeric(raw[[4]]),
  age           = as.numeric(raw[[7]]),
  age_over_35   = as.numeric(raw[[8]]),
  female        = as.numeric(raw[[11]]),
  education     = raw[[12]],
  treatment_raw = raw[[16]]
) %>%
  mutate(
    treatment    = if_else(treatment_raw == "1", 1, 0),
    educ_ba_plus = if_else(education %in% c("Bachelors", "Master's", "Doctorate"), 1, 0)
  ) %>%
  select(-treatment_raw)

write_csv(data, "data/cleaned_data.csv")

# -----------------------------------------------------------------------------
# 2. Descriptive statistics
# -----------------------------------------------------------------------------
summary_stats <- data %>%
  group_by(treatment) %>%
  summarise(
    n            = n(),
    mean_quantity = mean(quantity),
    sd_quantity   = sd(quantity),
    mean_quality  = mean(quality),
    sd_quality    = sd(quality)
  )

print(summary_stats)

# -----------------------------------------------------------------------------
# 3. T-tests: Treatment vs. Control
# -----------------------------------------------------------------------------
ttest_quantity <- t.test(quantity ~ treatment, data = data)
ttest_quality  <- t.test(quality  ~ treatment, data = data)

print(ttest_quantity)
print(ttest_quality)

# -----------------------------------------------------------------------------
# 4. OLS regressions: with and without demographic controls
# -----------------------------------------------------------------------------
# Quantity
model_quantity_simple <- lm(quantity ~ treatment, data = data)
model_quantity_full   <- lm(quantity ~ treatment + age_over_35 + female + educ_ba_plus,
                             data = data)

# Quality
model_quality_simple <- lm(quality ~ treatment, data = data)
model_quality_full   <- lm(quality ~ treatment + age_over_35 + female + educ_ba_plus,
                            data = data)

summary(model_quantity_simple)
summary(model_quantity_full)
summary(model_quality_simple)
summary(model_quality_full)

# -----------------------------------------------------------------------------
# 5. Save regression output to file
# -----------------------------------------------------------------------------
sink("output/regression_results.txt")
cat("=== QUANTITY: Treatment only ===\n")
print(summary(model_quantity_simple))
cat("\n=== QUANTITY: With controls (age, gender, education) ===\n")
print(summary(model_quantity_full))
cat("\n=== QUALITY: Treatment only ===\n")
print(summary(model_quality_simple))
cat("\n=== QUALITY: With controls (age, gender, education) ===\n")
print(summary(model_quality_full))
cat("\n=== T-TESTS ===\n")
print(ttest_quantity)
print(ttest_quality)
sink()

# -----------------------------------------------------------------------------
# 6. Visualizations
# -----------------------------------------------------------------------------
plot_quantity <- data %>%
  group_by(treatment) %>%
  summarise(mean = mean(quantity), se = sd(quantity) / sqrt(n())) %>%
  mutate(group = if_else(treatment == 1, "Treatment (Bonus)", "Control (Flat)")) %>%
  ggplot(aes(x = group, y = mean, fill = group)) +
  geom_col(width = 0.6) +
  geom_errorbar(aes(ymin = mean - 1.96 * se, ymax = mean + 1.96 * se), width = 0.2) +
  labs(title = "Output Quantity (Mean Words) — 95% CI",
       x = NULL, y = "Mean words recalled") +
  theme_minimal() +
  theme(legend.position = "none")

plot_quality <- data %>%
  group_by(treatment) %>%
  summarise(mean = mean(quality), se = sd(quality) / sqrt(n())) %>%
  mutate(group = if_else(treatment == 1, "Treatment (Bonus)", "Control (Flat)")) %>%
  ggplot(aes(x = group, y = mean, fill = group)) +
  geom_col(width = 0.6) +
  geom_errorbar(aes(ymin = mean - 1.96 * se, ymax = mean + 1.96 * se), width = 0.2) +
  labs(title = "Output Quality (Mean Score) — 95% CI",
       x = NULL, y = "Mean quality score") +
  theme_minimal() +
  theme(legend.position = "none")

ggsave("output/quantity_by_treatment.png", plot_quantity, width = 6, height = 4.5, dpi = 150)
ggsave("output/quality_by_treatment.png",  plot_quality,  width = 6, height = 4.5, dpi = 150)

# -----------------------------------------------------------------------------
# 7. Key findings (printed to console)
# -----------------------------------------------------------------------------
cat("\n--- KEY FINDINGS ---\n")
cat(sprintf("Quantity: Treatment workers recalled %.2f more words on average (p = %.3f)\n",
            coef(model_quantity_simple)["treatment"],
            summary(model_quantity_simple)$coefficients["treatment", "Pr(>|t|)"]))
cat(sprintf("Quality:  Treatment effect was %.2f points but not significant (p = %.3f)\n",
            coef(model_quality_simple)["treatment"],
            summary(model_quality_simple)$coefficients["treatment", "Pr(>|t|)"]))
