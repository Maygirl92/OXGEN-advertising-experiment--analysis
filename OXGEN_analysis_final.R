# ============================================================
# OXGEN Headphones Advertising Experiment
# Informational (Poster A) vs Transformational (Poster B)
# Author: [Your Name]
# Date: May 2026
# ============================================================


# ============================================================
# STEP 1: Install and load packages
# ============================================================

# Run install lines once only, then comment them out
# install.packages("tidyverse")
# install.packages("ggplot2")
# install.packages("psych")
# install.packages("effsize")
# install.packages("rstatix")
# install.packages("coin")
# install.packages("car")

library(tidyverse)
library(ggplot2)
library(psych)
library(effsize)
library(rstatix)
library(coin)
library(car)


# ============================================================
# STEP 2: Import data
# ============================================================

# Set your working directory to wherever your CSV files are
# setwd("C:/Users/YourName/Desktop/ProjectFolder")

# Import Poster A (Informational condition)
Q_A <- read.csv(
  "Data_A_135.csv",
  fileEncoding = "UTF-8-BOM",
  stringsAsFactors = FALSE
)

# Import Poster B (Transformational condition)
Q_B <- read.csv(
  "Data_B_135.csv",
  fileEncoding = "UTF-8-BOM",
  stringsAsFactors = FALSE
)

# Add group labels
Q_A <- Q_A %>%
  mutate(
    Group   = "A",
    Ad_Type = "Informational"
  )

Q_B <- Q_B %>%
  mutate(
    Group   = "B",
    Ad_Type = "Transformational"
  )

# Combine into one dataset
data_all <- bind_rows(Q_A, Q_B)

# Rename columns
data_all <- data_all %>%
  rename(
    ID     = number,
    Gender = Q21,
    Age    = Q22
  ) %>%
  mutate(
    Group   = factor(Group,   levels = c("A", "B")),
    Ad_Type = factor(Ad_Type, levels = c("Informational", "Transformational")),
    Gender  = factor(Gender),
    Age     = factor(Age)
  )

# Define item groups
question_items               <- paste0("Q", 1:20)
purchase_items               <- paste0("Q", 1:5)
ad_attitude_items            <- paste0("Q", 6:9)
informational_check_items    <- c("Q17", "Q18")
transformational_check_items <- c("Q19", "Q20")

# Convert Q1-Q20 to numeric
data_all <- data_all %>%
  mutate(across(all_of(question_items), as.numeric))

# Check for missing columns
missing_cols <- setdiff(question_items, names(data_all))
if (length(missing_cols) > 0) {
  stop(paste("Missing columns:", paste(missing_cols, collapse = ", ")))
}

# Quick check
cat("=== Data Import Check ===\n")
cat("Total rows:", nrow(data_all), "(should be 270)\n")
cat("\nGroup sizes:\n")
print(table(data_all$Ad_Type))


# ============================================================
# STEP 3: Data quality checks
# ============================================================

# Check for missing values
missing_summary <- data_all %>%
  summarise(across(everything(), ~ sum(is.na(.))))
cat("\nMissing values:\n")
print(missing_summary)

# Check score ranges (should all be 1-5)
range_check <- data_all %>%
  summarise(across(
    all_of(question_items),
    list(
      min = ~ min(., na.rm = TRUE),
      max = ~ max(., na.rm = TRUE)
    )
  ))
cat("\nScore ranges:\n")
print(range_check)

# Check for duplicate rows
duplicate_rows <- data_all %>%
  group_by(Group, ID) %>%
  filter(n() > 1) %>%
  ungroup()
cat("\nDuplicate rows:", nrow(duplicate_rows), "\n")


# ============================================================
# STEP 4: Sample descriptive statistics
# (Report these in the Methodology section)
# ============================================================

cat("\n\n=== SAMPLE DEMOGRAPHICS ===\n")

gender_table <- data_all %>%
  count(Group, Gender) %>%
  group_by(Group) %>%
  mutate(Percent = round(n / sum(n) * 100, 2)) %>%
  ungroup()
cat("\nGender by group:\n")
print(gender_table)

age_table <- data_all %>%
  count(Group, Age) %>%
  group_by(Group) %>%
  mutate(Percent = round(n / sum(n) * 100, 2)) %>%
  ungroup()
cat("\nAge by group:\n")
print(age_table)


# ============================================================
# STEP 5: Compute composite scores
# All constructs use MEDIAN (ordinal data — Week 7 lecture)
# ============================================================

data_all <- data_all %>%
  rowwise() %>%
  mutate(
    # Purchase Intention — median of Q1-Q5
    # Used for both H1 and H2
    PI_score = median(c_across(all_of(purchase_items)),
                      na.rm = TRUE),

    # Ad Attitude — median of Q6-Q9
    # Used for H3
    AA_score = median(c_across(all_of(ad_attitude_items)),
                      na.rm = TRUE),

    # Manipulation Check scores — reported descriptively
    MC_info  = median(c_across(all_of(informational_check_items)),
                      na.rm = TRUE),
    MC_trans = median(c_across(all_of(transformational_check_items)),
                      na.rm = TRUE)
  ) %>%
  ungroup()


# ============================================================
# STEP 6: Reliability analysis
# Cronbach's alpha for Ad Attitude scale (Q6-Q9)
# ============================================================

cat("\n\n=== RELIABILITY: Ad Attitude Scale (Q6-Q9) ===\n")
alpha_aa <- psych::alpha(data_all %>% select(all_of(ad_attitude_items)))
print(alpha_aa)


# ============================================================
# STEP 7: Manipulation Check (descriptive only)
# ============================================================

cat("\n\n=== MANIPULATION CHECK ===\n")

mc_summary <- data_all %>%
  group_by(Ad_Type) %>%
  summarise(
    N                    = n(),
    Mdn_Info_Check       = median(MC_info,  na.rm = TRUE),
    IQR_Info_Check       = IQR(MC_info,     na.rm = TRUE),
    Mdn_Trans_Check      = median(MC_trans, na.rm = TRUE),
    IQR_Trans_Check      = IQR(MC_trans,    na.rm = TRUE),
    .groups = "drop"
  )
print(mc_summary)


# ============================================================
# STEP 8: H1 — Significant difference in purchase intention?
# Two-sided Wilcoxon test
# Both H1 and H2 use the same variable (PI_score)
# and the same grouping variable (Ad_Type)
# ============================================================

cat("\n\n=== H1: Purchase Intention Difference (two-sided) ===\n")

h1_summary <- data_all %>%
  group_by(Ad_Type) %>%
  summarise(
    N      = n(),
    Median = median(PI_score, na.rm = TRUE),
    Q1     = quantile(PI_score, 0.25, na.rm = TRUE),
    Q3     = quantile(PI_score, 0.75, na.rm = TRUE),
    IQR    = IQR(PI_score,     na.rm = TRUE),
    .groups = "drop"
  )
print(h1_summary)

h1_wilcox <- wilcox.test(
  PI_score ~ Ad_Type,
  data        = data_all,
  alternative = "two.sided",
  exact       = FALSE,
  correct     = TRUE
)
print(h1_wilcox)

h1_effsize <- data_all %>%
  wilcox_effsize(PI_score ~ Ad_Type, alternative = "two.sided")
print(h1_effsize)

h1_cliff <- effsize::cliff.delta(PI_score ~ Ad_Type, data = data_all)
print(h1_cliff)

h1_normality <- data_all %>%
  group_by(Ad_Type) %>%
  shapiro_test(PI_score)
print(h1_normality)

h1_levene <- car::leveneTest(PI_score ~ Ad_Type, data = data_all)
print(h1_levene)

ggplot(data_all, aes(x = Ad_Type, y = PI_score)) +
  geom_boxplot(width = 0.5) +
  geom_jitter(width = 0.15, alpha = 0.4) +
  stat_summary(fun = median, geom = "point", size = 3) +
  labs(
    title = "H1: Purchase Intention by Advertising Type",
    x     = "Advertising Type",
    y     = "Purchase Intention Score"
  ) +
  theme_minimal()


# ============================================================
# STEP 9: H2 — Transformational > Informational on purchase intention?
# One-sided Wilcoxon test (Informational < Transformational)
# Same variable and grouping as H1, different direction
# ============================================================

cat("\n\n=== H2: Transformational > Informational (purchase intention) ===\n")

# Same summary as H1
print(h1_summary)

h2_wilcox <- wilcox.test(
  PI_score ~ Ad_Type,
  data        = data_all,
  alternative = "less",      # Informational < Transformational
  exact       = FALSE,
  correct     = TRUE
)
print(h2_wilcox)

h2_effsize <- data_all %>%
  wilcox_effsize(PI_score ~ Ad_Type, alternative = "less")
print(h2_effsize)

h2_cliff <- effsize::cliff.delta(PI_score ~ Ad_Type, data = data_all)
print(h2_cliff)

ggplot(data_all, aes(x = Ad_Type, y = PI_score)) +
  geom_boxplot(width = 0.5) +
  geom_jitter(width = 0.15, alpha = 0.4) +
  stat_summary(fun = median, geom = "point", size = 3) +
  labs(
    title = "H2: Purchase Intention by Advertising Type",
    x     = "Advertising Type",
    y     = "Purchase Intention Score"
  ) +
  theme_minimal()


# ============================================================
# STEP 10: H3 — Transformational generates more positive ad attitude?
# One-sided Wilcoxon test (Informational < Transformational)
# ============================================================

cat("\n\n=== H3: Ad Attitude (one-sided) ===\n")

h3_summary <- data_all %>%
  group_by(Ad_Type) %>%
  summarise(
    N      = n(),
    Median = median(AA_score, na.rm = TRUE),
    Q1     = quantile(AA_score, 0.25, na.rm = TRUE),
    Q3     = quantile(AA_score, 0.75, na.rm = TRUE),
    IQR    = IQR(AA_score,     na.rm = TRUE),
    Mean_Rank = mean(rank(AA_score), na.rm = TRUE),
    .groups = "drop"
  )
print(h3_summary)

h3_wilcox <- wilcox.test(
  AA_score ~ Ad_Type,
  data        = data_all,
  alternative = "less",      # Informational < Transformational
  exact       = FALSE,
  correct     = TRUE
)
print(h3_wilcox)

h3_effsize <- data_all %>%
  wilcox_effsize(AA_score ~ Ad_Type, alternative = "less")
print(h3_effsize)

h3_cliff <- effsize::cliff.delta(AA_score ~ Ad_Type, data = data_all)
print(h3_cliff)

h3_coin <- coin::wilcox_test(
  AA_score ~ Ad_Type,
  data         = data_all,
  alternative  = "less",
  distribution = "asymptotic"
)
print(h3_coin)

ggplot(data_all, aes(x = Ad_Type, y = AA_score)) +
  geom_boxplot(width = 0.5) +
  geom_jitter(width = 0.15, alpha = 0.4) +
  stat_summary(fun = median, geom = "point", size = 3) +
  labs(
    title = "H3: Ad Attitude by Advertising Type",
    x     = "Advertising Type",
    y     = "Ad Attitude Score"
  ) +
  theme_minimal()


# ============================================================
# STEP 11: Hypothesis summary table
# ============================================================

hypothesis_summary <- tibble(
  Hypothesis         = c("H1", "H2", "H3"),
  Dependent_Variable = c(
    "PI_score: median of Q1-Q5",
    "PI_score: median of Q1-Q5",
    "AA_score: median of Q6-Q9"
  ),
  Grouping_Variable  = c(
    "Ad_Type: Informational vs Transformational",
    "Ad_Type: Informational vs Transformational",
    "Ad_Type: Informational vs Transformational"
  ),
  Test               = c(
    "Wilcoxon rank-sum, two-sided",
    "Wilcoxon rank-sum, one-sided (Inf < Trans)",
    "Wilcoxon rank-sum, one-sided (Inf < Trans)"
  ),
  P_Value            = c(
    h1_wilcox$p.value,
    h2_wilcox$p.value,
    h3_wilcox$p.value
  )
) %>%
  mutate(
    P_Value  = round(P_Value, 4),
    Decision = if_else(P_Value < .05, "Supported", "Not supported")
  )

cat("\n\n=== HYPOTHESIS SUMMARY ===\n")
print(hypothesis_summary)


# ============================================================
# STEP 12: Package citations (copy these into your References)
# ============================================================

cat("\n\n=== PACKAGE CITATIONS ===\n")
citation()
citation("tidyverse")
citation("ggplot2")
citation("psych")
citation("effsize")
citation("rstatix")
citation("coin")
citation("car")

# ============================================================
# END OF SCRIPT
# ============================================================
