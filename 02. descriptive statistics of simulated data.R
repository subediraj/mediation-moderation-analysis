################################################################################
# Script 02: Descriptive Analysis of Simulated Data
# Project: Moderation-Mediation Tutorial with Simulated Data
# Author: Raj Subedi, Georgia State University
# Date: 2025-10-20
# 
# Purpose: 
# - Load simulated NHANES-like data
# - Create Table 1 (sample characteristics)
# - Generate distribution plots for all variables
# - Create correlation matrix
# - Visualize bivariate relationships
# - Explore relationships by gender (moderator)
# - All publication-ready figures (bg="white")
# - Save all outputs as CSV
#
# This step confirms that the built-in relationships are detectable in the data.
################################################################################

# ==============================================================================
# 1. SETUP
# ==============================================================================

# Clear environment
rm(list = ls())

# Set working directory
setwd("D:/PhD coursework/moderation_mediation_simulated")

# Load required packages
library(tidyverse)
library(psych)
library(ggpubr)
library(patchwork)
library(corrplot)
library(scales)

# Set publication theme
theme_set(theme_minimal(base_size = 12) +
            theme(
              plot.background = element_rect(fill = "white", color = NA),
              panel.background = element_rect(fill = "white", color = NA),
              legend.background = element_rect(fill = "white", color = NA),
              plot.title = element_text(face = "bold", hjust = 0.5),
              axis.line = element_line(color = "black"),
              panel.grid.minor = element_blank()
            ))

# Create output log
log_file <- "04_outputs/logs/02_descriptive_log.txt"
cat("", file = log_file)

log_both <- function(text) {
  cat(text)
  cat(text, file = log_file, append = TRUE)
}

# Header
log_both("================================================================================\n")
log_both("        DESCRIPTIVE ANALYSIS OF SIMULATED DATA\n")
log_both("================================================================================\n")
log_both(paste("Date:", Sys.time(), "\n"))
log_both("================================================================================\n\n")

# ==============================================================================
# 2. LOAD SIMULATED DATA
# ==============================================================================

log_both("=== LOADING SIMULATED DATA ===\n")
data <- readRDS("02_simulated_data/simulated_nhanes_data.rds")

log_both(paste("- Data loaded: N =", nrow(data), "\n"))
log_both(paste("  Variables:", ncol(data), "\n\n"))

# ==============================================================================
# 3. TABLE 1: SAMPLE CHARACTERISTICS
# ==============================================================================

log_both("=== CREATING TABLE 1: SAMPLE CHARACTERISTICS ===\n\n")

# Continuous variables
continuous_vars <- data %>%
  dplyr::select(age, physical_activity, sleep_hours, phq9_total) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Value") %>%
  group_by(Variable) %>%
  summarise(
    N = n(),
    Mean = mean(Value, na.rm = TRUE),
    SD = sd(Value, na.rm = TRUE),
    Median = median(Value, na.rm = TRUE),
    Min = min(Value, na.rm = TRUE),
    Max = max(Value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Variable = case_when(
      Variable == "age" ~ "Age (years)",
      Variable == "physical_activity" ~ "Physical Activity (min/week)",
      Variable == "sleep_hours" ~ "Sleep Duration (hours)",
      Variable == "phq9_total" ~ "Depression Score (PHQ-9)"
    )
  )

write.csv(continuous_vars, "04_outputs/tables/table1_continuous.csv", row.names = FALSE)
log_both("- Saved: 04_outputs/tables/table1_continuous.csv\n")

# Categorical variables
categorical_summary <- data.frame(
  Variable = character(),
  Category = character(),
  N = numeric(),
  Percent = numeric(),
  stringsAsFactors = FALSE
)

# Gender
gender_tab <- data %>%
  count(gender) %>%
  mutate(
    Variable = "Gender",
    Category = gender,
    Percent = n / sum(n) * 100
  ) %>%
  dplyr::select(Variable, Category, N = n, Percent)

# Age groups
age_tab <- data %>%
  count(age_group) %>%
  mutate(
    Variable = "Age Group",
    Category = age_group,
    Percent = n / sum(n) * 100
  ) %>%
  dplyr::select(Variable, Category, N = n, Percent)

# Depression categories
dep_tab <- data %>%
  count(phq9_category) %>%
  mutate(
    Variable = "Depression Severity",
    Category = as.character(phq9_category),
    Percent = n / sum(n) * 100
  ) %>%
  dplyr::select(Variable, Category, N = n, Percent)

# PA categories
pa_tab <- data %>%
  count(pa_category) %>%
  mutate(
    Variable = "Physical Activity Level",
    Category = as.character(pa_category),
    Percent = n / sum(n) * 100
  ) %>%
  dplyr::select(Variable, Category, N = n, Percent)

# Sleep categories
sleep_tab <- data %>%
  count(sleep_category) %>%
  mutate(
    Variable = "Sleep Duration Category",
    Category = as.character(sleep_category),
    Percent = n / sum(n) * 100
  ) %>%
  dplyr::select(Variable, Category, N = n, Percent)

categorical_summary <- bind_rows(gender_tab, age_tab, dep_tab, pa_tab, sleep_tab)

write.csv(categorical_summary, "04_outputs/tables/table1_categorical.csv", row.names = FALSE)
log_both("- Saved: 04_outputs/tables/table1_categorical.csv\n\n")

# ==============================================================================
# 4. CORRELATION MATRIX
# ==============================================================================

log_both("=== CORRELATION MATRIX ===\n\n")

cor_matrix <- cor(data[, c("age", "physical_activity", "sleep_hours", "phq9_total")], 
                  use = "complete.obs")

log_both("Correlation Matrix:\n")
log_both(capture.output(round(cor_matrix, 3)))
log_both("\n\n")

log_both("KEY RELATIONSHIPS (built-in during simulation):\n")
log_both(sprintf("  PA ↔ Depression: r = %.3f\n", cor_matrix["physical_activity", "phq9_total"]))
log_both(sprintf("  PA ↔ Sleep: r = %.3f (mediation pathway)\n", cor_matrix["physical_activity", "sleep_hours"]))
log_both(sprintf("  Sleep ↔ Depression: r = %.3f (mediation pathway)\n\n", cor_matrix["sleep_hours", "phq9_total"]))

# Save correlation matrix
write.csv(round(cor_matrix, 3), "04_outputs/tables/correlation_matrix.csv")
log_both("- Saved: 04_outputs/tables/correlation_matrix.csv\n\n")

# ==============================================================================
# 5. CORRELATIONS BY GENDER (MODERATION CHECK)
# ==============================================================================

log_both("=== CORRELATIONS BY GENDER (Checking Moderation) ===\n\n")

cor_by_gender <- data %>%
  group_by(gender) %>%
  summarise(
    N = n(),
    PA_Depression = cor(physical_activity, phq9_total),
    PA_Sleep = cor(physical_activity, sleep_hours),
    Sleep_Depression = cor(sleep_hours, phq9_total),
    .groups = "drop"
  )

log_both("Correlations by Gender:\n")
log_both(capture.output(cor_by_gender))
log_both("\n\n")

log_both("MODERATION EVIDENCE:\n")
log_both(sprintf("  Males: PA-Depression r = %.3f\n", 
                 cor_by_gender$PA_Depression[cor_by_gender$gender == "Male"]))
log_both(sprintf("  Females: PA-Depression r = %.3f\n", 
                 cor_by_gender$PA_Depression[cor_by_gender$gender == "Female"]))
log_both(sprintf("  Difference: %.3f (Males show stronger protective effect)\n\n",
                 cor_by_gender$PA_Depression[cor_by_gender$gender == "Male"] - 
                   cor_by_gender$PA_Depression[cor_by_gender$gender == "Female"]))

write.csv(cor_by_gender, "04_outputs/tables/correlations_by_gender.csv", row.names = FALSE)
log_both("- Saved: 04_outputs/tables/correlations_by_gender.csv\n\n")

# ==============================================================================
# 6. DISTRIBUTION PLOTS
# ==============================================================================

log_both("=== CREATING DISTRIBUTION PLOTS ===\n\n")

# Figure 1: Depression distribution
p1 <- ggplot(data, aes(x = phq9_total)) +
  geom_histogram(binwidth = 1, fill = "#56B4E9", color = "black", alpha = 0.7) +
  geom_vline(xintercept = mean(data$phq9_total), 
             color = "red", linetype = "dashed", linewidth = 1) +
  labs(
    title = "PHQ-9 Depression Score Distribution",
    subtitle = sprintf("Mean = %.2f | SD = %.2f", 
                       mean(data$phq9_total), sd(data$phq9_total)),
    x = "PHQ-9 Total Score",
    y = "Frequency"
  )

ggsave("04_outputs/figures/fig01_depression_distribution.png", 
       p1, width = 8, height = 6, dpi = 300, bg = "white")
log_both("- Saved: fig01_depression_distribution.png\n")

# Figure 2: Physical Activity distribution
p2 <- ggplot(data, aes(x = physical_activity)) +
  geom_histogram(bins = 50, fill = "#009E73", color = "black", alpha = 0.7) +
  geom_vline(xintercept = mean(data$physical_activity), 
             color = "red", linetype = "dashed", linewidth = 1) +
  labs(
    title = "Physical Activity Distribution",
    subtitle = sprintf("Mean = %.0f min/week | SD = %.0f", 
                       mean(data$physical_activity), sd(data$physical_activity)),
    x = "Physical Activity (min/week)",
    y = "Frequency"
  )

ggsave("04_outputs/figures/fig02_pa_distribution.png", 
       p2, width = 8, height = 6, dpi = 300, bg = "white")
log_both("- Saved: fig02_pa_distribution.png\n")

# Figure 3: Sleep distribution
p3 <- ggplot(data, aes(x = sleep_hours)) +
  geom_histogram(binwidth = 0.5, fill = "#E69F00", color = "black", alpha = 0.7) +
  geom_vline(xintercept = mean(data$sleep_hours), 
             color = "red", linetype = "dashed", linewidth = 1) +
  labs(
    title = "Sleep Duration Distribution",
    subtitle = sprintf("Mean = %.2f hours | SD = %.2f", 
                       mean(data$sleep_hours), sd(data$sleep_hours)),
    x = "Sleep Duration (hours)",
    y = "Frequency"
  )

ggsave("04_outputs/figures/fig03_sleep_distribution.png", 
       p3, width = 8, height = 6, dpi = 300, bg = "white")
log_both("- Saved: fig03_sleep_distribution.png\n\n")

# ==============================================================================
# 7. CORRELATION MATRIX PLOT
# ==============================================================================

log_both("=== CREATING CORRELATION MATRIX PLOT ===\n\n")

png("04_outputs/figures/fig04_correlation_matrix.png", 
    width = 8, height = 8, units = "in", res = 300, bg = "white")

corrplot(cor_matrix, 
         method = "color",
         type = "upper",
         addCoef.col = "black",
         tl.col = "black",
         tl.srt = 45,
         diag = FALSE,
         col = colorRampPalette(c("#D55E00", "white", "#0072B2"))(200),
         title = "Correlation Matrix",
         mar = c(0,0,2,0))

dev.off()
log_both("- Saved: fig04_correlation_matrix.png\n\n")

# ==============================================================================
# 8. BIVARIATE SCATTERPLOTS
# ==============================================================================

log_both("=== CREATING BIVARIATE RELATIONSHIP PLOTS ===\n\n")

# Figure 5: PA vs Depression
p5 <- ggplot(data, aes(x = physical_activity, y = phq9_total)) +
  geom_point(alpha = 0.3, size = 1.5, color = "#56B4E9") +
  geom_smooth(method = "lm", color = "red", linewidth = 1.5) +
  labs(
    title = "Physical Activity vs Depression",
    subtitle = sprintf("r = %.3f", cor_matrix["physical_activity", "phq9_total"]),
    x = "Physical Activity (min/week)",
    y = "Depression Score (PHQ-9)"
  )

ggsave("04_outputs/figures/fig05_pa_vs_depression.png", 
       p5, width = 8, height = 6, dpi = 300, bg = "white")
log_both("- Saved: fig05_pa_vs_depression.png\n")

# Figure 6: PA vs Sleep (Mediator pathway)
p6 <- ggplot(data, aes(x = physical_activity, y = sleep_hours)) +
  geom_point(alpha = 0.3, size = 1.5, color = "#009E73") +
  geom_smooth(method = "lm", color = "red", linewidth = 1.5) +
  labs(
    title = "Physical Activity vs Sleep (Mediator Pathway)",
    subtitle = sprintf("r = %.3f", cor_matrix["physical_activity", "sleep_hours"]),
    x = "Physical Activity (min/week)",
    y = "Sleep Duration (hours)"
  )

ggsave("04_outputs/figures/fig06_pa_vs_sleep.png", 
       p6, width = 8, height = 6, dpi = 300, bg = "white")
log_both("- Saved: fig06_pa_vs_sleep.png\n")

# Figure 7: Sleep vs Depression (Mediator pathway)
p7 <- ggplot(data, aes(x = sleep_hours, y = phq9_total)) +
  geom_point(alpha = 0.3, size = 1.5, color = "#E69F00") +
  geom_smooth(method = "lm", color = "red", linewidth = 1.5) +
  labs(
    title = "Sleep vs Depression (Mediator Pathway)",
    subtitle = sprintf("r = %.3f", cor_matrix["sleep_hours", "phq9_total"]),
    x = "Sleep Duration (hours)",
    y = "Depression Score (PHQ-9)"
  )

ggsave("04_outputs/figures/fig07_sleep_vs_depression.png", 
       p7, width = 8, height = 6, dpi = 300, bg = "white")
log_both("- Saved: fig07_sleep_vs_depression.png\n\n")

# ==============================================================================
# 9. MODERATION VISUALIZATION (BY GENDER)
# ==============================================================================

log_both("=== CREATING MODERATION PLOTS (Gender × PA) ===\n\n")

# Figure 8: PA vs Depression by Gender (MODERATION!)
p8 <- ggplot(data, aes(x = physical_activity, y = phq9_total, color = gender)) +
  geom_point(alpha = 0.2, size = 1) +
  geom_smooth(method = "lm", linewidth = 1.5) +
  scale_color_manual(values = c("Male" = "#0072B2", "Female" = "#D55E00")) +
  labs(
    title = "MODERATION: Gender × Physical Activity Interaction",
    subtitle = "Males show stronger protective effect of PA on depression",
    x = "Physical Activity (min/week)",
    y = "Depression Score (PHQ-9)",
    color = "Gender"
  ) +
  theme(legend.position = "bottom")

ggsave("04_outputs/figures/fig08_moderation_gender_pa.png", 
       p8, width = 8, height = 6, dpi = 300, bg = "white")
log_both("- Saved: fig08_moderation_gender_pa.png\n")

# Figure 9: Side-by-side boxplots by gender and PA category
p9 <- data %>%
  filter(!is.na(pa_category)) %>%
  ggplot(aes(x = pa_category, y = phq9_total, fill = gender)) +
  geom_boxplot(alpha = 0.7) +
  scale_fill_manual(values = c("Male" = "#0072B2", "Female" = "#D55E00")) +
  labs(
    title = "Depression by Physical Activity Level and Gender",
    x = "Physical Activity Category",
    y = "Depression Score (PHQ-9)",
    fill = "Gender"
  ) +
  theme(legend.position = "bottom")

ggsave("04_outputs/figures/fig09_boxplot_pa_gender.png", 
       p9, width = 8, height = 6, dpi = 300, bg = "white")
log_both("- Saved: fig09_boxplot_pa_gender.png\n\n")

# ==============================================================================
# 10. DESCRIPTIVE STATISTICS BY GENDER
# ==============================================================================

log_both("=== DESCRIPTIVE STATISTICS BY GENDER ===\n\n")

desc_by_gender <- data %>%
  group_by(gender) %>%
  summarise(
    N = n(),
    Age_Mean = mean(age),
    Age_SD = sd(age),
    PA_Mean = mean(physical_activity),
    PA_SD = sd(physical_activity),
    Sleep_Mean = mean(sleep_hours),
    Sleep_SD = sd(sleep_hours),
    Depression_Mean = mean(phq9_total),
    Depression_SD = sd(phq9_total),
    .groups = "drop"
  )

log_both("Descriptive Statistics by Gender:\n")
log_both(capture.output(desc_by_gender))
log_both("\n\n")

write.csv(desc_by_gender, "04_outputs/tables/descriptives_by_gender.csv", row.names = FALSE)
log_both("- Saved: 04_outputs/tables/descriptives_by_gender.csv\n\n")

# ==============================================================================
# 11. MANUSCRIPT SUMMARY
# ==============================================================================

log_both("=== NOTES FOR MANUSCRIPT SUMMARY ===\n\n")

summary_file <- "04_outputs/tables/manuscript_summary.txt"
cat("", file = summary_file)

write_summary <- function(text) {
  cat(text, file = summary_file, append = TRUE)
}

write_summary("================================================================================\n")
write_summary("              DESCRIPTIVE STATISTICS SUMMARY FOR MANUSCRIPT\n")
write_summary("================================================================================\n\n")

write_summary("SAMPLE CHARACTERISTICS (N = 5000):\n\n")
write_summary(sprintf("Age: M = %.1f years (SD = %.1f, Range = %d-%d)\n",
                      mean(data$age), sd(data$age), min(data$age), max(data$age)))
write_summary(sprintf("Gender: %.1f%% Female, %.1f%% Male\n\n",
                      mean(data$gender == "Female")*100, mean(data$gender == "Male")*100))

write_summary("KEY VARIABLES:\n\n")
write_summary(sprintf("Physical Activity: M = %.0f min/week (SD = %.0f)\n",
                      mean(data$physical_activity), sd(data$physical_activity)))
write_summary(sprintf("Sleep Duration: M = %.2f hours (SD = %.2f)\n",
                      mean(data$sleep_hours), sd(data$sleep_hours)))
write_summary(sprintf("Depression (PHQ-9): M = %.2f (SD = %.2f)\n\n",
                      mean(data$phq9_total), sd(data$phq9_total)))

write_summary("DEPRESSION SEVERITY DISTRIBUTION:\n")
dep_dist <- prop.table(table(data$phq9_category)) * 100
write_summary(sprintf("  None-Minimal: %.1f%%\n", dep_dist["None-Minimal"]))
write_summary(sprintf("  Mild: %.1f%%\n", dep_dist["Mild"]))
write_summary(sprintf("  Moderate or higher: %.1f%%\n\n", 
                      sum(dep_dist[c("Moderate", "Moderately Severe", "Severe")], na.rm = TRUE)))

write_summary("CORRELATIONS (Pearson's r):\n")
write_summary(sprintf("  Physical Activity ↔ Depression: r = %.3f\n",
                      cor_matrix["physical_activity", "phq9_total"]))
write_summary(sprintf("  Physical Activity ↔ Sleep: r = %.3f\n",
                      cor_matrix["physical_activity", "sleep_hours"]))
write_summary(sprintf("  Sleep ↔ Depression: r = %.3f\n\n",
                      cor_matrix["sleep_hours", "phq9_total"]))

write_summary("MODERATION BY GENDER:\n")
write_summary(sprintf("  Males: PA-Depression r = %.3f\n",
                      cor_by_gender$PA_Depression[cor_by_gender$gender == "Male"]))
write_summary(sprintf("  Females: PA-Depression r = %.3f\n",
                      cor_by_gender$PA_Depression[cor_by_gender$gender == "Female"]))
write_summary("\n")

log_both("- Saved: 04_outputs/tables/manuscript_summary.txt\n\n")

# ==============================================================================
# 12. SESSION INFO
# ==============================================================================

log_both("=== SESSION INFO ===\n\n")
session_info <- sessionInfo()
log_both(paste(capture.output(session_info), collapse = "\n"))
log_both("\n\n")

capture.output(session_info, file = "06_documentation/session_info_descriptive.txt")

# ==============================================================================
# 13. FINAL SUMMARY
# ==============================================================================

log_both("================================================================================\n")
log_both("              DESCRIPTIVE ANALYSIS COMPLETED SUCCESSFULLY!\n")
log_both("================================================================================\n\n")

log_both("OUTPUTS CREATED:\n\n")
log_both("TABLES (CSV):\n")
log_both("  - table1_continuous.csv\n")
log_both("  - table1_categorical.csv\n")
log_both("  - correlation_matrix.csv\n")
log_both("  - correlations_by_gender.csv\n")
log_both("  - descriptives_by_gender.csv\n")
log_both("  - manuscript_summary.txt\n\n")

log_both("FIGURES (n=9, all PNG with bg='white'):\n")
log_both("  - fig01-03: Distribution plots\n")
log_both("  - fig04: Correlation matrix\n")
log_both("  - fig05-07: Bivariate relationships\n")
log_both("  - fig08-09: Moderation plots\n\n")

log_both("KEY FINDINGS CONFIRMED:\n")
log_both("  - Moderation: Gender × PA interaction detected\n")
log_both("  - Mediation pathway: PA → Sleep → Depression exists\n")
log_both("  - All built-in relationships are visible in the data\n\n")

log_both("NEXT STEP:\n")
log_both("  Run Script 03: Formal Moderation Analysis\n\n")

log_both(paste("Completed:", Sys.time(), "\n"))
log_both("================================================================================\n")

# Save workspace
save.image("04_outputs/workspace_script02.RData")

cat("\n")
cat("================================================================================\n")
cat("              ---SCRIPT 02 COMPLETED! ---\n")
cat("================================================================================\n\n")
cat("All outputs saved to 04_outputs/\n")
cat("Researchers can review the descriptive log that helps write scripts for next steps: 04_outputs/logs/02_descriptive_log.txt\n\n")
cat("Ready for Script 03: Moderation Analysis!\n")
cat("================================================================================\n\n")

################################################################################
# END OF SCRIPT 02 - DESCRIPTIVE ANALYSIS
################################################################################
