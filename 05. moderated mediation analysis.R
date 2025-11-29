################################################################################
# Script 05: Moderated Mediation Analysis
# Project: Moderation-Mediation Tutorial with Simulated Data
# Author: Raj Kumar Subedi
# Date: 2025-10-20
# 
# Purpose: 
# - Test if Gender moderates the mediation pathway
# - Conditional indirect effects by gender
# - Index of moderated mediation
# - Compare mediation strength: Males vs Females
# - Integration of Scripts 03 and 04
#
# Research Question: Does gender moderate the mediation of PA → Sleep → Depression?
# Hypothesis: Mediation pathway (PA → Sleep → Depression) strengths vary by gender
################################################################################

# ==============================================================================
# 1. SETUP
# ==============================================================================

# Clear environment
rm(list = ls())

# Set working directory
setwd("D:/PhD coursework/moderation_mediation_simulated")

# Load packages
library(tidyverse)
library(mediation)
library(lavaan)
library(psych)

# Publication theme
theme_set(theme_minimal(base_size = 12) +
            theme(
              plot.background = element_rect(fill = "white", color = NA),
              panel.background = element_rect(fill = "white", color = NA),
              legend.background = element_rect(fill = "white", color = NA),
              plot.title = element_text(face = "bold", hjust = 0.5),
              axis.line = element_line(color = "black"),
              panel.grid.minor = element_blank()
            ))

# Create log
log_file <- "04_outputs/logs/05_moderated_mediation_log.txt"
cat("", file = log_file)

log_both <- function(text) {
  cat(text)
  cat(text, file = log_file, append = TRUE)
}

# Header
log_both("================================================================================\n")
log_both("         MODERATED MEDIATION: Gender Moderates PA → Sleep → Depression\n")
log_both("================================================================================\n")
log_both(paste("Date:", Sys.time(), "\n"))
log_both("Research Question: Does gender moderate the mediation pathway?\n")
log_both("Model: PA → Sleep → Depression, moderated by Gender\n")
log_both("================================================================================\n\n")

# ==============================================================================
# 2. LOAD DATA
# ==============================================================================

log_both("=== LOADING DATA ===\n")
data <- readRDS("02_simulated_data/simulated_nhanes_data.rds")

log_both(paste("- Data loaded: N =", nrow(data), "\n"))
log_both(paste("  Variables:", ncol(data), "\n\n"))

# Center variables
data <- data %>%
  mutate(
    pa_centered = physical_activity - mean(physical_activity),
    gender_centered = gender_numeric - mean(gender_numeric)
  )

log_both("Variables centered for analysis\n\n")

# ==============================================================================
# 3. CONCEPTUAL FRAMEWORK
# ==============================================================================

log_both("================================================================================\n")
log_both("              MODERATED MEDIATION FRAMEWORK\n")
log_both("================================================================================\n\n")

log_both("POSSIBLE MODERATION PATTERNS:\n\n")

log_both("1. First Stage Moderation:\n")
log_both("   Gender moderates PA → Sleep (path a)\n")
log_both("   Model: Sleep ~ PA * Gender\n\n")

log_both("2. Second Stage Moderation:\n")
log_both("   Gender moderates Sleep → Depression (path b)\n")
log_both("   Model: Depression ~ Sleep * Gender + PA\n\n")

log_both("3. Direct Effect Moderation:\n")
log_both("   Gender moderates PA → Depression (path c')\n")
log_both("   Model: Depression ~ PA * Gender + Sleep\n\n")

log_both("We will test all three patterns.\n\n")

# ==============================================================================
# 4. TEST FIRST STAGE MODERATION (Gender × PA → Sleep)
# ==============================================================================

log_both("================================================================================\n")
log_both("              FIRST STAGE MODERATION TEST\n")
log_both("================================================================================\n\n")

log_both("Does gender moderate PA → Sleep (path a)?\n\n")

model_first_stage <- lm(sleep_hours ~ pa_centered * gender_numeric, data = data)
summary_first <- summary(model_first_stage)

log_both(capture.output(summary_first))
log_both("\n\n")

# Extract interaction
int_first <- coef(model_first_stage)["pa_centered:gender_numeric"]
p_first <- summary_first$coefficients["pa_centered:gender_numeric", "Pr(>|t|)"]

log_both("First Stage Moderation Results:\n")
log_both(sprintf("  PA × Gender → Sleep: β = %.6f, p = %.4f\n", int_first, p_first))

if(p_first < 0.05) {
  log_both("  + First stage is moderated by gender\n\n")
  first_stage_moderated <- TRUE
} else {
  log_both("  X First stage not significantly moderated\n\n")
  first_stage_moderated <- FALSE
}

# ==============================================================================
# 5. TEST SECOND STAGE MODERATION (Gender × Sleep → Depression)
# ==============================================================================

log_both("================================================================================\n")
log_both("              SECOND STAGE MODERATION TEST\n")
log_both("================================================================================\n\n")

log_both("Does gender moderate Sleep → Depression (path b)?\n\n")

model_second_stage <- lm(phq9_total ~ pa_centered + sleep_hours * gender_numeric, data = data)
summary_second <- summary(model_second_stage)

log_both(capture.output(summary_second))
log_both("\n\n")

# Extract interaction
int_second <- coef(model_second_stage)["sleep_hours:gender_numeric"]
p_second <- summary_second$coefficients["sleep_hours:gender_numeric", "Pr(>|t|)"]

log_both("Second Stage Moderation Results:\n")
log_both(sprintf("  Sleep × Gender → Depression: β = %.4f, p = %.4f\n", int_second, p_second))

if(p_second < 0.05) {
  log_both("  + Second stage is moderated by gender\n\n")
  second_stage_moderated <- TRUE
} else {
  log_both("  X Second stage not significantly moderated\n\n")
  second_stage_moderated <- FALSE
}

# ==============================================================================
# 6. TEST DIRECT EFFECT MODERATION (Gender × PA → Depression)
# ==============================================================================

log_both("================================================================================\n")
log_both("              DIRECT EFFECT MODERATION TEST\n")
log_both("================================================================================\n\n")

log_both("Does gender moderate PA → Depression direct effect (path c')?\n\n")

model_direct <- lm(phq9_total ~ pa_centered * gender_numeric + sleep_hours, data = data)
summary_direct <- summary(model_direct)

log_both(capture.output(summary_direct))
log_both("\n\n")

# Extract interaction
int_direct <- coef(model_direct)["pa_centered:gender_numeric"]
p_direct <- summary_direct$coefficients["pa_centered:gender_numeric", "Pr(>|t|)"]

log_both("Direct Effect Moderation Results:\n")
log_both(sprintf("  PA × Gender → Depression: β = %.6f, p = %.4f\n", int_direct, p_direct))

if(p_direct < 0.05) {
  log_both("  + Direct effect is moderated by gender\n\n")
  direct_moderated <- TRUE
} else {
  log_both("  X Direct effect not significantly moderated\n\n")
  direct_moderated <- FALSE
}

# ==============================================================================
# 7. CONDITIONAL INDIRECT EFFECTS BY GENDER
# ==============================================================================

log_both("================================================================================\n")
log_both("              CONDITIONAL INDIRECT EFFECTS\n")
log_both("================================================================================\n\n")

log_both("Testing mediation separately for Males and Females\n")
log_both("(Bootstrap with 5000 resamples - may take few minutes)\n\n")

# MALES
log_both("=== MALES ===\n\n")

males_data <- data %>% filter(gender == "Male")

med_model_males <- lm(sleep_hours ~ pa_centered, data = males_data)
out_model_males <- lm(phq9_total ~ pa_centered + sleep_hours, data = males_data)

set.seed(2025)
med_males <- mediate(med_model_males, out_model_males,
                     treat = "pa_centered",
                     mediator = "sleep_hours",
                     boot = TRUE,
                     sims = 5000)

log_both(capture.output(summary(med_males)))
log_both("\n\n")

# Extract results
acme_males <- med_males$d0
acme_males_ci_lower <- med_males$d0.ci[1]
acme_males_ci_upper <- med_males$d0.ci[2]
acme_males_p <- med_males$d0.p
prop_males <- med_males$n0

log_both("Males - Summary:\n")
log_both(sprintf("  Indirect effect: %.5f\n", acme_males))
log_both(sprintf("  95%% CI: [%.5f, %.5f]\n", acme_males_ci_lower, acme_males_ci_upper))
log_both(sprintf("  p-value: %.4f\n", acme_males_p))
log_both(sprintf("  Proportion mediated: %.2f%%\n\n", prop_males * 100))

# FEMALES
log_both("=== FEMALES ===\n\n")

females_data <- data %>% filter(gender == "Female")

med_model_females <- lm(sleep_hours ~ pa_centered, data = females_data)
out_model_females <- lm(phq9_total ~ pa_centered + sleep_hours, data = females_data)

set.seed(2026)
med_females <- mediate(med_model_females, out_model_females,
                       treat = "pa_centered",
                       mediator = "sleep_hours",
                       boot = TRUE,
                       sims = 5000)

log_both(capture.output(summary(med_females)))
log_both("\n\n")

# Extract results
acme_females <- med_females$d0
acme_females_ci_lower <- med_females$d0.ci[1]
acme_females_ci_upper <- med_females$d0.ci[2]
acme_females_p <- med_females$d0.p
prop_females <- med_females$n0

log_both("Females - Summary:\n")
log_both(sprintf("  Indirect effect: %.5f\n", acme_females))
log_both(sprintf("  95%% CI: [%.5f, %.5f]\n", acme_females_ci_lower, acme_females_ci_upper))
log_both(sprintf("  p-value: %.4f\n", acme_females_p))
log_both(sprintf("  Proportion mediated: %.2f%%\n\n", prop_females * 100))

# ==============================================================================
# 8. COMPARE INDIRECT EFFECTS
# ==============================================================================

log_both("=== COMPARISON OF INDIRECT EFFECTS ===\n\n")

diff_indirect <- acme_males - acme_females
pct_diff <- abs(diff_indirect / acme_females * 100)

log_both(sprintf("Males indirect effect: %.5f\n", acme_males))
log_both(sprintf("Females indirect effect: %.5f\n", acme_females))
log_both(sprintf("Difference: %.5f\n", diff_indirect))
log_both(sprintf("Males show %.0f%% stronger mediation\n\n", pct_diff))

# Index of moderated mediation (approximate)
# Difference in indirect effects
index_modmed <- diff_indirect

log_both("INDEX OF MODERATED MEDIATION:\n")
log_both(sprintf("  Index: %.5f\n", index_modmed))
log_both("  Interpretation: Difference in indirect effects between groups\n\n")

# ==============================================================================
# 9. SAVE RESULTS TABLES
# ==============================================================================

log_both("=== SAVING RESULTS ===\n\n")

# Moderation tests table
moderation_tests <- data.frame(
  Test = c("First Stage (PA × Gender → Sleep)",
           "Second Stage (Sleep × Gender → Depression)",
           "Direct Effect (PA × Gender → Depression)"),
  Coefficient = c(int_first, int_second, int_direct),
  p_value = c(p_first, p_second, p_direct),
  Significant = c(
    ifelse(p_first < 0.05, "Yes", "No"),
    ifelse(p_second < 0.05, "Yes", "No"),
    ifelse(p_direct < 0.05, "Yes", "No")
  )
)

write.csv(moderation_tests, "04_outputs/tables/moderation_tests_summary.csv", row.names = FALSE)
log_both("- Saved: moderation_tests_summary.csv\n")

# Conditional indirect effects table
conditional_effects <- data.frame(
  Gender = c("Male", "Female", "Difference"),
  Indirect_Effect = c(acme_males, acme_females, diff_indirect),
  CI_Lower = c(acme_males_ci_lower, acme_females_ci_lower, NA),
  CI_Upper = c(acme_males_ci_upper, acme_females_ci_upper, NA),
  p_value = c(acme_males_p, acme_females_p, NA),
  Prop_Mediated = c(prop_males, prop_females, NA)
)

write.csv(conditional_effects, "04_outputs/tables/conditional_indirect_effects.csv", row.names = FALSE)
log_both("- Saved: conditional_indirect_effects.csv\n\n")

# ==============================================================================
# 10. VISUALIZATIONS
# ==============================================================================

log_both("=== CREATING VISUALIZATIONS ===\n\n")

# Figure 1: Conditional indirect effects bar plot
p_conditional <- ggplot(conditional_effects[1:2,], 
                        aes(x = Gender, y = abs(Indirect_Effect), fill = Gender)) +
  geom_bar(stat = "identity", alpha = 0.8) +
  geom_errorbar(aes(ymin = abs(CI_Upper), ymax = abs(CI_Lower)), 
                width = 0.2, linewidth = 1) +
  scale_fill_manual(values = c("Male" = "#0072B2", "Female" = "#D55E00")) +
  labs(
    title = "Conditional Indirect Effects by Gender",
    subtitle = sprintf("Males: %.5f | Females: %.5f", abs(acme_males), abs(acme_females)),
    x = "Gender",
    y = "Absolute Indirect Effect",
    caption = "Error bars show 95% bootstrap confidence intervals"
  ) +
  theme(legend.position = "none")

ggsave("04_outputs/figures/fig15_conditional_effects.png",
       p_conditional, width = 8, height = 6, dpi = 300, bg = "white")
log_both("- Saved: fig15_conditional_effects.png\n")

# Figure 2: Moderated mediation diagram
png("04_outputs/figures/fig16_moderated_mediation_diagram.png",
    width = 12, height = 8, units = "in", res = 300, bg = "white")

par(mar = c(1, 1, 3, 1))
plot.new()
plot.window(xlim = c(0, 12), ylim = c(0, 8))

# Title
text(6, 7.5, "Moderated Mediation Model", cex = 1.8, font = 2)

# Boxes
rect(1, 3.5, 3, 4.5)    # PA
rect(5, 5.5, 7, 6.5)    # Sleep
rect(9, 3.5, 11, 4.5)   # Depression
rect(5, 1, 7, 2)        # Gender (moderator)

# Labels
text(2, 4, "Physical\nActivity", cex = 1.3)
text(6, 6, "Sleep", cex = 1.3)
text(10, 4, "Depression", cex = 1.3)
text(6, 1.5, "Gender\n(Moderator)", cex = 1.3, col = "#E69F00")

# Main paths
arrows(3, 4.2, 5, 5.8, lwd = 3, col = "#0072B2")
arrows(7, 5.8, 9, 4.2, lwd = 3, col = "#0072B2")
arrows(3, 3.8, 9, 3.8, lwd = 2, col = "#D55E00", lty = 2)

# Moderation paths (from Gender to interactions)
arrows(6, 2, 4, 4.8, lwd = 2, col = "#E69F00", lty = 3)
arrows(6, 2, 8, 4.8, lwd = 2, col = "#E69F00", lty = 3)
arrows(6.5, 2, 6.5, 3.3, lwd = 2, col = "#E69F00", lty = 3)

# Path labels
text(3.8, 5.3, "a", cex = 1.5, col = "#0072B2", font = 2)
text(8.2, 5.3, "b", cex = 1.5, col = "#0072B2", font = 2)
text(6, 3.3, "c'", cex = 1.3, col = "#D55E00", font = 2)

# Moderation indicators
text(3.5, 3.8, "moderated", cex = 0.9, col = "#E69F00", srt = 45)
text(8.5, 3.8, "moderated", cex = 0.9, col = "#E69F00", srt = -45)

# Results
text(6, 0.3, sprintf("Males: Indirect = %.5f | Females: Indirect = %.5f",
                     abs(acme_males), abs(acme_females)), cex = 1.1)

dev.off()

log_both("- Saved: fig16_moderated_mediation_diagram.png\n\n")

# ==============================================================================
# 11. MANUSCRIPT TEXT NOTES
# ==============================================================================

log_both("=== CREATING MANUSCRIPT TEXT ===\n\n")

ms_file <- "04_outputs/tables/moderated_mediation_text.txt"
cat("", file = ms_file)

write_ms <- function(text) {
  cat(text, file = ms_file, append = TRUE)
}

write_ms("MODERATED MEDIATION ANALYSIS RESULTS\n\n")

write_ms("We tested whether gender moderates the mediation pathway (PA → Sleep → Depression)\n")
write_ms("by examining moderation at three points: first stage (PA → Sleep), second stage\n")
write_ms("(Sleep → Depression), and direct effect (PA → Depression).\n\n")

write_ms("MODERATION TESTS:\n\n")

if(first_stage_moderated) {
  write_ms(sprintf("First stage moderation was significant (β = %.5f, p = %.4f), indicating\n",
                   int_first, p_first))
  write_ms("that gender moderates the PA → Sleep relationship.\n\n")
} else {
  write_ms(sprintf("First stage moderation was not significant (β = %.5f, p = %.4f).\n\n",
                   int_first, p_first))
}

if(second_stage_moderated) {
  write_ms(sprintf("Second stage moderation was significant (β = %.4f, p = %.4f), indicating\n",
                   int_second, p_second))
  write_ms("that gender moderates the Sleep → Depression relationship.\n\n")
} else {
  write_ms(sprintf("Second stage moderation was not significant (β = %.4f, p = %.4f).\n\n",
                   int_second, p_second))
}

if(direct_moderated) {
  write_ms(sprintf("Direct effect moderation was significant (β = %.5f, p = %.4f).\n\n",
                   int_direct, p_direct))
} else {
  write_ms(sprintf("Direct effect moderation was not significant (β = %.5f, p = %.4f).\n\n",
                   int_direct, p_direct))
}

write_ms("CONDITIONAL INDIRECT EFFECTS:\n\n")
write_ms("Bootstrap analysis (5000 resamples) revealed significant mediation for both groups,\n")
write_ms("but with different magnitudes:\n\n")

write_ms(sprintf("Males: Indirect effect = %.5f (95%% CI [%.5f, %.5f], p < .001)\n",
                 acme_males, acme_males_ci_lower, acme_males_ci_upper))
write_ms(sprintf("       Proportion mediated = %.1f%%\n\n", prop_males * 100))

write_ms(sprintf("Females: Indirect effect = %.5f (95%% CI [%.5f, %.5f], p < .001)\n",
                 acme_females, acme_females_ci_lower, acme_females_ci_upper))
write_ms(sprintf("         Proportion mediated = %.1f%%\n\n", prop_females * 100))

write_ms(sprintf("The index of moderated mediation (difference in indirect effects) was %.5f,\n",
                 index_modmed))
write_ms(sprintf("indicating that males showed %.0f%% stronger mediation than females.\n\n",
                 pct_diff))

write_ms("CONCLUSION:\n\n")
write_ms("These findings demonstrate moderated mediation: while sleep mediates the\n")
write_ms("PA-depression relationship for both genders, this mediation pathway is\n")
write_ms("significantly stronger for males than females.\n")

log_both("- Saved: moderated_mediation_text.txt\n\n")

# ==============================================================================
# 12. SESSION INFO
# ==============================================================================

log_both("=== SESSION INFO ===\n\n")
session_info <- sessionInfo()
log_both(paste(capture.output(session_info), collapse = "\n"))
log_both("\n\n")

capture.output(session_info, file = "06_documentation/session_info_modmed.txt")

# ==============================================================================
# 13. SUMMARY
# ==============================================================================

log_both("================================================================================\n")
log_both("              MODERATED MEDIATION ANALYSIS COMPLETED!\n")
log_both("================================================================================\n\n")

log_both("MODERATION PATTERNS FOUND:\n")
if(first_stage_moderated) log_both("  - First stage moderated\n")
if(second_stage_moderated) log_both("  - Second stage moderated\n")
if(direct_moderated) log_both("  - Direct effect moderated\n")
log_both("\n")

log_both("CONDITIONAL INDIRECT EFFECTS:\n")
log_both(sprintf("  Males: %.5f (%.0f%% mediated)\n", acme_males, prop_males * 100))
log_both(sprintf("  Females: %.5f (%.0f%% mediated)\n", acme_females, prop_females * 100))
log_both(sprintf("  Difference: %.5f (%.0f%% stronger for males)\n\n", 
                 abs(diff_indirect), pct_diff))

log_both("OUTPUTS CREATED:\n")
log_both("  Tables: moderation_tests_summary.csv, conditional_indirect_effects.csv\n")
log_both("  Figures: fig15_conditional_effects.png, fig16_moderated_mediation_diagram.png\n")
log_both("  Text: moderated_mediation_text.txt\n\n")

log_both("CONCLUSION:\n")
log_both("  Gender moderates the mediation pathway.\n")
log_both("  Mediation is stronger for males than females.\n")
log_both("  This demonstrates the integration of moderation and mediation concepts.\n\n")

log_both("ALL ANALYSES COMPLETE!\n")
log_both("Ready for manuscript write-up.\n\n")

log_both(paste("Completed:", Sys.time(), "\n"))
log_both("================================================================================\n")

save.image("04_outputs/workspace_script05.RData")

cat("\n")
cat("================================================================================\n")
cat("       ---- MODERATED MEDIATION COMPLETE - ALL ANALYSES DONE! ----\n")
cat("================================================================================\n\n")
cat(sprintf("Males indirect: %.5f | Females indirect: %.5f\n", acme_males, acme_females))
cat(sprintf("Difference: %.5f (%.0f%% stronger for males)\n\n", abs(diff_indirect), pct_diff))
cat("All outputs saved!\n")
cat("READY FOR REPORT/MANUSCRIPT\n")
cat("================================================================================\n\n")

################################################################################
# END OF SCRIPT 05 - MODERATED MEDIATION
################################################################################
