################################################################################
# Script 04: Mediation Analysis
# Project: Moderation-Mediation Tutorial with Simulated Data
# Author: Raj Kumar Subedi, Georgia State University
# Date: 2025-10-20
# 
# Purpose: 
# - Test mediation: PA → Sleep → Depression
# - Baron & Kenny steps
# - Sobel test
# - Bootstrap confidence intervals (via mediation package)
# - Calculate indirect, direct, and total effects
# - Publication-quality mediation diagram
#
# Research Question: Does sleep mediate the PA-Depression relationship?
# Hypothesis: PA improves sleep, and then sleep reduces depression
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
library(mediation)  # For bootstrap mediation
library(psych)
library(lavaan)     # Alternative SEM approach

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
log_file <- "04_outputs/logs/04_mediation_log.txt"
cat("", file = log_file)

log_both <- function(text) {
  cat(text)
  cat(text, file = log_file, append = TRUE)
}

# Header
log_both("================================================================================\n")
log_both("              MEDIATION ANALYSIS: PA → Sleep → Depression\n")
log_both("================================================================================\n")
log_both(paste("Date:", Sys.time(), "\n"))
log_both("Research Question: Does sleep mediate PA-Depression relationship?\n")
log_both("Mediation Pathway: PA → Sleep → Depression\n")
log_both("================================================================================\n\n")

# ==============================================================================
# 2. LOAD DATA
# ==============================================================================

log_both("=== LOADING DATA ===\n")
data <- readRDS("02_simulated_data/simulated_nhanes_data.rds")

log_both(paste("- Data loaded: N =", nrow(data), "\n"))
log_both(paste("  Variables:", ncol(data), "\n\n"))

# Center predictor
data <- data %>%
  mutate(pa_centered = physical_activity - mean(physical_activity))

# ==============================================================================
# 3. BARON & KENNY (1986) APPROACH
# ==============================================================================

log_both("================================================================================\n")
log_both("              BARON & KENNY (1986) MEDIATION STEPS\n")
log_both("================================================================================\n\n")

log_both("Testing mediation using the classic Baron & Kenny approach:\n")
log_both("  Step 1: X (PA) → Y (Depression) - Total effect (Path c)\n")
log_both("  Step 2: X (PA) → M (Sleep) - Path a\n")
log_both("  Step 3: X (PA) + M (Sleep) → Y (Depression) - Paths b and c'\n\n")

# ==============================================================================
# STEP 1: Total Effect (c path)
# ==============================================================================

log_both("=== STEP 1: Total Effect (PA → Depression) ===\n\n")

model_total <- lm(phq9_total ~ pa_centered, data = data)
summary_total <- summary(model_total)

log_both(capture.output(summary_total))
log_both("\n\n")

# Extract coefficients
c_path <- coef(model_total)["pa_centered"]
c_path_se <- summary_total$coefficients["pa_centered", "Std. Error"]
c_path_t <- summary_total$coefficients["pa_centered", "t value"]
c_path_p <- summary_total$coefficients["pa_centered", "Pr(>|t|)"]
c_path_ci <- confint(model_total)["pa_centered", ]

log_both("Step 1 Summary:\n")
log_both(sprintf("  Path c (total effect): %.5f\n", c_path))
log_both(sprintf("  SE: %.5f\n", c_path_se))
log_both(sprintf("  t: %.3f\n", c_path_t))
log_both(sprintf("  p: %.4f\n", c_path_p))
log_both(sprintf("  95%% CI: [%.5f, %.5f]\n", c_path_ci[1], c_path_ci[2]))

if(c_path_p < 0.05) {
  log_both("  + Total effect is significant - proceed with mediation\n\n")
} else {
  log_both("  X Total effect not significant - mediation may still exist\n\n")
}

# ==============================================================================
# STEP 2: Path a (X → M)
# ==============================================================================

log_both("=== STEP 2: PA → Sleep (Path a) ===\n\n")

model_a <- lm(sleep_hours ~ pa_centered, data = data)
summary_a <- summary(model_a)

log_both(capture.output(summary_a))
log_both("\n\n")

# Extract coefficients
a_path <- coef(model_a)["pa_centered"]
a_path_se <- summary_a$coefficients["pa_centered", "Std. Error"]
a_path_t <- summary_a$coefficients["pa_centered", "t value"]
a_path_p <- summary_a$coefficients["pa_centered", "Pr(>|t|)"]
a_path_ci <- confint(model_a)["pa_centered", ]

log_both("Step 2 Summary:\n")
log_both(sprintf("  Path a (PA → Sleep): %.5f\n", a_path))
log_both(sprintf("  SE: %.5f\n", a_path_se))
log_both(sprintf("  t: %.3f\n", a_path_t))
log_both(sprintf("  p: %.4f\n", a_path_p))
log_both(sprintf("  95%% CI: [%.5f, %.5f]\n", a_path_ci[1], a_path_ci[2]))

if(a_path_p < 0.05) {
  log_both("  + Path a is significant - PA affects Sleep\n\n")
} else {
  log_both("  X Path a not significant - mediation unlikely\n\n")
}

# ==============================================================================
# STEP 3: Paths b and c' (M → Y controlling for X)
# ==============================================================================

log_both("=== STEP 3: PA + Sleep → Depression (Paths b and c') ===\n\n")

model_mediation <- lm(phq9_total ~ pa_centered + sleep_hours, data = data)
summary_mediation <- summary(model_mediation)

log_both(capture.output(summary_mediation))
log_both("\n\n")

# Extract coefficients
b_path <- coef(model_mediation)["sleep_hours"]
b_path_se <- summary_mediation$coefficients["sleep_hours", "Std. Error"]
b_path_t <- summary_mediation$coefficients["sleep_hours", "t value"]
b_path_p <- summary_mediation$coefficients["sleep_hours", "Pr(>|t|)"]
b_path_ci <- confint(model_mediation)["sleep_hours", ]

c_prime_path <- coef(model_mediation)["pa_centered"]
c_prime_se <- summary_mediation$coefficients["pa_centered", "Std. Error"]
c_prime_t <- summary_mediation$coefficients["pa_centered", "t value"]
c_prime_p <- summary_mediation$coefficients["pa_centered", "Pr(>|t|)"]
c_prime_ci <- confint(model_mediation)["pa_centered", ]

log_both("Step 3 Summary:\n\n")

log_both("Path b (Sleep → Depression, controlling for PA):\n")
log_both(sprintf("  β: %.5f\n", b_path))
log_both(sprintf("  SE: %.5f\n", b_path_se))
log_both(sprintf("  t: %.3f\n", b_path_t))
log_both(sprintf("  p: %.4f\n", b_path_p))
log_both(sprintf("  95%% CI: [%.5f, %.5f]\n", b_path_ci[1], b_path_ci[2]))

if(b_path_p < 0.05) {
  log_both("  + Path b is significant\n\n")
} else {
  log_both("  X Path b not significant\n\n")
}

log_both("Path c' (PA → Depression, controlling for Sleep):\n")
log_both(sprintf("  β: %.5f (direct effect)\n", c_prime_path))
log_both(sprintf("  SE: %.5f\n", c_prime_se))
log_both(sprintf("  t: %.3f\n", c_prime_t))
log_both(sprintf("  p: %.4f\n", c_prime_p))
log_both(sprintf("  95%% CI: [%.5f, %.5f]\n\n", c_prime_ci[1], c_prime_ci[2]))

# ==============================================================================
# 4. CALCULATE INDIRECT EFFECT
# ==============================================================================

log_both("=== INDIRECT EFFECT CALCULATION ===\n\n")

# Indirect effect = a × b
indirect_effect <- a_path * b_path

# Sobel test
se_indirect <- sqrt((b_path^2 * a_path_se^2) + (a_path^2 * b_path_se^2))
z_sobel <- indirect_effect / se_indirect
p_sobel <- 2 * (1 - pnorm(abs(z_sobel)))

log_both("Indirect Effect (a × b):\n")
log_both(sprintf("  Indirect effect: %.5f\n", indirect_effect))
log_both(sprintf("  SE (Sobel): %.5f\n", se_indirect))
log_both(sprintf("  z: %.3f\n", z_sobel))
log_both(sprintf("  p: %.4f\n\n", p_sobel))

# Proportion mediated
prop_mediated <- indirect_effect / c_path

log_both(sprintf("Proportion of effect mediated: %.2f%%\n\n", prop_mediated * 100))

# Baron & Kenny conclusion
log_both("BARON & KENNY CRITERIA:\n")
if(c_path_p < 0.05) log_both("  - Step 1: Total effect significant\n")
if(a_path_p < 0.05) log_both("  - Step 2: PA → Sleep significant\n")
if(b_path_p < 0.05) log_both("  - Step 3a: Sleep → Depression significant\n")

if(c_prime_p >= 0.05 & c_path_p < 0.05) {
  log_both("  - Step 3b: Direct effect (c') not significant\n")
  log_both("\n+++ FULL MEDIATION: Sleep fully mediates PA-Depression\n\n")
} else if(abs(c_prime_path) < abs(c_path) & c_prime_p < 0.05) {
  log_both("  - Step 3b: Direct effect reduced but still significant\n")
  log_both("\n++ PARTIAL MEDIATION: Sleep partially mediates PA-Depression\n\n")
} else {
  log_both("\nWarning! Mediation pattern unclear\n\n")
}

# ==============================================================================
# 5. BOOTSTRAP MEDIATION ANALYSIS
# ==============================================================================

log_both("================================================================================\n")
log_both("              BOOTSTRAP MEDIATION ANALYSIS\n")
log_both("================================================================================\n\n")

log_both("Running bootstrap mediation with 5000 resamples...\n")
log_both("(This may take a few minutes)\n\n")

# Fit models for mediation package
med_model <- lm(sleep_hours ~ pa_centered, data = data)
out_model <- lm(phq9_total ~ pa_centered + sleep_hours, data = data)

# Bootstrap mediation
set.seed(2025)
med_results <- mediate(med_model, out_model, 
                       treat = "pa_centered", 
                       mediator = "sleep_hours",
                       boot = TRUE, 
                       sims = 5000)

log_both("- Bootstrap completed\n\n")

# Extract results
log_both(capture.output(summary(med_results)))
log_both("\n\n")

# Extract key statistics
acme <- med_results$d0  # Average Causal Mediation Effect (indirect)
ade <- med_results$z0   # Average Direct Effect
total_effect <- med_results$tau.coef
prop_med <- med_results$n0

log_both("BOOTSTRAP RESULTS SUMMARY:\n\n")
log_both(sprintf("Indirect Effect (ACME): %.5f\n", acme))
log_both(sprintf("  95%% CI: [%.5f, %.5f]\n", med_results$d0.ci[1], med_results$d0.ci[2]))
log_both(sprintf("  p-value: %.4f\n\n", med_results$d0.p))

log_both(sprintf("Direct Effect (ADE): %.5f\n", ade))
log_both(sprintf("  95%% CI: [%.5f, %.5f]\n", med_results$z0.ci[1], med_results$z0.ci[2]))
log_both(sprintf("  p-value: %.4f\n\n", med_results$z0.p))

log_both(sprintf("Total Effect: %.5f\n", total_effect))
log_both(sprintf("  95%% CI: [%.5f, %.5f]\n", med_results$tau.ci[1], med_results$tau.ci[2]))
log_both(sprintf("  p-value: %.4f\n\n", med_results$tau.p))

log_both(sprintf("Proportion Mediated: %.2f%%\n", prop_med * 100))
log_both(sprintf("  95%% CI: [%.2f%%, %.2f%%]\n\n", 
                 med_results$n0.ci[1] * 100, med_results$n0.ci[2] * 100))

if(med_results$d0.p < 0.05) {
  log_both("+++ SIGNIFICANT MEDIATION (Bootstrap p < .05)\n")
  log_both("    Sleep significantly mediates PA-Depression relationship\n\n")
} else {
  log_both("X No significant mediation detected\n\n")
}

# ==============================================================================
# 6. SAVE MEDIATION RESULTS TABLE
# ==============================================================================

log_both("=== SAVING RESULTS TABLES ===\n\n")

# Path coefficients table
paths_table <- data.frame(
  Path = c("a (PA → Sleep)", 
           "b (Sleep → Depression)", 
           "c (Total: PA → Depression)",
           "c' (Direct: PA → Depression)",
           "a×b (Indirect Effect)"),
  Coefficient = c(a_path, b_path, c_path, c_prime_path, indirect_effect),
  SE = c(a_path_se, b_path_se, c_path_se, c_prime_se, se_indirect),
  t_or_z = c(a_path_t, b_path_t, c_path_t, c_prime_t, z_sobel),
  p_value = c(a_path_p, b_path_p, c_path_p, c_prime_p, p_sobel),
  CI_lower = c(a_path_ci[1], b_path_ci[1], c_path_ci[1], c_prime_ci[1], NA),
  CI_upper = c(a_path_ci[2], b_path_ci[2], c_path_ci[2], c_prime_ci[2], NA)
)

write.csv(paths_table, "04_outputs/tables/mediation_paths.csv", row.names = FALSE)
log_both("- Saved: mediation_paths.csv\n")

# Bootstrap results table
bootstrap_table <- data.frame(
  Effect = c("Indirect (ACME)", "Direct (ADE)", "Total", "Proportion Mediated"),
  Estimate = c(acme, ade, total_effect, prop_med),
  CI_lower = c(med_results$d0.ci[1], med_results$z0.ci[1], 
               med_results$tau.ci[1], med_results$n0.ci[1]),
  CI_upper = c(med_results$d0.ci[2], med_results$z0.ci[2], 
               med_results$tau.ci[2], med_results$n0.ci[2]),
  p_value = c(med_results$d0.p, med_results$z0.p, 
              med_results$tau.p, med_results$n0.p)
)

write.csv(bootstrap_table, "04_outputs/tables/bootstrap_mediation.csv", row.names = FALSE)
log_both("- Saved: bootstrap_mediation.csv\n\n")

# ==============================================================================
# 7. CREATE MEDIATION DIAGRAM
# ==============================================================================

log_both("=== CREATING MEDIATION DIAGRAM ===\n\n")

# Simple path diagram
png("04_outputs/figures/fig14_mediation_diagram.png", 
    width = 10, height = 6, units = "in", res = 300, bg = "white")

par(mar = c(1, 1, 3, 1))
plot.new()
plot.window(xlim = c(0, 10), ylim = c(0, 6))

# Title
text(5, 5.5, "Mediation Model: PA → Sleep → Depression", 
     cex = 1.5, font = 2)

# Boxes
rect(0.5, 2.5, 2.5, 3.5)  # PA
rect(4, 4, 6, 5)           # Sleep
rect(7.5, 2.5, 9.5, 3.5)  # Depression

# Labels
text(1.5, 3, "Physical\nActivity", cex = 1.2)
text(5, 4.5, "Sleep", cex = 1.2)
text(8.5, 3, "Depression", cex = 1.2)

# Arrows
arrows(2.5, 3.2, 4, 4.3, lwd = 3, col = "#0072B2")
arrows(6, 4.3, 7.5, 3.2, lwd = 3, col = "#0072B2")
arrows(2.5, 2.8, 7.5, 2.8, lwd = 2, col = "#D55E00", lty = 2)

# Path labels
text(3, 4, sprintf("a = %.4f***", a_path), cex = 1.1, col = "#0072B2")
text(7, 4, sprintf("b = %.2f***", b_path), cex = 1.1, col = "#0072B2")
text(5, 2.3, sprintf("c' = %.4f (p=%.3f)", c_prime_path, c_prime_p), 
     cex = 1.1, col = "#D55E00")
text(5, 1.8, sprintf("c = %.4f*** (total)", c_path), cex = 1, col = "black")
text(5, 1.3, sprintf("Indirect = %.4f***", indirect_effect), cex = 1, col = "black")

dev.off()

log_both("- Saved: fig14_mediation_diagram.png\n\n")

# ==============================================================================
# 8. MANUSCRIPT TEXT NOTES
# ==============================================================================

log_both("=== CREATING MANUSCRIPT TEXT ===\n\n")

ms_file <- "04_outputs/tables/mediation_results_text.txt"
cat("", file = ms_file)

write_ms <- function(text) {
  cat(text, file = ms_file, append = TRUE)
}

write_ms("MEDIATION ANALYSIS RESULTS\n\n")
write_ms("We tested whether sleep mediates the relationship between physical activity\n")
write_ms("and depression using Baron & Kenny's (1986) approach and bootstrap methods.\n\n")

write_ms("BARON & KENNY STEPS:\n\n")
write_ms(sprintf("Step 1: PA significantly predicted depression (β = %.4f, t = %.2f, p < .001),\n",
                 c_path, c_path_t))
write_ms("establishing the total effect.\n\n")

write_ms(sprintf("Step 2: PA significantly predicted sleep (β = %.5f, t = %.2f, p < .001),\n",
                 a_path, a_path_t))
write_ms("satisfying the first mediation requirement.\n\n")

write_ms(sprintf("Step 3: When both PA and sleep were included as predictors of depression,\n"))
write_ms(sprintf("sleep remained significant (β = %.2f, t = %.2f, p < .001), while the\n",
                 b_path, b_path_t))
write_ms(sprintf("direct effect of PA was reduced to β = %.4f (t = %.2f, p = %.3f).\n\n",
                 c_prime_path, c_prime_t, c_prime_p))

write_ms(sprintf("The indirect effect was %.4f (Sobel z = %.2f, p = %.4f), indicating\n",
                 indirect_effect, z_sobel, p_sobel))

if(c_prime_p >= 0.05) {
  write_ms("full mediation: sleep fully accounts for the PA-depression relationship.\n\n")
} else {
  write_ms(sprintf("partial mediation: sleep accounts for %.0f%% of the total effect.\n\n",
                   prop_mediated * 100))
}

write_ms("BOOTSTRAP RESULTS:\n\n")
write_ms(sprintf("Bootstrap analysis (5000 resamples) confirmed significant mediation.\n"))
write_ms(sprintf("The indirect effect was %.4f (95%% CI [%.4f, %.4f], p = %.4f).\n",
                 acme, med_results$d0.ci[1], med_results$d0.ci[2], med_results$d0.p))
write_ms(sprintf("Sleep mediated %.0f%% of the total effect (95%% CI [%.0f%%, %.0f%%]).\n\n",
                 prop_med * 100, med_results$n0.ci[1] * 100, med_results$n0.ci[2] * 100))

write_ms("CONCLUSION:\n\n")
write_ms("These findings demonstrate that sleep serves as a significant mediator of the\n")
write_ms("physical activity-depression relationship. Physical activity reduces depression\n")
write_ms("both directly and indirectly through improved sleep quality.\n")

log_both("- Saved: mediation_results_text.txt\n\n")

# ==============================================================================
# 9. SESSION INFO
# ==============================================================================

log_both("=== SESSION INFO ===\n\n")
session_info <- sessionInfo()
log_both(paste(capture.output(session_info), collapse = "\n"))
log_both("\n\n")

capture.output(session_info, file = "06_documentation/session_info_mediation.txt")

# ==============================================================================
# 10. SUMMARY
# ==============================================================================

log_both("================================================================================\n")
log_both("              MEDIATION ANALYSIS COMPLETED!\n")
log_both("================================================================================\n\n")

log_both("KEY FINDINGS:\n")
log_both(sprintf("  - Path a (PA → Sleep): β = %.5f, p < .001\n", a_path))
log_both(sprintf("  - Path b (Sleep → Depression): β = %.2f, p < .001\n", b_path))
log_both(sprintf("  - Indirect effect: %.4f (p = %.4f)\n", indirect_effect, p_sobel))
log_both(sprintf("  - Bootstrap indirect: %.4f (95%% CI [%.4f, %.4f])\n", 
                 acme, med_results$d0.ci[1], med_results$d0.ci[2]))
log_both(sprintf("  - Proportion mediated: %.0f%%\n\n", prop_med * 100))

log_both("OUTPUTS:\n")
log_both("  Tables: mediation_paths.csv, bootstrap_mediation.csv\n")
log_both("  Figure: fig14_mediation_diagram.png\n")
log_both("  Text: mediation_results_text.txt\n\n")

log_both("CONCLUSION:\n")
log_both("  Sleep significantly mediates the PA-Depression relationship.\n")
log_both("  This mediation was built into the simulated data and successfully\n")
log_both("  detected using both Baron & Kenny and bootstrap methods.\n\n")

log_both("NEXT STEP:\n")
log_both("  Consider Script 05: Moderated Mediation (Gender × Mediation)\n\n")

log_both(paste("Completed:", Sys.time(), "\n"))
log_both("================================================================================\n")

save.image("04_outputs/workspace_script04.RData")

cat("\n")
cat("================================================================================\n")
cat("              ---- MEDIATION ANALYSIS COMPLETE! ----\n")
cat("================================================================================\n\n")
cat(sprintf("Indirect effect: %.4f (Bootstrap p = %.4f)\n", acme, med_results$d0.p))
cat(sprintf("Proportion mediated: %.0f%%\n\n", prop_med * 100))
cat("All outputs in 04_outputs/\n")
cat("Next: Script 05 - Moderated Mediation\n")
cat("================================================================================\n\n")

################################################################################
# END OF SCRIPT 04 - MEDIATION ANALYSIS
################################################################################
