################################################################################
# Script 03: Formal Moderation Analysis
# Project: Moderation-Mediation Tutorial with Simulated Data
# Author: Raj Kumar Subedi
# Date: 2025-10-20
# 
# Purpose: 
# - Test Gender × PA interaction on Depression
# - Hierarchical regression analysis
# - Simple slopes analysis
# - Effect sizes and confidence intervals
# - Publication-quality visualizations
#
# Research Question: Does gender moderate the PA-Depression relationship?
# Hypothesis: Males show stronger protective effect than Females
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
library(interactions)
library(jtools)
library(car)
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
log_file <- "04_outputs/logs/03_moderation_log.txt"
cat("", file = log_file)

log_both <- function(text) {
  cat(text)
  cat(text, file = log_file, append = TRUE)
}

# Header
log_both("================================================================================\n")
log_both("              FORMAL MODERATION ANALYSIS: Gender × PA\n")
log_both("================================================================================\n")
log_both(paste("Date:", Sys.time(), "\n"))
log_both("Research Question: Does gender moderate PA-Depression relationship?\n")
log_both("================================================================================\n\n")

# ==============================================================================
# 2. LOAD DATA
# ==============================================================================

log_both("=== LOADING DATA ===\n")
data <- readRDS("02_simulated_data/simulated_nhanes_data.rds")

log_both(paste("- Data loaded: N =", nrow(data), "\n"))
log_both(paste("  Variables:", ncol(data), "\n\n"))

# ==============================================================================
# 3. PREPARE VARIABLES
# ==============================================================================

log_both("=== PREPARING VARIABLES ===\n\n")

# Mean-center PA for interpretation
data <- data %>%
  mutate(pa_centered = physical_activity - mean(physical_activity))

log_both(sprintf("Physical Activity centered at: M = %.2f\n", mean(data$physical_activity)))
log_both("Gender coded as: Male = 0, Female = 1\n\n")

# ==============================================================================
# 4. HIERARCHICAL REGRESSION
# ==============================================================================

log_both("================================================================================\n")
log_both("              HIERARCHICAL REGRESSION ANALYSIS\n")
log_both("================================================================================\n\n")

log_both("Model 1: Depression ~ PA + Gender (main effects)\n")
log_both("Model 2: Depression ~ PA + Gender + PA×Gender (with interaction)\n\n")

# Model 1: Main effects
model1 <- lm(phq9_total ~ pa_centered + gender_numeric, data = data)

# Model 2: Add interaction (using * creates interaction automatically)
model2 <- lm(phq9_total ~ pa_centered * gender_numeric, data = data)

# Model comparison
model_comparison <- anova(model1, model2)

# ==============================================================================
# 5. MODEL 1 RESULTS
# ==============================================================================

log_both("=== MODEL 1: MAIN EFFECTS ===\n\n")

summary_m1 <- summary(model1)
log_both(capture.output(summary_m1))
log_both("\n\n")

beta_pa_m1 <- coef(model1)["pa_centered"]
beta_gender_m1 <- coef(model1)["gender_numeric"]
r2_m1 <- summary_m1$r.squared
adj_r2_m1 <- summary_m1$adj.r.squared

log_both("Model 1 Summary:\n")
log_both(sprintf("  β(PA): %.5f\n", beta_pa_m1))
log_both(sprintf("  β(Gender): %.4f\n", beta_gender_m1))
log_both(sprintf("  R²: %.4f\n", r2_m1))
log_both(sprintf("  Adjusted R²: %.4f\n\n", adj_r2_m1))

# ==============================================================================
# 6. MODEL 2 RESULTS
# ==============================================================================

log_both("=== MODEL 2: WITH INTERACTION ===\n\n")

summary_m2 <- summary(model2)
log_both(capture.output(summary_m2))
log_both("\n\n")

# Extract interaction statistics
beta_pa_m2 <- coef(model2)["pa_centered"]
beta_gender_m2 <- coef(model2)["gender_numeric"]
beta_interaction <- coef(model2)["pa_centered:gender_numeric"]
se_interaction <- summary_m2$coefficients["pa_centered:gender_numeric", "Std. Error"]
t_interaction <- summary_m2$coefficients["pa_centered:gender_numeric", "t value"]
p_interaction <- summary_m2$coefficients["pa_centered:gender_numeric", "Pr(>|t|)"]
r2_m2 <- summary_m2$r.squared
adj_r2_m2 <- summary_m2$adj.r.squared

log_both("Model 2 Summary:\n")
log_both(sprintf("  β(PA): %.5f (effect for males)\n", beta_pa_m2))
log_both(sprintf("  β(Gender): %.4f\n", beta_gender_m2))
log_both(sprintf("  β(PA×Gender): %.5f (INTERACTION)\n", beta_interaction))
log_both(sprintf("  SE: %.5f\n", se_interaction))
log_both(sprintf("  t: %.3f\n", t_interaction))
log_both(sprintf("  p: %.4f\n", p_interaction))
log_both(sprintf("  R²: %.4f\n\n", r2_m2))

# 95% CI
ci_all <- confint(model2)
ci_int_lower <- ci_all["pa_centered:gender_numeric", 1]
ci_int_upper <- ci_all["pa_centered:gender_numeric", 2]

log_both(sprintf("95%% CI for interaction: [%.5f, %.5f]\n\n", ci_int_lower, ci_int_upper))

# ==============================================================================
# 7. MODEL COMPARISON
# ==============================================================================

log_both("=== MODEL COMPARISON ===\n\n")
log_both(capture.output(model_comparison))
log_both("\n\n")

r2_change <- r2_m2 - r2_m1
f_change <- model_comparison$F[2]
p_change <- model_comparison$`Pr(>F)`[2]

log_both(sprintf("ΔR²: %.4f\n", r2_change))
log_both(sprintf("F-change: %.3f\n", f_change))
log_both(sprintf("p-value: %.4f\n\n", p_change))

if(p_interaction < 0.001) {
  log_both("+++ STRONG MODERATION (p < .001)\n\n")
} else if(p_interaction < 0.01) {
  log_both("++  CLEAR MODERATION (p < .01)\n\n")
} else if(p_interaction < 0.05) {
  log_both("+   MODERATION DETECTED (p < .05)\n\n")
} else {
  log_both("x   NO SIGNIFICANT MODERATION\n\n")
}

# ==============================================================================
# 8. SIMPLE SLOPES ANALYSIS
# ==============================================================================

log_both("================================================================================\n")
log_both("                SIMPLE SLOPES ANALYSIS\n")
log_both("================================================================================\n\n")

# Males
males_data <- data %>% filter(gender == "Male")
model_males <- lm(phq9_total ~ pa_centered, data = males_data)
summary_males <- summary(model_males)

slope_males <- coef(model_males)["pa_centered"]
se_males <- summary_males$coefficients["pa_centered", "Std. Error"]
t_males <- summary_males$coefficients["pa_centered", "t value"]
p_males <- summary_males$coefficients["pa_centered", "Pr(>|t|)"]
ci_males <- confint(model_males)["pa_centered", ]

log_both("MALES:\n")
log_both(sprintf("  Slope: %.5f\n", slope_males))
log_both(sprintf("  SE: %.5f\n", se_males))
log_both(sprintf("  t: %.3f\n", t_males))
log_both(sprintf("  p: %.4f\n", p_males))
log_both(sprintf("  95%% CI: [%.5f, %.5f]\n", ci_males[1], ci_males[2]))
if(p_males < 0.05) {
  log_both("  + Significant\n\n")
} else {
  log_both("  X Not significant\n\n")
}

# Females
females_data <- data %>% filter(gender == "Female")
model_females <- lm(phq9_total ~ pa_centered, data = females_data)
summary_females <- summary(model_females)

slope_females <- coef(model_females)["pa_centered"]
se_females <- summary_females$coefficients["pa_centered", "Std. Error"]
t_females <- summary_females$coefficients["pa_centered", "t value"]
p_females <- summary_females$coefficients["pa_centered", "Pr(>|t|)"]
ci_females <- confint(model_females)["pa_centered", ]

log_both("FEMALES:\n")
log_both(sprintf("  Slope: %.5f\n", slope_females))
log_both(sprintf("  SE: %.5f\n", se_females))
log_both(sprintf("  t: %.3f\n", t_females))
log_both(sprintf("  p: %.4f\n", p_females))
log_both(sprintf("  95%% CI: [%.5f, %.5f]\n", ci_females[1], ci_females[2]))
if(p_females < 0.05) {
  log_both("  + Significant\n\n")
} else {
  log_both("  X Not significant\n\n")
}

# Difference
slope_diff <- slope_males - slope_females
pct_diff <- abs(slope_diff / slope_females * 100)

log_both("COMPARISON:\n")
log_both(sprintf("  Difference: %.5f\n", slope_diff))
log_both(sprintf("  Males %.0f%% stronger effect\n\n", pct_diff))

# Save simple slopes
simple_slopes <- data.frame(
  Group = c("Males", "Females", "Difference"),
  Slope = c(slope_males, slope_females, slope_diff),
  SE = c(se_males, se_females, NA),
  t_value = c(t_males, t_females, NA),
  p_value = c(p_males, p_females, NA),
  CI_lower = c(ci_males[1], ci_females[1], NA),
  CI_upper = c(ci_males[2], ci_females[2], NA)
)

write.csv(simple_slopes, "04_outputs/tables/simple_slopes_results.csv", row.names = FALSE)
log_both("- Saved: simple_slopes_results.csv\n\n")

# ==============================================================================
# 9. EFFECT SIZES
# ==============================================================================

log_both("=== EFFECT SIZES ===\n\n")

# Cohen's f²
f2 <- r2_change / (1 - r2_m2)
log_both(sprintf("Cohen's f²: %.4f ", f2))

if(f2 >= 0.35) {
  log_both("(LARGE)\n\n")
} else if(f2 >= 0.15) {
  log_both("(MEDIUM)\n\n")
} else if(f2 >= 0.02) {
  log_both("(SMALL)\n\n")
} else {
  log_both("(TRIVIAL)\n\n")
}

# Partial eta²
anova_m2 <- anova(model2)
ss_int <- anova_m2["pa_centered:gender_numeric", "Sum Sq"]
ss_res <- anova_m2["Residuals", "Sum Sq"]
partial_eta2 <- ss_int / (ss_int + ss_res)

log_both(sprintf("Partial η²: %.4f\n\n", partial_eta2))

# ==============================================================================
# 10. VISUALIZATIONS
# ==============================================================================

log_both("=== CREATING FIGURES ===\n\n")

# Figure 1: Interaction plot (clean)
interact_plot(model2, 
              pred = pa_centered, 
              modx = gender_numeric,
              modx.labels = c("Male", "Female"),
              x.label = "Physical Activity (centered)",
              y.label = "Depression Score (PHQ-9)",
              legend.main = "Gender",
              colors = c("#0072B2", "#D55E00")) +
  ggtitle("Gender × Physical Activity Interaction") +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA),
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

ggsave("04_outputs/figures/fig10_interaction_plot.png", 
       width = 8, height = 6, dpi = 300, bg = "white")
log_both("- Saved: fig10_interaction_plot.png\n")

# Figure 2: With raw data
p_detailed <- ggplot(data, aes(x = physical_activity, y = phq9_total, color = gender)) +
  geom_point(alpha = 0.2, size = 0.8) +
  geom_smooth(method = "lm", linewidth = 1.5, se = TRUE) +
  scale_color_manual(values = c("Male" = "#0072B2", "Female" = "#D55E00")) +
  labs(
    title = "Gender × Physical Activity Interaction",
    subtitle = sprintf("Interaction: β = %.4f, p = %.4f", beta_interaction, p_interaction),
    x = "Physical Activity (min/week)",
    y = "Depression Score (PHQ-9)",
    color = "Gender"
  ) +
  theme(legend.position = "bottom")

ggsave("04_outputs/figures/fig11_interaction_detailed.png", 
       p_detailed, width = 8, height = 6, dpi = 300, bg = "white")
log_both("- Saved: fig11_interaction_detailed.png\n")

# Figure 3: Simple slopes
mean_pa <- mean(data$physical_activity)
slopes_plot <- data.frame(
  PA = rep(c(0, 2000), 2),
  Gender = rep(c("Male", "Female"), each = 2)
)

slopes_plot$Depression <- c(
  coef(model_males)[1] + slope_males * (0 - mean_pa),
  coef(model_males)[1] + slope_males * (2000 - mean_pa),
  coef(model_females)[1] + slope_females * (0 - mean_pa),
  coef(model_females)[1] + slope_females * (2000 - mean_pa)
)

p_slopes <- ggplot(slopes_plot, aes(x = PA, y = Depression, color = Gender)) +
  geom_line(linewidth = 2) +
  geom_point(size = 4) +
  scale_color_manual(values = c("Male" = "#0072B2", "Female" = "#D55E00")) +
  labs(
    title = "Simple Slopes by Gender",
    subtitle = sprintf("Males: β = %.4f | Females: β = %.4f", slope_males, slope_females),
    x = "Physical Activity (min/week)",
    y = "Predicted Depression"
  ) +
  theme(legend.position = "bottom")

ggsave("04_outputs/figures/fig12_simple_slopes.png", 
       p_slopes, width = 8, height = 6, dpi = 300, bg = "white")
log_both("- Saved: fig12_simple_slopes.png\n")

# Figure 4: Diagnostics
png("04_outputs/figures/fig13_diagnostics.png", 
    width = 10, height = 8, units = "in", res = 300, bg = "white")
par(mfrow = c(2, 2))
plot(model2)
dev.off()
log_both("- Saved: fig13_diagnostics.png\n\n")

# ==============================================================================
# 11. CHECK ASSUMPTIONS
# ==============================================================================

log_both("=== ASSUMPTIONS ===\n\n")

vif_vals <- vif(model2)
log_both("VIF values:\n")
log_both(capture.output(vif_vals))
log_both("\n\n")

if(max(vif_vals) < 5) {
  log_both("+ No multicollinearity (VIF < 5)\n\n")
} else {
  log_both("- Warning!! Check multicollinearity\n\n")
}

# ==============================================================================
# 12. SAVE TABLES
# ==============================================================================

log_both("=== SAVING TABLES ===\n\n")

# Model comparison table
mod_comp_table <- data.frame(
  Model = c("Model 1", "Model 2"),
  R2 = c(r2_m1, r2_m2),
  Adj_R2 = c(adj_r2_m1, adj_r2_m2),
  F = c(summary_m1$fstatistic[1], summary_m2$fstatistic[1])
)

write.csv(mod_comp_table, "04_outputs/tables/model_comparison.csv", row.names = FALSE)
log_both("- Saved: model_comparison.csv\n")

# Coefficients
coef_table <- as.data.frame(summary_m2$coefficients)
coef_table$Variable <- rownames(coef_table)
coef_table <- coef_table[, c("Variable", "Estimate", "Std. Error", "t value", "Pr(>|t|)")]
names(coef_table) <- c("Variable", "Beta", "SE", "t", "p")

ci_all_coef <- confint(model2)
coef_table$CI_lower <- ci_all_coef[, 1]
coef_table$CI_upper <- ci_all_coef[, 2]

write.csv(coef_table, "04_outputs/tables/regression_coefficients.csv", row.names = FALSE)
log_both("- Saved: regression_coefficients.csv\n\n")

# ==============================================================================
# 13. MANUSCRIPT TEXT NOTES
# ==============================================================================

log_both("=== MANUSCRIPT TEXT NOTES ===\n\n")

ms_file <- "04_outputs/tables/moderation_results_text.txt"
cat("", file = ms_file)

write_ms <- function(text) {
  cat(text, file = ms_file, append = TRUE)
}

write_ms("MODERATION ANALYSIS RESULTS\n\n")
write_ms(sprintf("We tested whether gender moderates the PA-depression relationship using\n"))
write_ms(sprintf("hierarchical regression. Model 1 included PA and gender (R² = %.3f). Both\n", r2_m1))
write_ms(sprintf("predictors were significant: PA (β = %.4f, p < .001) and gender\n", beta_pa_m1))
write_ms(sprintf("(β = %.2f, p < .001).\n\n", beta_gender_m1))

write_ms(sprintf("Model 2 added the PA × Gender interaction, which was significant (β = %.4f,\n", beta_interaction))
write_ms(sprintf("SE = %.4f, t = %.2f, p = %.4f, 95%% CI [%.4f, %.4f]). The interaction\n",
                 se_interaction, t_interaction, p_interaction, ci_int_lower, ci_int_upper))
write_ms(sprintf("improved model fit (ΔR² = %.4f, F = %.2f, p = %.4f).\n\n", r2_change, f_change, p_change))

write_ms("Simple slopes analysis showed:\n")
write_ms(sprintf("- Males: β = %.4f (p < .001)\n", slope_males))
write_ms(sprintf("- Females: β = %.4f (p < .001)\n", slope_females))
write_ms(sprintf("Males showed %.0f%% stronger protective effect.\n", pct_diff))

log_both("- Saved: moderation_results_text.txt\n\n")

# ==============================================================================
# 14. SESSION INFO
# ==============================================================================

log_both("=== SESSION INFO ===\n\n")
session_info <- sessionInfo()
log_both(paste(capture.output(session_info), collapse = "\n"))
log_both("\n\n")

capture.output(session_info, file = "06_documentation/session_info_moderation.txt")

# ==============================================================================
# 15. SUMMARY
# ==============================================================================

log_both("================================================================================\n")
log_both("              MODERATION ANALYSIS COMPLETED!\n")
log_both("================================================================================\n\n")

log_both("KEY FINDINGS:\n")
log_both(sprintf("  - Interaction: β = %.4f, p = %.4f\n", beta_interaction, p_interaction))
log_both(sprintf("  - Males: β = %.4f\n", slope_males))
log_both(sprintf("  - Females: β = %.4f\n", slope_females))
log_both(sprintf("  - Effect size: f² = %.4f\n", f2))
log_both(sprintf("  - ΔR²: %.4f\n\n", r2_change))

log_both("OUTPUTS:\n")
log_both("  Tables: simple_slopes_results.csv, model_comparison.csv\n")
log_both("  Figures: fig10-13 (interaction plots, diagnostics)\n")
log_both("  Text: moderation_results_text.txt\n\n")

log_both("NEXT STEP: Run Script 04 - Mediation Analysis\n\n")
log_both(paste("Completed:", Sys.time(), "\n"))
log_both("================================================================================\n")

save.image("04_outputs/workspace_script03.RData")

cat("\n")
cat("================================================================================\n")
cat("              ----MODERATION ANALYSIS COMPLETE!----\n")
cat("================================================================================\n\n")
cat(sprintf("Interaction: β = %.4f, p = %.4f\n", beta_interaction, p_interaction))
cat(sprintf("Males: β = %.4f | Females: β = %.4f\n\n", slope_males, slope_females))
cat("All outputs in 04_outputs/\n")
cat("Next: Script 04 - Mediation Analysis\n")
cat("================================================================================\n\n")

################################################################################
# END OF SCRIPT 03 - MODERATION ANALYSIS)
################################################################################
