################################################################################
# Script 01: Setup and Data Simulation
# Project: Moderation-Mediation Tutorial with Simulated Data
# Author: Raj Kumar Subedi, Georgia State University
# Date: 2025-10-20
# 
# Purpose: 
# - Create project folder structure
# - Generate realistic simulated NHANES-like survey data
# - Build in KNOWN moderation effect (Gender moderates PA-Depression)
# - Build in KNOWN mediation effect (PA → Sleep → Depression)
# - Full documentation of simulation parameters
# - Reproducible with set seed
#
# WHY SIMULATED DATA?
# After testing real NHANES data, we found null moderation
# effects in the variables of interest. For pedagogical clarity on methods, we use simulated data where relationships
# are known (programmed in such a way that they are known), avoiding confusion while teaching proper techniques.
#
# DESIGN DECISIONS:
# 1. Based on realistic NHANES distributions
# 2. Gender moderates: PA-Depression effect stronger in Males
# 3. Sleep mediates: PA → Sleep → Depression pathway
# 4. Adequate variance in all variables
# 5. N = 5000 (similar to real NHANES analysis sample)
################################################################################

# ==============================================================================
# 1. SETUP
# ==============================================================================

# Clear environment
rm(list = ls())

# Set working directory
setwd("D:/PhD coursework/moderation_mediation_simulated")

# Load required packages
required_packages <- c("tidyverse", "psych", "MASS")

# Install if needed
for(pkg in required_packages) {
  if(!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

# Create output log
log_file <- "04_outputs/logs/01_simulation_log.txt"

# Create folders first
folders <- c(
  "01_simulation_code",
  "02_simulated_data",
  "03_analysis_scripts",
  "04_outputs",
  "04_outputs/tables",
  "04_outputs/figures",
  "04_outputs/logs",
  "05_manuscript",
  "06_documentation"
)

cat("Creating folder structure...\n")
for(folder in folders) {
  if(!dir.exists(folder)) {
    dir.create(folder, recursive = TRUE)
    cat("- Created:", folder, "\n")
  }
}

# Now create log
cat("", file = log_file)

log_both <- function(text) {
  cat(text)
  cat(text, file = log_file, append = TRUE)
}

# Header
log_both("================================================================================\n")
log_both("          DATA SIMULATION FOR MODERATION-MEDIATION TUTORIAL\n")
log_both("================================================================================\n")
log_both(paste("Date:", Sys.time(), "\n"))
log_both(paste("Working Directory:", getwd(), "\n"))
log_both("================================================================================\n\n")

log_both("WHY SIMULATED DATA?\n")
log_both("After testing real NHANES 2017-2018 data, we found:\n")
log_both("  - Age moderation: NULL (p = 0.7226)\n")
log_both("  - Gender moderation: NULL (p = 0.3830)\n")
log_both("  - Sample characteristics: Very healthy, low depression variance\n\n")
log_both("SOLUTION: Use simulated data where relationships are KNOWN.\n")
log_both("This provides clear pedagogy without confusing null results.\n\n")

# ==============================================================================
# 2. SET SIMULATION PARAMETERS
# ==============================================================================

log_both("=== SIMULATION PARAMETERS ===\n\n")

# Set seed for reproducibility
set.seed(2025)
log_both("Random seed: 2025 (for reproducibility)\n\n")

# Sample size
N <- 5000
log_both(sprintf("Sample size: N = %d\n\n", N))

# Population parameters (documented for transparency)
params <- list(
  # Sample size
  N = N,
  
  # Age parameters (18-80 years, realistic distribution)
  age_min = 18,
  age_max = 80,
  age_mean = 49,
  age_sd = 17,
  
  # Gender (50-50 split)
  prop_female = 0.50,
  
  # Physical Activity (moderate-equivalent min/week)
  # More realistic variance than real NHANES
  pa_mean = 1000,  # Lower than real NHANES (was 1600)
  pa_sd = 800,
  pa_min = 0,
  pa_max = 10000,
  
  # Sleep (hours per night)
  sleep_mean = 7,
  sleep_sd = 1.5,
  sleep_min = 3,
  sleep_max = 12,
  
  # Depression (PHQ-9 score, 0-27)
  # More variance than real NHANES for better demonstration
  depression_baseline = 8,  # Higher baseline than real NHANES
  depression_noise_sd = 3.5,
  
  # EFFECT SIZES (these create the relationships)
  # Main effect of PA on Sleep
  beta_PA_sleep = 0.0005,  # More PA → Better sleep
  
  # Main effect of PA on Depression (direct path)
  beta_PA_depression_direct = -0.0008,  # More PA → Less depression
  
  # Effect of Sleep on Depression
  beta_sleep_depression = -0.8,  # Better sleep → Less depression
  
  # Gender main effect (Females have higher depression)
  beta_gender_depression = 2.0,  # Females +2 points higher
  
  # MODERATION: Gender moderates PA-Depression relationship
  # Males: stronger PA effect, Females: weaker PA effect
  beta_PA_depression_male = -0.0012,    # Stronger protective effect
  beta_PA_depression_female = -0.0003,  # Weaker protective effect
  
  # INTERACTION COEFFICIENT
  # (Difference in slopes between males and females)
  beta_interaction = 0.0009  # Female × PA interaction
)

# Save parameters
saveRDS(params, "06_documentation/simulation_parameters.rds")
log_both("Simulation parameters saved: 06_documentation/simulation_parameters.rds\n\n")

# Document parameters in log
log_both("SIMULATION PARAMETERS:\n\n")
log_both(sprintf("Sample Size: N = %d\n", params$N))
log_both(sprintf("Age: Mean = %d, SD = %d, Range = [%d, %d]\n", 
                 params$age_mean, params$age_sd, params$age_min, params$age_max))
log_both(sprintf("Gender: %.0f%% Female\n", params$prop_female * 100))
log_both(sprintf("Physical Activity: Mean = %d min/week, SD = %d\n", 
                 params$pa_mean, params$pa_sd))
log_both(sprintf("Sleep: Mean = %.1f hours, SD = %.1f\n", 
                 params$sleep_mean, params$sleep_sd))
log_both(sprintf("Depression Baseline: %.1f (PHQ-9)\n\n", params$depression_baseline))

log_both("BUILT-IN EFFECTS:\n")
log_both(sprintf("  PA → Sleep: β = %.4f (positive effect)\n", params$beta_PA_sleep))
log_both(sprintf("  PA → Depression (direct): β = %.4f\n", params$beta_PA_depression_direct))
log_both(sprintf("  Sleep → Depression: β = %.2f\n", params$beta_sleep_depression))
log_both(sprintf("  Gender → Depression: β = %.2f (Females higher)\n\n", params$beta_gender_depression))

log_both("MODERATION EFFECT (Gender moderates PA-Depression):\n")
log_both(sprintf("  Males: PA → Depression β = %.4f (stronger)\n", 
                 params$beta_PA_depression_male))
log_both(sprintf("  Females: PA → Depression β = %.4f (weaker)\n", 
                 params$beta_PA_depression_female))
log_both(sprintf("  Interaction coefficient: β = %.4f\n\n", params$beta_interaction))

# ==============================================================================
# 3. GENERATE BASE VARIABLES
# ==============================================================================

log_both("=== GENERATING SIMULATED DATA ===\n\n")

log_both("Step 1: Generating demographic variables...\n")

# Create data frame
sim_data <- data.frame(
  # Participant ID
  ID = 1:N,
  
  # Age (roughly normal, truncated)
  age = round(pmax(params$age_min, 
                   pmin(params$age_max, 
                        rnorm(N, params$age_mean, params$age_sd)))),
  
  # Gender (50-50 split)
  gender = sample(c("Male", "Female"), N, replace = TRUE, 
                  prob = c(1-params$prop_female, params$prop_female))
)

# Create age groups (like real NHANES)
sim_data <- sim_data %>%
  mutate(
    age_group = case_when(
      age >= 18 & age <= 39 ~ "Young Adult (18-39)",
      age >= 40 & age <= 59 ~ "Middle-Aged (40-59)",
      age >= 60 & age <= 80 ~ "Older Adult (60-80)"
    )
  )

log_both("  - Age and Gender generated\n")

# ==============================================================================
# 4. GENERATE PHYSICAL ACTIVITY (INDEPENDENT VARIABLE)
# ==============================================================================

log_both("Step 2: Generating Physical Activity...\n")

# PA with some correlation with age (older = less active)
sim_data <- sim_data %>%
  mutate(
    # PA decreases slightly with age
    pa_base = params$pa_mean - 5 * (age - params$age_mean),
    
    # Add random variation
    pa_temp = pa_base + rnorm(N, 0, params$pa_sd),
    
    # Truncate to realistic bounds
    physical_activity = pmax(params$pa_min, 
                             pmin(params$pa_max, pa_temp)),
    
    # Round to whole minutes
    physical_activity = round(physical_activity)
  ) %>%
  dplyr::select(-pa_base, -pa_temp)

log_both("  - Physical Activity generated (with age correlation)\n")

# ==============================================================================
# 5. GENERATE SLEEP (MEDIATOR)
# ==============================================================================

log_both("Step 3: Generating Sleep (MEDIATOR)...\n")

# Sleep is influenced by PA (mediation pathway)
sim_data <- sim_data %>%
  mutate(
    # Sleep influenced by PA + random noise
    sleep_temp = params$sleep_mean + 
      params$beta_PA_sleep * physical_activity +
      rnorm(N, 0, params$sleep_sd),
    
    # Truncate to realistic bounds
    sleep_hours = pmax(params$sleep_min, 
                       pmin(params$sleep_max, sleep_temp)),
    
    # Round to 1 decimal
    sleep_hours = round(sleep_hours, 1)
  ) %>%
  dplyr::select(-sleep_temp)

log_both("  - Sleep generated (influenced by PA - mediation pathway!)\n")

# ==============================================================================
# 6. GENERATE DEPRESSION (OUTCOME WITH MODERATION & MEDIATION)
# ==============================================================================

log_both("Step 4: Generating Depression (OUTCOME)...\n")
log_both("  Building in MODERATION (Gender × PA) and MEDIATION (via Sleep)...\n")

# Create gender numeric (Male=0, Female=1)
sim_data <- sim_data %>%
  mutate(gender_numeric = ifelse(gender == "Male", 0, 1))

# Depression with moderation and mediation
sim_data <- sim_data %>%
  mutate(
    # Baseline depression
    depression_base = params$depression_baseline,
    
    # Main effect of gender (Females higher)
    depression_gender = params$beta_gender_depression * gender_numeric,
    
    # PA effect (MODERATED by gender)
    # For males (gender_numeric=0): beta_PA_depression_male
    # For females (gender_numeric=1): beta_PA_depression_female
    depression_PA = ifelse(gender == "Male",
                           params$beta_PA_depression_male * physical_activity,
                           params$beta_PA_depression_female * physical_activity),
    
    # Sleep effect (MEDIATOR)
    depression_sleep = params$beta_sleep_depression * sleep_hours,
    
    # Random noise
    depression_noise = rnorm(N, 0, params$depression_noise_sd),
    
    # Combine all components
    depression_temp = depression_base + 
      depression_gender + 
      depression_PA + 
      depression_sleep + 
      depression_noise,
    
    # Truncate to PHQ-9 range (0-27)
    phq9_total = pmax(0, pmin(27, depression_temp)),
    
    # Round to whole numbers
    phq9_total = round(phq9_total)
  ) %>%
  dplyr::select(-depression_base, -depression_gender, -depression_PA, 
                -depression_sleep, -depression_noise, -depression_temp)

log_both("  -- Depression generated with:\n")
log_both("    - MODERATION: Gender × PA interaction\n")
log_both("    - MEDIATION: PA → Sleep → Depression pathway\n\n")

# ==============================================================================
# 7. CREATE CATEGORICAL VARIABLES
# ==============================================================================

log_both("Step 5: Creating categorical variables...\n")

sim_data <- sim_data %>%
  mutate(
    # Depression severity categories
    phq9_category = case_when(
      phq9_total <= 4 ~ "None-Minimal",
      phq9_total <= 9 ~ "Mild",
      phq9_total <= 14 ~ "Moderate",
      phq9_total <= 19 ~ "Moderately Severe",
      phq9_total <= 27 ~ "Severe"
    ),
    phq9_category = factor(phq9_category, 
                           levels = c("None-Minimal", "Mild", "Moderate", 
                                      "Moderately Severe", "Severe")),
    
    # PA categories (based on WHO guidelines)
    pa_category = case_when(
      physical_activity >= 600 ~ "Active",
      physical_activity >= 150 ~ "Insufficiently Active",
      physical_activity < 150 ~ "Inactive"
    ),
    pa_category = factor(pa_category, 
                         levels = c("Inactive", "Insufficiently Active", "Active")),
    
    # Sleep categories
    sleep_category = case_when(
      sleep_hours < 7 ~ "Short (<7h)",
      sleep_hours <= 9 ~ "Normal (7-9h)",
      sleep_hours > 9 ~ "Long (>9h)"
    ),
    sleep_category = factor(sleep_category,
                            levels = c("Short (<7h)", "Normal (7-9h)", "Long (>9h)"))
  )

log_both("  - Categorical variables created\n\n")

# ==============================================================================
# 8. VERIFY BUILT-IN RELATIONSHIPS
# ==============================================================================

log_both("=== VERIFYING BUILT-IN RELATIONSHIPS ===\n\n")

# Overall correlations
cor_overall <- cor(sim_data[, c("age", "physical_activity", "sleep_hours", "phq9_total")])

log_both("Overall Correlations:\n")
log_both(sprintf("  PA ↔ Depression: r = %.3f (should be negative)\n", 
                 cor_overall["physical_activity", "phq9_total"]))
log_both(sprintf("  PA ↔ Sleep: r = %.3f (should be positive)\n", 
                 cor_overall["physical_activity", "sleep_hours"]))
log_both(sprintf("  Sleep ↔ Depression: r = %.3f (should be negative)\n\n", 
                 cor_overall["sleep_hours", "phq9_total"]))

# Check moderation: correlations by gender
cor_by_gender <- sim_data %>%
  group_by(gender) %>%
  summarise(
    n = n(),
    cor_PA_Dep = cor(physical_activity, phq9_total),
    cor_PA_Sleep = cor(physical_activity, sleep_hours),
    cor_Sleep_Dep = cor(sleep_hours, phq9_total)
  )

log_both("Correlations by Gender (checking MODERATION):\n")
for(i in 1:nrow(cor_by_gender)) {
  log_both(sprintf("  %s (n=%d): PA-Depression r = %.3f\n",
                   cor_by_gender$gender[i],
                   cor_by_gender$n[i],
                   cor_by_gender$cor_PA_Dep[i]))
}
log_both("\n")

# Quick interaction test
test_model <- lm(phq9_total ~ physical_activity * gender_numeric, data = sim_data)
interaction_p <- summary(test_model)$coefficients["physical_activity:gender_numeric", "Pr(>|t|)"]

log_both(sprintf("Quick interaction test: p = %.4f\n", interaction_p))
if(interaction_p < 0.05) {
  log_both("  - MODERATION DETECTED! Gender × PA interaction is significant.\n\n")
} else {
  log_both("  * WARNING: Interaction not significant. May need to adjust parameters.\n\n")
}

# ==============================================================================
# 9. DESCRIPTIVE STATISTICS
# ==============================================================================

log_both("=== DESCRIPTIVE STATISTICS ===\n\n")

# Continuous variables
desc_continuous <- sim_data %>%
  dplyr::select(age, physical_activity, sleep_hours, phq9_total) %>%
  psych::describe() %>%
  dplyr::select(n, mean, sd, min, max)

log_both("Continuous Variables:\n")
log_both(capture.output(desc_continuous))
log_both("\n\n")

# Categorical variables
log_both("Gender Distribution:\n")
log_both(capture.output(table(sim_data$gender)))
log_both("\n")
log_both(capture.output(prop.table(table(sim_data$gender))))
log_both("\n\n")

log_both("Age Group Distribution:\n")
log_both(capture.output(table(sim_data$age_group)))
log_both("\n\n")

log_both("Depression Severity:\n")
log_both(capture.output(table(sim_data$phq9_category)))
log_both("\n")
log_both(capture.output(prop.table(table(sim_data$phq9_category))))
log_both("\n\n")

# ==============================================================================
# 10. SAVE SIMULATED DATA
# ==============================================================================

log_both("=== SAVING SIMULATED DATA ===\n\n")

# Select final variables
final_data <- sim_data %>%
  dplyr::select(ID, age, age_group, gender, gender_numeric,
                physical_activity, pa_category,
                sleep_hours, sleep_category,
                phq9_total, phq9_category)

# Save in multiple formats
saveRDS(final_data, "02_simulated_data/simulated_nhanes_data.rds")
log_both("- Saved: 02_simulated_data/simulated_nhanes_data.rds\n")

write.csv(final_data, "02_simulated_data/simulated_nhanes_data.csv", row.names = FALSE)
log_both("- Saved: 02_simulated_data/simulated_nhanes_data.csv\n\n")

# Create data dictionary
data_dict <- data.frame(
  Variable = names(final_data),
  Description = c(
    "Participant ID (1 to 5000)",
    "Age in years (18-80)",
    "Age group category",
    "Gender (Male/Female)",
    "Gender numeric (0=Male, 1=Female)",
    "Physical activity in moderate-equivalent minutes per week",
    "Physical activity category (Inactive/Insufficiently Active/Active)",
    "Sleep duration in hours per night",
    "Sleep category (Short/Normal/Long)",
    "PHQ-9 depression score (0-27)",
    "Depression severity category"
  ),
  Type = c("Numeric", "Numeric", "Factor", "Factor", "Numeric",
           "Numeric", "Factor", "Numeric", "Factor", "Numeric", "Factor"),
  Range_Levels = c("1-5000", "18-80", "3 levels", "2 levels", "0-1",
                   "0-10000", "3 levels", "3-12", "3 levels", "0-27", "5 levels")
)

write.csv(data_dict, "06_documentation/data_dictionary.csv", row.names = FALSE)
log_both("- Saved: 06_documentation/data_dictionary.csv\n\n")

# ==============================================================================
# 11. SESSION INFO
# ==============================================================================

log_both("=== SESSION INFO ===\n\n")
session_info <- sessionInfo()
log_both(paste(capture.output(session_info), collapse = "\n"))
log_both("\n\n")

capture.output(session_info, file = "06_documentation/session_info_simulation.txt")

# ==============================================================================
# 12. COMPLETION
# ==============================================================================

log_both("================================================================================\n")
log_both("              DATA SIMULATION COMPLETED SUCCESSFULLY!\n")
log_both("================================================================================\n\n")

log_both("SIMULATED DATASET CHARACTERISTICS:\n")
log_both(sprintf("  Sample size: N = %d\n", nrow(final_data)))
log_both(sprintf("  Variables: %d\n", ncol(final_data)))
log_both(sprintf("  MODERATION built in: Gender × PA → Depression (p = %.4f)\n", interaction_p))
log_both(sprintf("  MEDIATION built in: PA → Sleep → Depression\n\n"))

log_both("FILES CREATED:\n")
log_both("  - 02_simulated_data/simulated_nhanes_data.rds\n")
log_both("  - 02_simulated_data/simulated_nhanes_data.csv\n")
log_both("  - 06_documentation/simulation_parameters.rds\n")
log_both("  - 06_documentation/data_dictionary.csv\n")
log_both("  - 06_documentation/session_info_simulation.txt\n")
log_both("  - 04_outputs/logs/01_simulation_log.txt (this file)\n\n")

log_both("NEXT STEP:\n")
log_both("  Review the simulation log and descriptive statistics.\n")
log_both("  If satisfied, request Script 02: Descriptive Analysis.\n\n")

log_both(paste("Completed:", Sys.time(), "\n"))
log_both("================================================================================\n")

# Save workspace
save.image("02_simulated_data/workspace_simulation.RData")

cat("\n")
cat("================================================================================\n")
cat("              --- DATA SIMULATION COMPLETED! ---\n")
cat("================================================================================\n\n")
cat(" - REVIEW THESE FILES:\n")
cat("   1. 04_outputs/logs/01_simulation_log.txt (full documentation)\n")
cat("   2. 02_simulated_data/simulated_nhanes_data.csv (the data!)\n")
cat("   3. 06_documentation/data_dictionary.csv (variable reference)\n\n")
cat(sprintf("Sample size: N = %d\n", nrow(final_data)))
cat(sprintf("Built-in moderation: Gender × PA (p = %.4f)\n", interaction_p))
cat("Built-in mediation: PA → Sleep → Depression\n\n")
cat("Explore these files:\n")
cat("   - The simulation log (01_simulation_log.txt)\n")
cat("   - Quick summary of descriptive stats\n\n")
cat("Once we review it gives us idea on how we move to next Script 02: Descriptive Analysis.\n")
cat("================================================================================\n\n")

################################################################################
# END OF SCRIPT 01 - DATA SIMULATION
################################################################################

