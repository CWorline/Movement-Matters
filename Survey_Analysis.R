
# ============================================================
# MOVEMENT MATTERS
# 2024 Behavioral Risk Factor Surveillance System (BRFSS)
# Survey-weighted analysis of physical inactivity and obesity
# ============================================================


# Step 1: Load packages and cleaned data ----------------------

library(dplyr)
library(survey)

# Load data created by Data_Cleaning.R
survey_population <- readRDS(
  "data/brfss_survey_population.rds"
)

analysis_data <- readRDS(
  "data/brfss_analysis.rds"
)

# Verify sample sizes
stopifnot(
  nrow(survey_population) == 450353,
  nrow(analysis_data) == 406723
)

# Create output directory
dir.create("results", showWarnings = FALSE)


# Step 2: Examine survey sampling structure -------------------

# Count respondents, strata, and stratum-PSU combinations
design_check <- data.frame(
  respondents = nrow(survey_population),
  strata = n_distinct(survey_population$`_STSTR`),
  unique_psu = n_distinct(survey_population$`_PSU`),
  stratum_psu_pairs = nrow(
    distinct(survey_population, `_STSTR`, `_PSU`)
  )
)

print(design_check)

# Count strata containing only one respondent
stratum_sizes <- survey_population %>%
  count(`_STSTR`, name = "respondents")

lonely_strata_n <- sum(stratum_sizes$respondents == 1)

print(
  data.frame(
    strata_with_one_respondent = lonely_strata_n
  )
)

# Check whether each stratum-PSU combination is unique
psu_pairs_unique <- (
  design_check$stratum_psu_pairs ==
    design_check$respondents
)

print(
  data.frame(
    unique_stratum_psu_per_respondent = psu_pairs_unique
  )
)

# This simplified design assumes each respondent is a
# distinct sampling unit within the supplied strata.
# Stop if the observed PSU structure differs.
stopifnot(psu_pairs_unique)


# Step 3: Construct survey design ------------------------------

# Adjust variance estimates for strata containing one PSU
options(
  survey.lonely.psu = "adjust",
  survey.adjust.domain.lonely = TRUE
)

# Build the design before excluding incomplete observations
brfss_design_full <- svydesign(
  ids = ~1,
  strata = ~`_STSTR`,
  weights = ~`_LLCPWT`,
  data = survey_population
)

# Restrict to complete cases using a survey-domain subset
brfss_design <- subset(
  brfss_design_full,
  !is.na(inactivity) &
    !is.na(obesity) &
    !is.na(age_group) &
    !is.na(sex) &
    is.finite(`_LLCPWT`) &
    `_LLCPWT` > 0
)

# Confirm final analysis sample
stopifnot(
  nrow(brfss_design$variables) == 406723
)

# Save design metadata for Methods documentation
survey_design_info <- list(
  dataset = "2024 BRFSS",
  geographic_sample = nrow(survey_population),
  analysis_sample = nrow(brfss_design$variables),
  weight = "_LLCPWT",
  strata = "_STSTR",
  psu = "_PSU",
  analysis_ids = "~1",
  unique_psu_pairs = psu_pairs_unique,
  lonely_psu = getOption("survey.lonely.psu"),
  note = paste(
    "Stratified respondent-level approximation.",
    "Final variance specification requires",
    "methodological confirmation."
  )
)

saveRDS(
  survey_design_info,
  "results/survey_design_info.rds"
)


# Step 4: Overall survey-weighted prevalence ------------------

# Estimate prevalence and 95% confidence intervals
overall_estimates <- svymean(
  ~inactivity + obesity,
  design = brfss_design,
  na.rm = TRUE
)

overall_ci <- confint(overall_estimates)

overall_prevalence <- data.frame(
  outcome = c(
    "Physical inactivity",
    "Obesity"
  ),
  prevalence = as.numeric(coef(overall_estimates)),
  standard_error = as.numeric(SE(overall_estimates)),
  ci_lower = overall_ci[, 1],
  ci_upper = overall_ci[, 2],
  row.names = NULL
)

# Express prevalence and intervals as percentages
overall_prevalence <- overall_prevalence %>%
  mutate(
    across(
      c(prevalence, standard_error, ci_lower, ci_upper),
      ~ .x * 100
    )
  )

print(overall_prevalence)

saveRDS(
  overall_prevalence,
  "results/overall_prevalence.rds"
)


# Step 5: Obesity prevalence by demographic groups ------------

# Obesity by physical activity status
obesity_by_activity <- svyby(
  ~obesity,
  ~activity_status,
  design = brfss_design,
  FUN = svymean,
  na.rm = TRUE,
  vartype = "ci",
  keep.names = FALSE
)

# Obesity by age group and activity status
obesity_by_age_activity <- svyby(
  ~obesity,
  ~age_group + activity_status,
  design = brfss_design,
  FUN = svymean,
  na.rm = TRUE,
  vartype = "ci",
  keep.names = FALSE
)

# Obesity by sex and activity status
obesity_by_sex_activity <- svyby(
  ~obesity,
  ~sex + activity_status,
  design = brfss_design,
  FUN = svymean,
  na.rm = TRUE,
  vartype = "ci",
  keep.names = FALSE
)

# Format results as percentages for reporting
format_prevalence <- function(x) {
  as.data.frame(x) %>%
    mutate(
      across(
        c(obesity, ci_l, ci_u),
        ~ .x * 100
      )
    )
}

activity_results <- format_prevalence(
  obesity_by_activity
)

age_activity_results <- format_prevalence(
  obesity_by_age_activity
)

sex_activity_results <- format_prevalence(
  obesity_by_sex_activity
)

print(activity_results)
print(age_activity_results)
print(sex_activity_results)

# Save tables for the website
saveRDS(
  activity_results,
  "results/obesity_by_activity_final.rds"
)

saveRDS(
  age_activity_results,
  "results/obesity_by_age_activity_final.rds"
)

saveRDS(
  sex_activity_results,
  "results/obesity_by_sex_activity_final.rds"
)


# Step 6: Adjusted survey-weighted logistic regression --------

# Estimate association adjusting for age and sex
obesity_model <- svyglm(
  obesity ~ inactivity + age_group + sex,
  design = brfss_design,
  family = quasibinomial()
)

# Function to calculate odds ratios and Wald 95% CIs
extract_odds_ratios <- function(model) {
  
  estimates <- coef(model)
  standard_errors <- sqrt(diag(vcov(model)))
  
  data.frame(
    variable = names(estimates),
    odds_ratio = exp(estimates),
    ci_lower = exp(estimates - 1.96 * standard_errors),
    ci_upper = exp(estimates + 1.96 * standard_errors),
    p_value = summary(model)$coefficients[, 4],
    row.names = NULL
  )
}

adjusted_results <- extract_odds_ratios(
  obesity_model
)

print(adjusted_results)

saveRDS(
  adjusted_results,
  "results/obesity_adjusted_results.rds"
)

saveRDS(
  obesity_model,
  "results/obesity_adjusted_model.rds"
)


# Step 7: Test inactivity-by-sex interaction -------------------

sex_interaction_model <- svyglm(
  obesity ~ inactivity * sex + age_group,
  design = brfss_design,
  family = quasibinomial()
)

sex_interaction_test <- regTermTest(
  sex_interaction_model,
  ~inactivity:sex
)

sex_interaction_results <- extract_odds_ratios(
  sex_interaction_model
)

print(sex_interaction_results)
print(sex_interaction_test)

saveRDS(
  sex_interaction_results,
  "results/obesity_sex_interaction_results.rds"
)

saveRDS(
  sex_interaction_test,
  "results/obesity_sex_interaction_test.rds"
)

saveRDS(
  sex_interaction_model,
  "results/obesity_sex_interaction_model.rds"
)


# Step 8: Test inactivity-by-age interaction -------------------

age_interaction_model <- svyglm(
  obesity ~ inactivity * age_group + sex,
  design = brfss_design,
  family = quasibinomial()
)

age_interaction_test <- regTermTest(
  age_interaction_model,
  ~inactivity:age_group
)

print(age_interaction_test)

# Calculate inactivity odds ratios within each age group
beta <- coef(age_interaction_model)
V <- vcov(age_interaction_model)

age_levels <- levels(
  brfss_design$variables$age_group
)

age_specific_results <- do.call(
  rbind,
  lapply(age_levels, function(age) {
    
    # Linear contrast for inactivity in this age group
    L <- setNames(
      rep(0, length(beta)),
      names(beta)
    )
    
    L["inactivity"] <- 1
    
    interaction_term <- paste0(
      "inactivity:age_group",
      age
    )
    
    if (interaction_term %in% names(beta)) {
      L[interaction_term] <- 1
    }
    
    estimate <- sum(L * beta)
    
    se <- sqrt(
      as.numeric(t(L) %*% V %*% L)
    )
    
    data.frame(
      age_group = age,
      odds_ratio = exp(estimate),
      ci_lower = exp(estimate - 1.96 * se),
      ci_upper = exp(estimate + 1.96 * se)
    )
  })
)

print(age_specific_results)

saveRDS(
  age_specific_results,
  "results/obesity_age_specific_odds_ratios.rds"
)

saveRDS(
  age_interaction_test,
  "results/obesity_age_interaction_test.rds"
)

saveRDS(
  age_interaction_model,
  "results/obesity_age_interaction_model.rds"
)


# Step 9: Verify saved analysis results ------------------------

required_files <- c(
  "overall_prevalence.rds",
  "obesity_by_activity_final.rds",
  "obesity_by_age_activity_final.rds",
  "obesity_by_sex_activity_final.rds",
  "obesity_adjusted_results.rds",
  "obesity_sex_interaction_results.rds",
  "obesity_age_specific_odds_ratios.rds",
  "survey_design_info.rds"
)

stopifnot(
  all(
    file.exists(
      file.path("results", required_files)
    )
  )
)

print(required_files)

message(
  "Survey analysis completed successfully."
)


# Step 10: Review survey-analysis warnings

# Display the first 30 warning messages
head(warnings(), 30)

# Confirm survey variance settings
getOption("survey.lonely.psu")
getOption("survey.adjust.domain.lonely")

# Confirm survey design degrees of freedom
degf(brfss_design)

# Check the current survey design class
class(brfss_design)
