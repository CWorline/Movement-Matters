# Movement Matters: 2024 BRFSS
# Survey-weighted descriptive analysis

# Step 1: Set up survey design before complete-case filtering

library(dplyr)
library(survey)

# Handle strata with only one PSU
options(survey.lonely.psu = "adjust")
options(survey.adjust.domain.lonely = TRUE)

# Construct survey design using geographically restricted data
brfss_design_full <- svydesign(
  ids = ~`_PSU`,
  strata = ~`_STSTR`,
  weights = ~`_LLCPWT`,
  data = brfss_us,
  nest = TRUE
)

# Restrict to respondents with valid analysis variables
brfss_design <- subset(
  brfss_design_full,
  !is.na(inactivity) &
    !is.na(obesity) &
    !is.na(age_group) &
    !is.na(sex) &
    `_LLCPWT` > 0
)

# Step 1B: Create a smaller dataset for faster analysis

brfss_small <- brfss_us %>%
  select(
    inactivity,
    obesity,
    age_group,
    sex,
    `_LLCPWT`,
    `_STSTR`,
    `_PSU`
  ) %>%
  mutate(
    age_group = factor(
      age_group,
      levels = 1:6,
      labels = c("18–24", "25–34", "35–44",
                 "45–54", "55–64", "65+")
    )
  )

# Create survey design using fewer columns
brfss_design_small <- svydesign(
  ids = ~`_PSU`,
  strata = ~`_STSTR`,
  weights = ~`_LLCPWT`,
  data = brfss_small,
  nest = TRUE
)

# Apply complete-case restrictions
brfss_design_small <- subset(
  brfss_design_small,
  !is.na(inactivity) &
    !is.na(obesity) &
    !is.na(age_group) &
    !is.na(sex) &
    `_LLCPWT` > 0
)

# Add activity labels
brfss_design_small <- update(
  brfss_design_small,
  activity_status = factor(
    inactivity,
    levels = c(0, 1),
    labels = c("Physically active", "Physically inactive")
  )
)

# Check the number of respondents
nrow(brfss_design_small$variables)

# Step 2: Check for strata containing only one PSU
# ADD THE NEW CODE HERE

psu_check <- brfss_analysis %>%
  group_by(`_STSTR`) %>%
  summarise(
    n_psu = n_distinct(`_PSU`),
    n_respondents = n(),
    .groups = "drop"
  )

# Identify strata with only one PSU
lonely_strata <- psu_check %>%
  filter(n_psu == 1)

# Display affected strata
print(lonely_strata)

# Count affected strata
nrow(lonely_strata)

# Step 2B: Compare PSU structure before and after filtering

# Check geographically restricted data before complete-case exclusions
psu_check_full <- brfss_us %>%
  group_by(`_STSTR`) %>%
  summarise(
    n_psu = n_distinct(`_PSU`),
    n_respondents = n(),
    .groups = "drop"
  )

# Count lonely strata before complete-case filtering
sum(psu_check_full$n_psu == 1)

# Count lonely strata after complete-case filtering
sum(psu_check$n_psu == 1)

# Inspect the PSU identifiers in the first affected stratum
brfss_us %>%
  filter(`_STSTR` == 22049) %>%
  count(`_PSU`)

# Step 3: Survey-weighted physical inactivity prevalence
# We'll return to this after investigating the error

svymean(
  ~inactivity,
  design = brfss_design,
  na.rm = TRUE
)


# Step 4: Survey-weighted obesity prevalence

svymean(
  ~obesity,
  design = brfss_design,
  na.rm = TRUE
)

# Step 5: Examine survey calculation warnings

warnings()

# Step 6: Check the structure of BRFSS survey design variables

# Number of unique PSUs
n_distinct(brfss_us$`_PSU`)

# Number of unique strata
n_distinct(brfss_us$`_STSTR`)

# Number of respondents per PSU
psu_sizes <- brfss_us %>%
  count(`_PSU`, name = "n_respondents")

# Summarize PSU sizes
summary(psu_sizes$n_respondents)

# Count PSUs containing only one respondent
sum(psu_sizes$n_respondents == 1)

# Step 7: Compare obesity prevalence by physical activity

# Create readable physical activity categories
brfss_design <- update(
  brfss_design,
  activity_status = factor(
    inactivity,
    levels = c(0, 1),
    labels = c("Physically active", "Physically inactive")
  )
)

# Calculate survey-weighted obesity prevalence by activity status
obesity_by_activity <- svyby(
  ~obesity,
  ~activity_status,
  design = brfss_design,
  FUN = svymean,
  na.rm = TRUE,
  vartype = "ci"
)

# Display results
print(obesity_by_activity)

# Step 8: Survey-weighted obesity prevalence by age and activity

# Calculate obesity prevalence for each age and activity group
obesity_by_age_activity <- svyby(
  ~obesity,
  ~age_group + activity_status,
  design = brfss_design,
  FUN = svymean,
  na.rm = TRUE,
  vartype = "ci"
)

# Display results
print(obesity_by_age_activity)

# Step 9: Validate the optimized survey design

# Calculate obesity prevalence using the smaller survey design
time_small <- system.time({
  
  obesity_small <- svymean(
    ~obesity,
    design = brfss_design_small,
    na.rm = TRUE
  )
  
})

# Display results
print(obesity_small)

# Display computation time
print(time_small)

# Compare with the original obesity estimate
all.equal(
  as.numeric(coef(obesity_small)),
  0.33079,
  tolerance = 0.00001
)

# Step 10: Obesity prevalence by sex and physical activity

# Measure computation time
time_sex_analysis <- system.time({
  
  obesity_by_sex_activity <- svyby(
    ~obesity,
    ~sex + activity_status,
    design = brfss_design_small,
    FUN = svymean,
    na.rm = TRUE,
    vartype = "ci"
  )
  
})

# Display computation time
print(time_sex_analysis)

# Display results
print(obesity_by_sex_activity)

# Save results for future visualizations
saveRDS(
  obesity_by_sex_activity,
  file = "obesity_by_sex_activity.rds"
)

# Check whether Step 10 completed

exists("obesity_by_sex_activity")
exists("time_sex_analysis")

# Display Step 10 results

print(obesity_by_sex_activity)

# Display computation time
print(time_sex_analysis)


# Step 11: Save completed survey analysis results

# Create a folder for analysis outputs
dir.create("results", showWarnings = FALSE)

# Save completed survey-weighted estimates
saveRDS(
  obesity_by_activity,
  "results/obesity_by_activity.rds"
)

saveRDS(
  obesity_by_age_activity,
  "results/obesity_by_age_activity.rds"
)

saveRDS(
  obesity_by_sex_activity,
  "results/obesity_by_sex_activity.rds"
)

# Confirm that the files were saved
list.files("results")

# Step 12: Diagnose survey analysis performance

# Check the size of the optimized survey design
format(
  object.size(brfss_design_small),
  units = "MB"
)

# Check the number of survey strata
length(unique(brfss_design_small$variables$`_STSTR`))

# Check the number of unique PSUs
length(unique(brfss_design_small$variables$`_PSU`))

# Check the survey design's lonely-PSU setting
getOption("survey.lonely.psu")

# Step 13: Test a faster approach to survey-weighted summaries

# Use the existing optimized survey design
# Calculate weighted obesity prevalence by sex

time_test <- system.time({
  
  obesity_sex_test <- svymean(
    ~obesity,
    design = brfss_design_small,
    na.rm = TRUE
  )
  
})

# Display computation time
print(time_test)

# Display results
print(obesity_sex_test)

# Step 14: Inspect survey design structure

library(dplyr)

# Extract the variables from the existing survey design
design_vars <- brfss_design_small$variables

# Count observations
nrow(design_vars)

# Count unique strata
n_distinct(design_vars$`_STSTR`)

# Count unique PSU identifiers
n_distinct(design_vars$`_PSU`)

# Count distinct stratum-PSU combinations
design_vars %>%
  distinct(`_STSTR`, `_PSU`) %>%
  nrow()

# Check whether PSU identifiers appear in multiple strata
design_vars %>%
  distinct(`_STSTR`, `_PSU`) %>%
  count(`_PSU`) %>%
  summarise(
    psus_in_multiple_strata = sum(n > 1),
    maximum_strata_per_psu = max(n)
  )

# Check whether the survey design uses nested PSU identifiers
brfss_design_small$nest

# Step 15: Verify survey design configuration

# Display the survey design summary
summary(brfss_design_small)

# Inspect the survey design class
class(brfss_design_small)

# Inspect the first six PSU identifiers used by the design
head(brfss_design_small$cluster)

# Inspect the first six strata identifiers
head(brfss_design_small$strata)

# Compare raw and design-level PSU identifiers
head(
  data.frame(
    raw_psu = design_vars$`_PSU`,
    design_psu = brfss_design_small$cluster[, 1]
  )
)


# Step 16: Verify raw BRFSS PSU identifiers

# Display raw PSU values without scientific notation
print(
  head(design_vars$`_PSU`, 10),
  digits = 15
)

# Display the number of respondents per raw PSU
psu_counts <- design_vars %>%
  count(`_PSU`, name = "respondents")

summary(psu_counts$respondents)

# Check the number of respondents per stratum-PSU combination
stratum_psu_counts <- design_vars %>%
  count(`_STSTR`, `_PSU`, name = "respondents")

summary(stratum_psu_counts$respondents)

# Count combinations with more than one respondent
sum(stratum_psu_counts$respondents > 1)

# Check how the PSU variable is stored
class(design_vars$`_PSU`)

# Step 17: Compare original and cleaned BRFSS identifiers

# Confirm the original dataset is available
exists("brfss_raw")

# Check original PSU identifiers
if (exists("brfss_raw")) {
  
  cat("Original dataset respondents:",
      nrow(brfss_raw), "\n")
  
  cat("Original unique PSUs:",
      dplyr::n_distinct(brfss_raw$`_PSU`), "\n")
  
  cat("Original unique strata:",
      dplyr::n_distinct(brfss_raw$`_STSTR`), "\n")
  
  # Count respondents per stratum-PSU combination
  original_psu_counts <- brfss_raw %>%
    count(`_STSTR`, `_PSU`, name = "respondents")
  
  print(summary(original_psu_counts$respondents))
  
  cat("Original combinations with multiple respondents:",
      sum(original_psu_counts$respondents > 1),
      "\n")
}


# Step 18: Compare weighted point-estimate performance

# This benchmark calculates only the weighted mean.
# It does NOT calculate a survey-design standard error.

time_weighted_mean <- system.time({
  
  weighted_obesity <- weighted.mean(
    x = design_vars$obesity,
    w = design_vars$`_LLCPWT`,
    na.rm = TRUE
  )
  
})

print(time_weighted_mean)
print(weighted_obesity)

# Compare with the previously calculated survey estimate
print(coef(obesity_sex_test))


# Step 19: Check survey package performance settings

# Check survey package version
packageVersion("survey")

# Check current survey performance option
getOption("survey.use_rcpp")

# Check number of available CPU cores
parallel::detectCores()

# Confirm current survey design size
format(
  object.size(brfss_design_small),
  units = "MB"
)


# Step 20: Test simplified survey design

library(survey)

# Create a temporary comparison design
brfss_design_test <- svydesign(
  ids = ~1,
  strata = ~`_STSTR`,
  weights = ~`_LLCPWT`,
  data = design_vars
)

# Benchmark the simplified design
time_design_test <- system.time({
  
  obesity_test <- svymean(
    ~obesity,
    design = brfss_design_test,
    na.rm = TRUE
  )
  
})

# Display results
print(time_design_test)
print(obesity_test)

# Compare with the original survey design
print(obesity_sex_test)

# Compare standard errors
print(SE(obesity_test))
print(SE(obesity_sex_test))


# Step 21: Compare survey design degrees of freedom

# Degrees of freedom for original design
original_df <- degf(brfss_design_small)

# Degrees of freedom for simplified design
simplified_df <- degf(brfss_design_test)

# Display comparison
data.frame(
  design = c("Original", "Simplified"),
  degrees_of_freedom = c(original_df, simplified_df),
  standard_error = c(
    as.numeric(SE(obesity_sex_test)),
    as.numeric(SE(obesity_test))
  )
)

# Compare variance estimates
data.frame(
  design = c("Original", "Simplified"),
  variance = c(
    as.numeric(vcov(obesity_sex_test)),
    as.numeric(vcov(obesity_test))
  )
)


# Step 22: Compare survey designs using identical options

library(survey)

# Use consistent survey variance settings
options(
  survey.lonely.psu = "adjust",
  survey.adjust.domain.lonely = TRUE
)

# Calculate prevalence using the simplified design
time_simplified <- system.time({
  simplified_result <- svymean(
    ~obesity,
    design = brfss_design_test,
    na.rm = TRUE
  )
})

# Calculate prevalence using the original design
# Only run this if you are willing to wait several minutes.
# Otherwise, use the previously saved result.

original_result <- obesity_sex_test

# Compare estimates
comparison <- data.frame(
  design = c("Original", "Simplified"),
  prevalence = c(
    as.numeric(coef(original_result)),
    as.numeric(coef(simplified_result))
  ),
  standard_error = c(
    as.numeric(SE(original_result)),
    as.numeric(SE(simplified_result))
  ),
  degrees_of_freedom = c(
    degf(brfss_design_small),
    degf(brfss_design_test)
  )
)

print(comparison)
print(time_simplified)


# Step 23: Survey-weighted logistic regression
# Provisional analysis using the simplified design

library(survey)

# Confirm variables are coded as expected
table(brfss_design_test$variables$inactivity, useNA = "ifany")
table(brfss_design_test$variables$obesity, useNA = "ifany")
table(brfss_design_test$variables$age_group, useNA = "ifany")
table(brfss_design_test$variables$sex, useNA = "ifany")

# Fit the adjusted logistic regression model
time_logistic <- system.time({
  
  obesity_model <- svyglm(
    obesity ~ inactivity + age_group + sex,
    design = brfss_design_test,
    family = quasibinomial()
  )
  
})

# Display computation time
print(time_logistic)

# Display regression results
summary(obesity_model)

# Calculate adjusted odds ratios and Wald 95% CIs
model_results <- data.frame(
  variable = names(coef(obesity_model)),
  odds_ratio = exp(coef(obesity_model)),
  ci_lower = exp(coef(obesity_model) -
                   1.96 * sqrt(diag(vcov(obesity_model)))),
  ci_upper = exp(coef(obesity_model) +
                   1.96 * sqrt(diag(vcov(obesity_model)))),
  p_value = summary(obesity_model)$coefficients[, 4],
  row.names = NULL
)

print(model_results)

# Save provisional results separately
dir.create("results", showWarnings = FALSE)

saveRDS(
  model_results,
  "results/obesity_logistic_provisional.rds"
)


# Step 24: Test inactivity-by-sex interaction
# Provisional analysis using the simplified design

library(survey)

# Fit the interaction model
time_interaction <- system.time({
  
  obesity_sex_interaction <- svyglm(
    obesity ~ inactivity * sex + age_group,
    design = brfss_design_test,
    family = quasibinomial()
  )
  
})

# Display computation time
print(time_interaction)

# Display interaction model results
summary(obesity_sex_interaction)

# Calculate odds ratios and 95% confidence intervals
interaction_results <- data.frame(
  variable = names(coef(obesity_sex_interaction)),
  odds_ratio = exp(coef(obesity_sex_interaction)),
  ci_lower = exp(
    coef(obesity_sex_interaction) -
      1.96 * sqrt(diag(vcov(obesity_sex_interaction)))
  ),
  ci_upper = exp(
    coef(obesity_sex_interaction) +
      1.96 * sqrt(diag(vcov(obesity_sex_interaction)))
  ),
  p_value = summary(obesity_sex_interaction)$coefficients[, 4],
  row.names = NULL
)

print(interaction_results)

# Test whether the interaction is statistically significant
sex_interaction_test <- regTermTest(
  obesity_sex_interaction,
  ~inactivity:sex
)

print(sex_interaction_test)

# Save provisional results
saveRDS(
  interaction_results,
  "results/obesity_sex_interaction_provisional.rds"
)



# Step 25: Test inactivity-by-age interaction
# Provisional analysis using the simplified design

library(survey)

# Fit the age interaction model
time_age_interaction <- system.time({
  
  obesity_age_interaction <- svyglm(
    obesity ~ inactivity * age_group + sex,
    design = brfss_design_test,
    family = quasibinomial()
  )
  
})

# Display computation time
print(time_age_interaction)

# Display regression results
summary(obesity_age_interaction)

# Test the overall inactivity-by-age interaction
age_interaction_test <- regTermTest(
  obesity_age_interaction,
  ~inactivity:age_group
)

print(age_interaction_test)

# Calculate age-specific inactivity odds ratios
# Including correct SEs for combined coefficients

age_levels <- levels(
  brfss_design_test$variables$age_group
)

beta <- coef(obesity_age_interaction)
V <- vcov(obesity_age_interaction)

age_or_results <- do.call(
  rbind,
  lapply(age_levels, function(age) {
    
    L <- setNames(rep(0, length(beta)), names(beta))
    L["inactivity"] <- 1
    
    interaction_name <- paste0("inactivity:age_group", age)
    
    if (interaction_name %in% names(beta)) {
      L[interaction_name] <- 1
    }
    
    estimate <- sum(L * beta)
    se <- sqrt(as.numeric(t(L) %*% V %*% L))
    
    data.frame(
      age_group = age,
      odds_ratio = exp(estimate),
      ci_lower = exp(estimate - 1.96 * se),
      ci_upper = exp(estimate + 1.96 * se)
    )
  })
)

print(age_or_results)

# Save provisional results
saveRDS(
  age_or_results,
  "results/obesity_age_interaction_provisional.rds"
)


# Step 26: Inspect BRFSS sampling identifiers

# Check the original survey variables
names(brfss_raw)[
  grepl(
    "STSTR|PSU|LLCPWT",
    names(brfss_raw),
    ignore.case = TRUE
  )
]

# Examine the first 10 records
head(
  brfss_raw[
    , c("_STSTR", "_PSU", "_LLCPWT")
  ],
  10
)

# Check whether the raw PSU IDs are unique
length(unique(brfss_raw$`_PSU`))

# Count distinct combinations of strata and PSU
nrow(
  unique(
    brfss_raw[
      , c("_STSTR", "_PSU")
    ]
  )
)

# Compare against total respondents
nrow(brfss_raw)


# Step 27: Save final analysis objects

# Create results directory if needed
dir.create("results", showWarnings = FALSE)

# Save the survey design specification
survey_design_info <- list(
  dataset = "2024 BRFSS",
  sample_size = nrow(design_vars),
  weight = "_LLCPWT",
  strata = "_STSTR",
  psu_representation = "ids = ~1",
  lonely_psu_option = getOption("survey.lonely.psu"),
  domain_lonely_option =
    getOption("survey.adjust.domain.lonely"),
  note = paste(
    "Public-use BRFSS PSU identifiers correspond",
    "to individual respondent records.",
    "Original _PSU-based design retained",
    "for sensitivity comparison."
  )
)

saveRDS(
  survey_design_info,
  "results/survey_design_info.rds"
)

# Save adjusted regression model
saveRDS(
  obesity_model,
  "results/obesity_adjusted_model.rds"
)

# Save sex interaction model
saveRDS(
  obesity_sex_interaction,
  "results/obesity_sex_interaction_model.rds"
)

# Save age interaction model
saveRDS(
  obesity_age_interaction,
  "results/obesity_age_interaction_model.rds"
)

# Confirm saved files
list.files("results")

# Step 28: Prepare obesity prevalence visualization

library(dplyr)
library(plotly)

# Load previously calculated survey results
obesity_activity_plot <- readRDS(
  "results/obesity_by_activity.rds"
)

# Inspect the saved dataset
print(obesity_activity_plot)

# Check variable names and structure
names(obesity_activity_plot)
str(obesity_activity_plot)




