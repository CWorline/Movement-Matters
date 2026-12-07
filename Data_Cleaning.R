
# ============================================================
# Movement Matters: 2024 BRFSS
# Data Cleaning
# Research Question:
# What is the relationship between physical inactivity
# and obesity prevalence among U.S. adults?
# ============================================================


# Step 1: Load packages and import dataset

library(haven)
library(dplyr)

# Import original 2024 BRFSS dataset
brfss_raw <- read_xpt(
  "../BFRSS Data/LLCP2024.XPT"
)

# Examine dataset dimensions
dim(brfss_raw)

# Confirm number of respondents
nrow(brfss_raw)


# Step 2: Examine research variables

variables_needed <- c(
  "_STATE",
  "_TOTINDA",
  "_BMI5CAT",
  "_AGE_G",
  "SEXVAR",
  "_LLCPWT",
  "_STSTR",
  "_PSU"
)

# Verify that all variables exist
stopifnot(
  all(variables_needed %in% names(brfss_raw))
)

# Examine variable descriptions
sapply(
  brfss_raw[variables_needed],
  function(x) attr(x, "label")
)

# Examine response distributions
table(brfss_raw$`_TOTINDA`, useNA = "ifany")
table(brfss_raw$`_BMI5CAT`, useNA = "ifany")
table(brfss_raw$`_AGE_G`, useNA = "ifany")
table(brfss_raw$SEXVAR, useNA = "ifany")


# Step 3: Restrict geographic coverage

# Include the 50 U.S. states and Washington, D.C.
# Exclude Guam (66), Puerto Rico (72),
# and the U.S. Virgin Islands (78).

brfss_us <- brfss_raw %>%
  filter(
    !is.na(`_STATE`),
    !`_STATE` %in% c(66, 72, 78)
  )

# Verify geographic restriction
nrow(brfss_us)

# Examine remaining state codes
sort(unique(brfss_us$`_STATE`))

# Confirm geographic coverage in the 2024 BRFSS dataset
# Tennessee (state code 47) is not represented

state_codes <- sort(unique(brfss_us$`_STATE`))

# Display number of participating geographic areas
length(state_codes)

# Verify the observed number of geographic areas
stopifnot(
  length(state_codes) == 50
)

# Confirm excluded territories are absent
stopifnot(
  !any(state_codes %in% c(66, 72, 78))
)

# Step 4: Create analysis variables

brfss_clean <- brfss_us %>%
  mutate(

    # Physical inactivity
    # 0 = physically active
    # 1 = physically inactive

    inactivity = case_when(
      `_TOTINDA` == 1 ~ 0,
      `_TOTINDA` == 2 ~ 1,
      TRUE ~ NA_real_
    ),

    # Obesity classification
    # 0 = not obese
    # 1 = obese

    obesity = case_when(
      `_BMI5CAT` %in% c(1, 2, 3) ~ 0,
      `_BMI5CAT` == 4 ~ 1,
      TRUE ~ NA_real_
    ),

    # Age categories

    age_group = factor(
      `_AGE_G`,
      levels = 1:6,
      labels = c(
        "18–24",
        "25–34",
        "35–44",
        "45–54",
        "55–64",
        "65+"
      )
    ),

    # Sex categories

    sex = factor(
      SEXVAR,
      levels = c(1, 2),
      labels = c("Male", "Female")
    ),

    # Physical activity labels

    activity_status = factor(
      inactivity,
      levels = c(0, 1),
      labels = c(
        "Physically active",
        "Physically inactive"
      )
    )
  )


# Step 5: Examine missing data

analysis_variables <- c(
  "inactivity",
  "obesity",
  "age_group",
  "sex",
  "_LLCPWT",
  "_STSTR",
  "_PSU"
)

# Count missing observations
missing_summary <- data.frame(
  variable = analysis_variables,
  missing_n = sapply(
    brfss_clean[analysis_variables],
    function(x) sum(is.na(x))
  )
)

# Calculate missing percentages
missing_summary$missing_percent <- round(
  100 * missing_summary$missing_n /
    nrow(brfss_clean),
  2
)

# Display missing-data summary
print(
  missing_summary,
  row.names = FALSE
)


# Step 6: Examine missing outcome and exposure data

# Missing physical inactivity
missing_inactivity <- sum(
  is.na(brfss_clean$inactivity)
)

# Missing obesity classification
missing_obesity <- sum(
  is.na(brfss_clean$obesity)
)

# Missing both variables
missing_both <- sum(
  is.na(brfss_clean$inactivity) &
    is.na(brfss_clean$obesity)
)

# Missing either variable
missing_either <- sum(
  is.na(brfss_clean$inactivity) |
    is.na(brfss_clean$obesity)
)

# Display exclusion summary
exclusion_summary <- data.frame(
  category = c(
    "Missing inactivity",
    "Missing obesity",
    "Missing both",
    "Missing either"
  ),
  respondents = c(
    missing_inactivity,
    missing_obesity,
    missing_both,
    missing_either
  )
)

print(
  exclusion_summary,
  row.names = FALSE
)


# Step 7: Create complete-case analysis dataset

brfss_analysis <- brfss_clean %>%
  filter(
    !is.na(inactivity),
    !is.na(obesity),
    !is.na(age_group),
    !is.na(sex),
    !is.na(`_LLCPWT`),
    !is.na(`_STSTR`),
    !is.na(`_PSU`),
    is.finite(`_LLCPWT`),
    `_LLCPWT` > 0
  )

# Compare sample sizes
sample_summary <- data.frame(
  sample = c(
    "Original BRFSS dataset",
    "U.S. states and D.C.",
    "Complete-case analysis"
  ),
  respondents = c(
    nrow(brfss_raw),
    nrow(brfss_us),
    nrow(brfss_analysis)
  )
)

print(
  sample_summary,
  row.names = FALSE
)

# Calculate number excluded after geographic restriction
excluded_n <- nrow(brfss_us) -
  nrow(brfss_analysis)

cat(
  "Respondents excluded due to missing or invalid",
  "analysis values:",
  excluded_n,
  "\n"
)


# Step 8: Validate cleaned variables

# Examine physical inactivity
table(brfss_analysis$inactivity)

# Examine obesity classification
table(brfss_analysis$obesity)

# Examine age groups
table(brfss_analysis$age_group)

# Examine sex categories
table(brfss_analysis$sex)

# Examine physical activity labels
table(brfss_analysis$activity_status)

# Verify binary variables
stopifnot(
  all(brfss_analysis$inactivity %in% c(0, 1)),
  all(brfss_analysis$obesity %in% c(0, 1))
)

# Verify no missing analysis variables
stopifnot(
  all(
    complete.cases(
      brfss_analysis[analysis_variables]
    )
  )
)

# Verify valid survey weights
stopifnot(
  all(is.finite(brfss_analysis$`_LLCPWT`)),
  all(brfss_analysis$`_LLCPWT` > 0)
)


# Step 9: Prepare datasets for survey analysis

# Keep variables needed for statistical analysis
survey_variables <- c(
  "_STATE",
  analysis_variables,
  "activity_status"
)

# Survey population dataset
# Retain respondents before complete-case exclusion
survey_population <- brfss_clean %>%
  select(all_of(survey_variables))

# Complete-case dataset
analysis_data <- brfss_analysis %>%
  select(all_of(survey_variables))

# Verify dataset dimensions
dim(survey_population)
dim(analysis_data)


# Step 10: Save cleaned datasets and summaries

# Create data folder if needed
dir.create(
  "data",
  showWarnings = FALSE
)

# Create results folder if needed
dir.create(
  "results",
  showWarnings = FALSE
)

# Save survey population
saveRDS(
  survey_population,
  "data/brfss_survey_population.rds"
)

# Save complete-case analysis data
saveRDS(
  analysis_data,
  "data/brfss_analysis.rds"
)

# Save missing-data summary
saveRDS(
  missing_summary,
  "results/missing_summary.rds"
)

# Save sample summary
saveRDS(
  sample_summary,
  "results/sample_summary.rds"
)

# Save exclusion summary
saveRDS(
  exclusion_summary,
  "results/exclusion_summary.rds"
)


# Step 11: Verify saved files

# Display saved datasets
list.files("data")

# Confirm required files exist
stopifnot(
  file.exists("data/brfss_survey_population.rds"),
  file.exists("data/brfss_analysis.rds"),
  file.exists("results/missing_summary.rds"),
  file.exists("results/sample_summary.rds"),
  file.exists("results/exclusion_summary.rds")
)

# Confirm saved analysis sample size
nrow(
  readRDS("data/brfss_analysis.rds")
)

cat(
  "Data cleaning completed successfully.\n"
)

