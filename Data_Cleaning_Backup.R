# Movement Matters: 2024 BRFSS
# Step 1: Examine research variables

library(haven)

variables_needed <- c(
  "_TOTINDA",
  "_BMI5CAT",
  "_AGE_G",
  "SEXVAR",
  "_LLCPWT",
  "_STSTR",
  "_PSU"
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


# Step 2: Create analysis variables

library(dplyr)

brfss_clean <- brfss_raw %>%
  mutate(
    inactivity = case_when(
      `_TOTINDA` == 1 ~ 0,
      `_TOTINDA` == 2 ~ 1,
      TRUE ~ NA_real_
    ),
    
    obesity = case_when(
      `_BMI5CAT` %in% c(1, 2, 3) ~ 0,
      `_BMI5CAT` == 4 ~ 1,
      TRUE ~ NA_real_
    ),
    
    age_group = factor(
      `_AGE_G`,
      levels = 1:6
    ),
    
    sex = factor(
      SEXVAR,
      levels = c(1, 2),
      labels = c("Male", "Female")
    )
  )

# Step 3: Examine missing data

analysis_variables <- c(
  "inactivity",
  "obesity",
  "age_group",
  "sex",
  "_LLCPWT",
  "_STSTR",
  "_PSU"
)

missing_summary <- data.frame(
  variable = analysis_variables,
  missing_n = sapply(
    brfss_clean[analysis_variables],
    function(x) sum(is.na(x))
  )
)

missing_summary$missing_percent <-
  round(
    100 * missing_summary$missing_n / nrow(brfss_clean),
    2
  )

print(missing_summary, row.names = FALSE)

# Step 4: Identify complete cases

brfss_analysis <- brfss_clean %>%
  filter(
    !is.na(inactivity),
    !is.na(obesity),
    !is.na(age_group),
    !is.na(sex),
    !is.na(`_LLCPWT`),
    !is.na(`_STSTR`),
    !is.na(`_PSU`),
    `_LLCPWT` > 0
  )

# Compare sample sizes
nrow(brfss_raw)
nrow(brfss_analysis)

# Step 5: Verify sample exclusions

# Missing physical inactivity
missing_inactivity <- sum(is.na(brfss_clean$inactivity))

# Missing obesity classification
missing_obesity <- sum(is.na(brfss_clean$obesity))

# Missing both
missing_both <- sum(
  is.na(brfss_clean$inactivity) &
    is.na(brfss_clean$obesity)
)

# Missing either
missing_either <- sum(
  is.na(brfss_clean$inactivity) |
    is.na(brfss_clean$obesity)
)

# Display exclusion summary
data.frame(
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

# Step 6: Examine geographic coverage

# Check whether the state variable exists
"_STATE" %in% names(brfss_clean)

# Count respondents by state/territory code
state_counts <- as.data.frame(
  table(brfss_clean$`_STATE`)
)

names(state_counts) <- c("state_code", "respondents")

print(state_counts, row.names = FALSE)

# Step 7: Restrict analysis to participating U.S. states and D.C.

brfss_us <- brfss_clean %>%
  filter(!`_STATE` %in% c(66, 72, 78))

# Check number of records after geographic restriction
nrow(brfss_us)

# Create geographically restricted complete-case sample
brfss_analysis <- brfss_us %>%
  filter(
    !is.na(inactivity),
    !is.na(obesity),
    !is.na(age_group),
    !is.na(sex),
    !is.na(`_LLCPWT`),
    !is.na(`_STSTR`),
    !is.na(`_PSU`),
    `_LLCPWT` > 0
  )

# Check final sample size under current criteria
nrow(brfss_analysis)

# Step 8: Label age groups

brfss_analysis <- brfss_analysis %>%
  mutate(
    age_group = factor(
      age_group,
      levels = 1:6,
      labels = c(
        "18–24",
        "25–34",
        "35–44",
        "45–54",
        "55–64",
        "65+"
      )
    )
  )

table(brfss_analysis$age_group)
