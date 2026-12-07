
# ============================================================
# MOVEMENT MATTERS
# State-Level Analysis - 2024 BRFSS
# ============================================================

# Step 1: Load packages ---------------------------------------

library(dplyr)
library(survey)

dir.create("results", showWarnings = FALSE)

options(
  survey.lonely.psu = "adjust",
  survey.adjust.domain.lonely = TRUE
)


# Step 2: Load the cleaned survey population ------------------

survey_population <- readRDS(
  "data/brfss_survey_population.rds"
)

stopifnot(
  all(c(
    "_STATE", "_STSTR", "_LLCPWT",
    "inactivity", "obesity",
    "age_group", "sex"
  ) %in% names(survey_population))
)

# Convert state codes to numeric values
survey_population <- survey_population %>%
  mutate(
    state_fips = as.integer(as.character(`_STATE`))
  )

# Confirm jurisdictions represented
print(sort(unique(survey_population$state_fips)))


# Step 3: Create survey design --------------------------------

# Respondent-level design used in the current analysis.
# Variance methodology remains subject to final verification.

state_design_full <- svydesign(
  ids = ~1,
  strata = ~`_STSTR`,
  weights = ~`_LLCPWT`,
  data = survey_population
)

# Match the complete-case sample used in the main analysis
state_design <- subset(
  state_design_full,
  !is.na(inactivity) &
    !is.na(obesity) &
    !is.na(age_group) &
    !is.na(sex) &
    is.finite(`_LLCPWT`) &
    `_LLCPWT` > 0
)

print(nrow(state_design$variables))


# Step 4: Calculate inactivity prevalence by state -----------

state_inactivity <- svyby(
  ~inactivity,
  ~state_fips,
  design = state_design,
  FUN = svymean,
  vartype = "ci",
  na.rm = TRUE,
  keep.names = FALSE
)

state_inactivity <- as.data.frame(state_inactivity) %>%
  transmute(
    state_fips = as.integer(as.character(state_fips)),
    inactivity_percent = inactivity * 100,
    inactivity_ci_lower = ci_l * 100,
    inactivity_ci_upper = ci_u * 100
  )

print(head(state_inactivity))


# Step 5: Calculate obesity prevalence by state --------------

state_obesity <- svyby(
  ~obesity,
  ~state_fips,
  design = state_design,
  FUN = svymean,
  vartype = "ci",
  na.rm = TRUE,
  keep.names = FALSE
)

state_obesity <- as.data.frame(state_obesity) %>%
  transmute(
    state_fips = as.integer(as.character(state_fips)),
    obesity_percent = obesity * 100,
    obesity_ci_lower = ci_l * 100,
    obesity_ci_upper = ci_u * 100
  )

print(head(state_obesity))



# Step 6: Create state-name lookup ----------------------------

# Official state FIPS codes in alphabetical order
state_fips_codes <- c(
  1, 2, 4, 5, 6, 8, 9, 10, 12, 13,
  15, 16, 17, 18, 19, 20, 21, 22, 23, 24,
  25, 26, 27, 28, 29, 30, 31, 32, 33, 34,
  35, 36, 37, 38, 39, 40, 41, 42, 44, 45,
  46, 47, 48, 49, 50, 51, 53, 54, 55, 56
)

# Create state lookup table
state_lookup <- data.frame(
  state_fips = state_fips_codes,
  state_name = state.name,
  state_abbreviation = state.abb
)

# Add Washington, D.C.
state_lookup <- bind_rows(
  state_lookup,
  data.frame(
    state_fips = 11L,
    state_name = "District of Columbia",
    state_abbreviation = "DC"
  )
) %>%
  arrange(state_fips)

# Verify lookup table
print(head(state_lookup, 15))

cat(
  "Total jurisdictions in lookup:",
  nrow(state_lookup), "\n"
)


# Step 7: Combine state-level results -------------------------

state_results <- state_inactivity %>%
  full_join(
    state_obesity,
    by = "state_fips"
  ) %>%
  left_join(
    state_lookup,
    by = "state_fips"
  ) %>%
  arrange(state_name)

# Check for unmapped state codes
unmapped_states <- state_results %>%
  filter(is.na(state_name))

if (nrow(unmapped_states) > 0) {
  print(unmapped_states)
  stop("Some state codes could not be matched.")
}

print(state_results)


# Step 8: Validate results ------------------------------------

stopifnot(
  !anyDuplicated(state_results$state_fips),
  all(is.finite(state_results$inactivity_percent)),
  all(is.finite(state_results$obesity_percent)),
  all(state_results$inactivity_percent >= 0),
  all(state_results$inactivity_percent <= 100),
  all(state_results$obesity_percent >= 0),
  all(state_results$obesity_percent <= 100)
)

# Count included jurisdictions
cat(
  "Jurisdictions with estimates:",
  nrow(state_results), "\n"
)

# Check which of the 50 states are absent
missing_states <- setdiff(
  state.abb,
  state_results$state_abbreviation
)

cat(
  "States not represented:",
  paste(missing_states, collapse = ", "),
  "\n"
)


# Step 9: Save results for the interactive map ----------------

saveRDS(
  state_results,
  "results/state_prevalence.rds"
)

write.csv(
  state_results,
  "results/state_prevalence.csv",
  row.names = FALSE
)

stopifnot(
  file.exists("results/state_prevalence.rds"),
  file.exists("results/state_prevalence.csv")
)

message(
  "State-level analysis completed successfully."
)
