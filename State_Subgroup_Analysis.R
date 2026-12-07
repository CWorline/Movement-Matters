
# ============================================================
# MOVEMENT MATTERS
# State-Level Subgroup Analysis
# 2024 BRFSS
#
# Purpose:
# Calculate survey-weighted obesity and physical inactivity
# estimates by state, age group, and sex.
#
# Run this script BEFORE Interactive_Map_V2.R
# ============================================================

# Step 1: Load packages ---------------------------------------

library(dplyr)
library(survey)

options(
  survey.lonely.psu = "adjust",
  survey.adjust.domain.lonely = TRUE
)

dir.create("results", showWarnings = FALSE)


# Step 2: Load cleaned BRFSS data -----------------------------

population <- readRDS(
  "data/brfss_survey_population.rds"
)

required <- c(
  "_STATE", "_STSTR", "_LLCPWT",
  "inactivity", "obesity", "age_group", "sex"
)

stopifnot(all(required %in% names(population)))


# Step 3: Create state lookup ---------------------------------

state_fips_codes <- c(
  1, 2, 4, 5, 6, 8, 9, 10, 12, 13,
  15, 16, 17, 18, 19, 20, 21, 22, 23, 24,
  25, 26, 27, 28, 29, 30, 31, 32, 33, 34,
  35, 36, 37, 38, 39, 40, 41, 42, 44, 45,
  46, 47, 48, 49, 50, 51, 53, 54, 55, 56
)

state_lookup <- data.frame(
  state_fips = state_fips_codes,
  state_name = state.name,
  state_abbreviation = state.abb
)

state_lookup <- bind_rows(
  state_lookup,
  data.frame(
    state_fips = 11L,
    state_name = "District of Columbia",
    state_abbreviation = "DC"
  )
)


# Step 4: Prepare analysis variables --------------------------

age_levels <- c(
  "18–24", "25–34", "35–44",
  "45–54", "55–64", "65+"
)

population <- population %>%
  mutate(
    state_fips = as.integer(as.character(`_STATE`)),
    inactivity = as.numeric(as.character(inactivity)),
    obesity = as.numeric(as.character(obesity)),
    age_label = as.character(age_group),
    sex_label = as.character(sex)
  )

# Handle numeric age categories, if present

if (all(
  na.omit(unique(population$age_label)) %in%
  as.character(1:6)
)) {
  population$age_label <- age_levels[
    as.integer(population$age_label)
  ]
}

# Handle numeric sex categories, if present

if (all(
  na.omit(unique(population$sex_label)) %in%
  c("1", "2")
)) {
  population$sex_label <- c(
    "Male", "Female"
  )[as.integer(population$sex_label)]
}

# Verify variable coding

stopifnot(
  all(na.omit(unique(population$age_label)) %in%
        age_levels),
  all(na.omit(unique(population$sex_label)) %in%
        c("Male", "Female")),
  all(na.omit(unique(population$inactivity)) %in%
        c(0, 1)),
  all(na.omit(unique(population$obesity)) %in%
        c(0, 1))
)



# Step 5: Create survey design -------------------------------

# Use BRFSS primary sampling units, strata, and weights

options(
  survey.lonely.psu = "adjust",
  survey.adjust.domain.lonely = TRUE
)

design_full <- svydesign(
  ids = ~`_PSU`,
  strata = ~`_STSTR`,
  weights = ~`_LLCPWT`,
  data = population,
  nest = TRUE
)

# Restrict to complete cases while retaining survey design
design <- subset(
  design_full,
  !is.na(inactivity) &
    !is.na(obesity) &
    !is.na(age_label) &
    !is.na(sex_label) &
    !is.na(state_fips) &
    is.finite(`_LLCPWT`) &
    `_LLCPWT` > 0
)

cat(
  "Analysis sample:",
  nrow(design$variables),
  "\n"
)

cat(
  "Survey design degrees of freedom:",
  degf(design),
  "\n"
)

stopifnot(
  nrow(design$variables) == 406723
)

# Step 6: Define subgroup calculation -------------------------

compute_obesity <- function(
    d, age_type, sex_type
) {
  
  age_var <- if (age_type == "All ages") {
    rep("All ages", nrow(d$variables))
  } else {
    d$variables$age_label
  }
  
  sex_var <- if (sex_type == "All sexes") {
    rep("All sexes", nrow(d$variables))
  } else {
    d$variables$sex_label
  }
  
  d <- update(
    d,
    age_filter = age_var,
    sex_filter = sex_var,
    activity = ifelse(
      inactivity == 1,
      "Inactive",
      "Active"
    )
  )
  
  counts <- d$variables %>%
    count(
      state_fips,
      age_filter,
      sex_filter,
      activity,
      name = "n"
    )
  
  estimates <- svyby(
    ~obesity,
    ~state_fips + age_filter +
      sex_filter + activity,
    design = d,
    FUN = svymean,
    vartype = "ci",
    na.rm = TRUE,
    keep.names = FALSE,
    drop.empty.groups = TRUE
  )
  
  as.data.frame(estimates) %>%
    transmute(
      state_fips = as.integer(
        as.character(state_fips)
      ),
      age_filter = as.character(age_filter),
      sex_filter = as.character(sex_filter),
      activity = as.character(activity),
      prevalence = obesity * 100,
      ci_lower = ci_l * 100,
      ci_upper = ci_u * 100
    ) %>%
    left_join(
      counts,
      by = c(
        "state_fips",
        "age_filter",
        "sex_filter",
        "activity"
      )
    )
}


# Step 7: Calculate obesity estimates -------------------------

message("Starting obesity subgroup calculations...")

message("1 of 4: All ages, all sexes")

time1 <- system.time({
  obesity_1 <- compute_obesity(
    design, "All ages", "All sexes"
  )
})

print(time1)

message("2 of 4: Age groups, all sexes")

time2 <- system.time({
  obesity_2 <- compute_obesity(
    design, "Age", "All sexes"
  )
})

print(time2)

message("3 of 4: All ages, by sex")

time3 <- system.time({
  obesity_3 <- compute_obesity(
    design, "All ages", "Sex"
  )
})

print(time3)

message("4 of 4: Age groups, by sex")

time4 <- system.time({
  obesity_4 <- compute_obesity(
    design, "Age", "Sex"
  )
})

print(time4)

state_obesity <- bind_rows(
  obesity_1,
  obesity_2,
  obesity_3,
  obesity_4
) %>%
  left_join(
    state_lookup,
    by = "state_fips"
  )

message("Obesity subgroup calculations completed!")


# Step 8: Screen subgroup estimates ---------------------------
# Fewer than 30 respondents in an activity group:
# do not display the estimate in the dashboard.
#
# This threshold is a screening rule, not proof that
# larger subgroups are statistically reliable.

min_n <- 30L

state_obesity <- state_obesity %>%
  mutate(
    available =
      !is.na(n) &
      n >= min_n &
      is.finite(prevalence) &
      is.finite(ci_lower) &
      is.finite(ci_upper)
  )


# Step 9: Calculate all-jurisdiction obesity references -------

compute_obesity_reference <- function(
    d, age_type, sex_type
) {
  
  age_var <- if (age_type == "All ages") {
    rep("All ages", nrow(d$variables))
  } else {
    d$variables$age_label
  }
  
  sex_var <- if (sex_type == "All sexes") {
    rep("All sexes", nrow(d$variables))
  } else {
    d$variables$sex_label
  }
  
  d <- update(
    d,
    age_filter = age_var,
    sex_filter = sex_var,
    activity = ifelse(
      inactivity == 1,
      "Inactive",
      "Active"
    )
  )
  
  counts <- d$variables %>%
    count(
      age_filter,
      sex_filter,
      activity,
      name = "n"
    )
  
  estimates <- svyby(
    ~obesity,
    ~age_filter + sex_filter + activity,
    design = d,
    FUN = svymean,
    vartype = "ci",
    na.rm = TRUE,
    keep.names = FALSE,
    drop.empty.groups = TRUE
  )
  
  as.data.frame(estimates) %>%
    transmute(
      age_filter = as.character(age_filter),
      sex_filter = as.character(sex_filter),
      activity = as.character(activity),
      prevalence = obesity * 100,
      ci_lower = ci_l * 100,
      ci_upper = ci_u * 100
    ) %>%
    left_join(
      counts,
      by = c(
        "age_filter",
        "sex_filter",
        "activity"
      )
    )
}

reference_obesity <- bind_rows(
  compute_obesity_reference(
    design, "All ages", "All sexes"
  ),
  compute_obesity_reference(
    design, "Age", "All sexes"
  ),
  compute_obesity_reference(
    design, "All ages", "Sex"
  ),
  compute_obesity_reference(
    design, "Age", "Sex"
  )
)


# Step 10: Calculate physical inactivity estimates ------------

compute_inactivity <- function(
    d, age_type, sex_type
) {
  
  age_var <- if (age_type == "All ages") {
    rep("All ages", nrow(d$variables))
  } else {
    d$variables$age_label
  }
  
  sex_var <- if (sex_type == "All sexes") {
    rep("All sexes", nrow(d$variables))
  } else {
    d$variables$sex_label
  }
  
  d <- update(
    d,
    age_filter = age_var,
    sex_filter = sex_var
  )
  
  counts <- d$variables %>%
    count(
      state_fips,
      age_filter,
      sex_filter,
      name = "n"
    )
  
  estimates <- svyby(
    ~inactivity,
    ~state_fips + age_filter + sex_filter,
    design = d,
    FUN = svymean,
    vartype = "ci",
    na.rm = TRUE,
    keep.names = FALSE,
    drop.empty.groups = TRUE
  )
  
  as.data.frame(estimates) %>%
    transmute(
      state_fips = as.integer(
        as.character(state_fips)
      ),
      age_filter = as.character(age_filter),
      sex_filter = as.character(sex_filter),
      inactivity_percent = inactivity * 100,
      inactivity_lower = ci_l * 100,
      inactivity_upper = ci_u * 100
    ) %>%
    left_join(
      counts,
      by = c(
        "state_fips",
        "age_filter",
        "sex_filter"
      )
    ) %>%
    mutate(
      available =
        !is.na(n) &
        n >= min_n &
        is.finite(inactivity_percent) &
        is.finite(inactivity_lower) &
        is.finite(inactivity_upper)
    )
}

message("Calculating inactivity subgroup estimates...")

state_inactivity <- bind_rows(
  compute_inactivity(
    design, "All ages", "All sexes"
  ),
  compute_inactivity(
    design, "Age", "All sexes"
  ),
  compute_inactivity(
    design, "All ages", "Sex"
  ),
  compute_inactivity(
    design, "Age", "Sex"
  )
) %>%
  left_join(
    state_lookup,
    by = "state_fips"
  )


# Step 11: Calculate inactivity reference estimates -----------

compute_inactivity_reference <- function(
    d, age_type, sex_type
) {
  
  age_var <- if (age_type == "All ages") {
    rep("All ages", nrow(d$variables))
  } else {
    d$variables$age_label
  }
  
  sex_var <- if (sex_type == "All sexes") {
    rep("All sexes", nrow(d$variables))
  } else {
    d$variables$sex_label
  }
  
  d <- update(
    d,
    age_filter = age_var,
    sex_filter = sex_var
  )
  
  estimates <- svyby(
    ~inactivity,
    ~age_filter + sex_filter,
    design = d,
    FUN = svymean,
    vartype = "ci",
    na.rm = TRUE,
    keep.names = FALSE,
    drop.empty.groups = TRUE
  )
  
  as.data.frame(estimates) %>%
    transmute(
      age_filter = as.character(age_filter),
      sex_filter = as.character(sex_filter),
      inactivity_percent = inactivity * 100,
      inactivity_lower = ci_l * 100,
      inactivity_upper = ci_u * 100
    )
}

reference_inactivity <- bind_rows(
  compute_inactivity_reference(
    design, "All ages", "All sexes"
  ),
  compute_inactivity_reference(
    design, "Age", "All sexes"
  ),
  compute_inactivity_reference(
    design, "All ages", "Sex"
  ),
  compute_inactivity_reference(
    design, "Age", "Sex"
  )
)


# Step 12: Save dashboard results -----------------------------

dashboard_results <- list(
  state_obesity = state_obesity,
  reference_obesity = reference_obesity,
  state_inactivity = state_inactivity,
  reference_inactivity = reference_inactivity,
  min_n = min_n
)

saveRDS(
  dashboard_results,
  "results/state_dashboard_v2.rds"
)

stopifnot(
  file.exists("results/state_dashboard_v2.rds")
)

message(
  "Saved results/state_dashboard_v2.rds"
)

# Inspect California overall estimates

print(
  state_obesity %>%
    filter(
      state_abbreviation == "CA",
      age_filter == "All ages",
      sex_filter == "All sexes"
    )
)

# Check how many subgroup estimates were suppressed

print(
  state_obesity %>%
    count(available)
)

message("Subgroup analysis completed.")

