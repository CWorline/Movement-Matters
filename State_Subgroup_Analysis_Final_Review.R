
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
# IMPORTANT: Precision screens are exploratory; validate against
# CDC BRFSS guidance and review single-PSU variance handling.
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
  "_STATE", "_STSTR", "_PSU", "_LLCPWT",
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

# Step 5A: Audit complete-case exclusions and PSU structure ----

missingness_by_state <- population %>%
  mutate(complete_case = !is.na(inactivity) & !is.na(obesity) &
           !is.na(age_label) & !is.na(sex_label) &
           !is.na(state_fips) & is.finite(`_LLCPWT`) &
           `_LLCPWT` > 0) %>%
  group_by(state_fips) %>%
  summarise(total_n = n(), included_n = sum(complete_case),
            excluded_n = total_n - included_n,
            excluded_percent = 100 * excluded_n / total_n,
            .groups = "drop") %>%
  left_join(state_lookup, by = "state_fips") %>%
  arrange(desc(excluded_percent))

write.csv(missingness_by_state,
          "results/missingness_by_state.csv", row.names = FALSE)

psu_structure <- design$variables %>%
  distinct(`_STSTR`, `_PSU`) %>%
  count(`_STSTR`, name = "n_psu")

cat("Analysis strata:", nrow(psu_structure), "\n")
cat("Single-PSU analysis strata:", sum(psu_structure$n_psu == 1), "\n")
cat("Excluded respondents:", nrow(population) - nrow(design$variables), "\n")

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
      ci_upper = ci_u * 100,
      se_percent = (ci_u - ci_l) * 100 / (2 * qnorm(0.975))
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

message("Calculating obesity subgroup estimates...")

state_obesity <- bind_rows(
  compute_obesity(
    design, "All ages", "All sexes"
  ),
  compute_obesity(
    design, "Age", "All sexes"
  ),
  compute_obesity(
    design, "All ages", "Sex"
  ),
  compute_obesity(
    design, "Age", "Sex"
  )
) %>%
  left_join(
    state_lookup,
    by = "state_fips"
  )


# Step 8: Screen subgroup estimates ---------------------------
# Fewer than 30 respondents in an activity group:
# do not display the estimate in the dashboard.
#
# This threshold is a screening rule, not proof that
# larger subgroups are statistically reliable.

# Exploratory reliability screens, not official CDC suppression rules.
# RSE = standard error / estimated proportion.
min_n <- 30L
max_rse <- 0.30
max_ci_width_pp <- 20

state_obesity <- state_obesity %>%
  mutate(
    available =
      !is.na(n) &
      n >= min_n &
      is.finite(prevalence) &
      is.finite(ci_lower) &
      is.finite(ci_upper) &
      is.finite(se_percent) &
      prevalence > 0 &
      (se_percent / prevalence) <= max_rse &
      (ci_upper - ci_lower) <= max_ci_width_pp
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
      ci_upper = ci_u * 100,
      se_percent = (ci_u - ci_l) * 100 / (2 * qnorm(0.975))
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
      inactivity_upper = ci_u * 100,
      se_percent = (ci_u - ci_l) * 100 / (2 * qnorm(0.975))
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
        is.finite(inactivity_upper) &
        is.finite(se_percent) &
        inactivity_percent > 0 &
        (se_percent / inactivity_percent) <= max_rse &
        (inactivity_upper - inactivity_lower) <= max_ci_width_pp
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
      inactivity_upper = ci_u * 100,
      se_percent = (ci_u - ci_l) * 100 / (2 * qnorm(0.975))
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
  min_n = min_n,
  precision_rule = list(max_rse = max_rse,
                        max_ci_width_pp = max_ci_width_pp)
)

# Back up the previously working dashboard data before overwriting.
if (file.exists("results/state_dashboard_v2.rds")) {
  file.copy("results/state_dashboard_v2.rds",
            "results/state_dashboard_v2_backup.rds",
            overwrite = TRUE)
}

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

print(state_inactivity %>% count(available))
message("Subgroup analysis completed. Review subgroup suppression and warnings before publishing.")
