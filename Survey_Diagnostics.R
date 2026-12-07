# Step 10A: Compare survey design specifications

library(survey)

# Use the same lonely-PSU settings
options(
  survey.lonely.psu = "adjust",
  survey.adjust.domain.lonely = TRUE
)

# Original BRFSS PSU-based survey design
brfss_design_psu_full <- svydesign(
  ids = ~`_PSU`,
  strata = ~`_STSTR`,
  weights = ~`_LLCPWT`,
  data = survey_population,
  nest = TRUE
)

# Apply the same complete-case restrictions
brfss_design_psu <- subset(
  brfss_design_psu_full,
  !is.na(inactivity) &
    !is.na(obesity) &
    !is.na(age_group) &
    !is.na(sex) &
    is.finite(`_LLCPWT`) &
    `_LLCPWT` > 0
)

# Compare degrees of freedom
data.frame(
  design = c("Respondent-level", "BRFSS PSU-based"),
  degrees_of_freedom = c(
    degf(brfss_design),
    degf(brfss_design_psu)
  )
)

# Compare survey-weighted obesity prevalence
# This calculation may be slower with the PSU-based design.
time_psu <- system.time({
  obesity_psu <- svymean(
    ~obesity,
    design = brfss_design_psu,
    na.rm = TRUE
  )
})

# Previously calculated respondent-level estimate
obesity_respondent <- svymean(
  ~obesity,
  design = brfss_design,
  na.rm = TRUE
)

# Compare point estimates and standard errors
design_comparison <- data.frame(
  design = c("Respondent-level", "BRFSS PSU-based"),
  prevalence_percent = c(
    coef(obesity_respondent),
    coef(obesity_psu)
  ) * 100,
  standard_error_percent = c(
    SE(obesity_respondent),
    SE(obesity_psu)
  ) * 100
)

print(design_comparison)
print(time_psu)