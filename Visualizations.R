
# ============================================================
# MOVEMENT MATTERS
# Interactive Visualizations - 2024 BRFSS
# ============================================================

# Step 1: Load packages ---------------------------------------

library(dplyr)
library(ggplot2)
library(plotly)
library(htmlwidgets)

# Create folder for interactive figures
dir.create("figures", showWarnings = FALSE)

# Consistent colors
active_color <- "#287E9E"
inactive_color <- "#D28A62"

# Consistent figure theme
movement_theme <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 11),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    plot.margin = margin(15, 20, 15, 15)
  )

# Save HTML widgets with their dependency folders
save_figure <- function(plot, filename) {
  htmlwidgets::saveWidget(
    plot,
    file = file.path("figures", filename),
    selfcontained = FALSE
  )
}


# Step 2: Load saved survey analysis results ------------------

activity_data <- readRDS(
  "results/obesity_by_activity_final.rds"
)

age_data <- readRDS(
  "results/obesity_by_age_activity_final.rds"
)

sex_data <- readRDS(
  "results/obesity_by_sex_activity_final.rds"
)

adjusted_data <- readRDS(
  "results/obesity_adjusted_results.rds"
)

age_or_data <- readRDS(
  "results/obesity_age_specific_odds_ratios.rds"
)


# Step 3: Figure 1 - Obesity by physical activity -------------

figure1_data <- activity_data %>%
  mutate(
    hover_text = paste0(
      activity_status,
      "<br>Obesity prevalence: ",
      round(obesity, 2), "%",
      "<br>95% CI: ",
      round(ci_l, 2), "% - ",
      round(ci_u, 2), "%"
    )
  )

figure1 <- ggplot(
  figure1_data,
  aes(
    x = activity_status,
    y = obesity,
    fill = activity_status,
    text = hover_text
  )
) +
  geom_col(width = 0.55) +
  geom_errorbar(
    aes(ymin = ci_l, ymax = ci_u),
    width = 0.15,
    color = "#333333"
  ) +
  scale_fill_manual(
    values = c(
      "Physically active" = active_color,
      "Physically inactive" = inactive_color
    )
  ) +
  scale_y_continuous(
    limits = c(0, 55),
    breaks = seq(0, 50, 10),
    labels = function(x) paste0(x, "%")
  ) +
  labs(
    title = "Obesity Prevalence by Physical Activity",
    subtitle = "Survey-weighted estimates with 95% confidence intervals",
    x = NULL,
    y = "Obesity prevalence",
    fill = NULL
  ) +
  movement_theme +
  theme(legend.position = "none")

figure1_interactive <- ggplotly(
  figure1,
  tooltip = "text"
)

save_figure(
  figure1_interactive,
  "figure1_activity.html"
)


# Step 4: Figure 2 - Obesity by age and activity ---------------

figure2_data <- age_data %>%
  mutate(
    hover_text = paste0(
      "Age: ", age_group,
      "<br>", activity_status,
      "<br>Obesity prevalence: ",
      round(obesity, 2), "%",
      "<br>95% CI: ",
      round(ci_l, 2), "% - ",
      round(ci_u, 2), "%"
    )
  )

figure2 <- ggplot(
  figure2_data,
  aes(
    x = age_group,
    y = obesity,
    color = activity_status,
    group = activity_status,
    text = hover_text
  )
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(ymin = ci_l, ymax = ci_u),
    width = 0.12
  ) +
  scale_color_manual(
    values = c(
      "Physically active" = active_color,
      "Physically inactive" = inactive_color
    )
  ) +
  scale_y_continuous(
    labels = function(x) paste0(x, "%")
  ) +
  labs(
    title = "Obesity Prevalence Across Age Groups",
    subtitle = "Comparison by leisure-time physical activity",
    x = "Age group (years)",
    y = "Obesity prevalence",
    color = "Activity status"
  ) +
  movement_theme

figure2_interactive <- ggplotly(
  figure2,
  tooltip = "text"
)

save_figure(
  figure2_interactive,
  "figure2_age_activity.html"
)


# Step 5: Figure 3 - Obesity by sex and activity ---------------

figure3_data <- sex_data %>%
  mutate(
    hover_text = paste0(
      "Sex: ", sex,
      "<br>", activity_status,
      "<br>Obesity prevalence: ",
      round(obesity, 2), "%",
      "<br>95% CI: ",
      round(ci_l, 2), "% - ",
      round(ci_u, 2), "%"
    )
  )

figure3 <- ggplot(
  figure3_data,
  aes(
    x = sex,
    y = obesity,
    fill = activity_status,
    text = hover_text
  )
) +
  geom_col(
    position = position_dodge(width = 0.75),
    width = 0.65
  ) +
  geom_errorbar(
    aes(ymin = ci_l, ymax = ci_u),
    position = position_dodge(width = 0.75),
    width = 0.15
  ) +
  scale_fill_manual(
    values = c(
      "Physically active" = active_color,
      "Physically inactive" = inactive_color
    )
  ) +
  scale_y_continuous(
    limits = c(0, 55),
    breaks = seq(0, 50, 10),
    labels = function(x) paste0(x, "%")
  ) +
  labs(
    title = "Obesity Prevalence by Sex",
    subtitle = "Survey-weighted comparison by activity status",
    x = "Sex",
    y = "Obesity prevalence",
    fill = "Activity status"
  ) +
  movement_theme

figure3_interactive <- ggplotly(
  figure3,
  tooltip = "text"
)

save_figure(
  figure3_interactive,
  "figure3_sex_activity.html"
)


# Step 6: Figure 4 - Adjusted odds ratios ----------------------

# Display age-specific inactivity associations
# alongside the overall age- and sex-adjusted association

overall_or <- adjusted_data %>%
  filter(variable == "inactivity") %>%
  transmute(
    group = "Overall (adjusted)",
    odds_ratio,
    ci_lower,
    ci_upper
  )

age_or_plot <- age_or_data %>%
  transmute(
    group = paste0("Age ", age_group),
    odds_ratio,
    ci_lower,
    ci_upper
  )

figure4_data <- bind_rows(
  overall_or,
  age_or_plot
) %>%
  mutate(
    group = factor(
      group,
      levels = rev(group)
    ),
    hover_text = paste0(
      group,
      "<br>Odds ratio: ",
      round(odds_ratio, 2),
      "<br>95% CI: ",
      round(ci_lower, 2), " - ",
      round(ci_upper, 2)
    )
  )

figure4 <- ggplot(
  figure4_data,
  aes(
    x = odds_ratio,
    y = group,
    text = hover_text
  )
) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "gray50"
  ) +
  geom_errorbar(
    aes(xmin = ci_lower, xmax = ci_upper),
    orientation = "y",
    width = 0.2,
    color = active_color
  ) +
  geom_point(
    size = 3,
    color = active_color
  ) +
  labs(
    title = "Association Between Inactivity and Obesity",
    subtitle = "Adjusted odds ratios and 95% confidence intervals",
    x = "Odds ratio",
    y = NULL
  ) +
  movement_theme

figure4_interactive <- ggplotly(
  figure4,
  tooltip = "text"
)

save_figure(
  figure4_interactive,
  "figure4_odds_ratios.html"
)


# Step 7: Verify visualization files --------------------------

expected_figures <- c(
  "figure1_activity.html",
  "figure2_age_activity.html",
  "figure3_sex_activity.html",
  "figure4_odds_ratios.html"
)

stopifnot(
  all(
    file.exists(
      file.path("figures", expected_figures)
    )
  )
)

print(file.path("figures", expected_figures))

message(
  "All four interactive visualizations created successfully."
)

