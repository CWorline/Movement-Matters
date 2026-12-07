
# ============================================================
# MOVEMENT MATTERS
# Interactive U.S. Map - 2024 BRFSS
# ============================================================

# Step 1: Load packages ---------------------------------------

library(dplyr)
library(plotly)
library(htmlwidgets)
library(htmltools)
library(jsonlite)

dir.create("figures", showWarnings = FALSE)


# Step 2: Load state-level estimates --------------------------

state_data <- readRDS(
  "results/state_prevalence.rds"
)

stopifnot(
  nrow(state_data) == 50,
  !anyDuplicated(state_data$state_abbreviation),
  all(c(
    "state_name", "state_abbreviation",
    "inactivity_percent", "obesity_percent",
    "inactivity_ci_lower", "inactivity_ci_upper",
    "obesity_ci_lower", "obesity_ci_upper"
  ) %in% names(state_data))
)

# Create complete state lookup, including Tennessee
state_lookup <- data.frame(
  state_name = state.name,
  state_abbreviation = state.abb
)

state_lookup <- bind_rows(
  state_lookup,
  data.frame(
    state_name = "District of Columbia",
    state_abbreviation = "DC"
  )
)

map_data <- state_lookup %>%
  left_join(
    state_data,
    by = c("state_name", "state_abbreviation")
  ) %>%
  arrange(state_name)

# Tennessee remains NA because data are unavailable
stopifnot(
  is.na(map_data$obesity_percent[
    map_data$state_abbreviation == "TN"
  ])
)


# Step 3: Prepare data for the interactive controls -----------

map_records <- lapply(
  seq_len(nrow(map_data)),
  function(i) {
    row <- map_data[i, ]
    
    list(
      name = row$state_name,
      abbr = row$state_abbreviation,
      inactivity = row$inactivity_percent,
      inactivityLower = row$inactivity_ci_lower,
      inactivityUpper = row$inactivity_ci_upper,
      obesity = row$obesity_percent,
      obesityLower = row$obesity_ci_lower,
      obesityUpper = row$obesity_ci_upper
    )
  }
)

# JSON becomes part of the saved widget
map_json <- jsonlite::toJSON(
  map_records,
  auto_unbox = TRUE,
  na = "null",
  digits = 8
)


# Step 4: Create initial choropleth map -----------------------

initial_data <- map_data %>%
  filter(!is.na(inactivity_percent))

initial_hover <- paste0(
  "<b>", initial_data$state_name, "</b>",
  "<br>Physical inactivity: ",
  sprintf("%.2f%%", initial_data$inactivity_percent),
  "<br>95% CI: ",
  sprintf("%.2f%%", initial_data$inactivity_ci_lower),
  " - ",
  sprintf("%.2f%%", initial_data$inactivity_ci_upper)
)

map_plot <- plot_geo(
  locationmode = "USA-states"
) %>%
  add_trace(
    type = "choropleth",
    locations = initial_data$state_abbreviation,
    z = initial_data$inactivity_percent,
    text = initial_hover,
    hoverinfo = "text",
    colorscale = list(
      c(0, "#E5F3F1"),
      c(0.5, "#69B9B0"),
      c(1, "#142B42")
    ),
    zmin = 0,
    zmax = 45,
    marker = list(
      line = list(
        color = "#FFFFFF",
        width = 0.7
      )
    ),
    colorbar = list(
      title = list(text = "Prevalence (%)"),
      thickness = 14
    )
  ) %>%
  layout(
    geo = list(
      scope = "usa",
      projection = list(type = "albers usa"),
      showlakes = FALSE,
      showland = TRUE,
      landcolor = "#E8E8E8",
      bgcolor = "#FFFFFF"
    ),
    paper_bgcolor = "#FFFFFF",
    margin = list(
      l = 0, r = 0, t = 15, b = 0
    )
  )


# Step 5: Add interactive dropdowns and state panel -----------

map_js <- paste0(
  '
function(el, x) {
  const records = ', map_json, ';
  const byAbbr = Object.fromEntries(
    records.map(d => [d.abbr, d])
  );

  let measure = "inactivity";
  let selected = "";

  const parent = el.parentElement;

  const controls = document.createElement("div");
  controls.style.cssText =
    "display:flex;gap:14px;flex-wrap:wrap;" +
    "margin-bottom:14px;font-family:Arial,sans-serif;";

  const measureBox = document.createElement("div");
  const stateBox = document.createElement("div");

  measureBox.style.flex = "1 1 220px";
  stateBox.style.flex = "1 1 220px";

  const measureLabel = document.createElement("label");
  measureLabel.textContent = "Choose a health measure";
  measureLabel.style.display = "block";

  const measureSelect = document.createElement("select");
  measureSelect.innerHTML = `
    <option value="inactivity">Physical inactivity prevalence</option>
    <option value="obesity">Obesity prevalence</option>
  `;

  const stateLabel = document.createElement("label");
  stateLabel.textContent = "Choose a state";

  const stateSelect = document.createElement("select");
  stateSelect.innerHTML =
    `<option value="">All available states</option>` +
    records.map(d =>
      `<option value="${d.abbr}">${d.name}</option>`
    ).join("");

  [measureSelect, stateSelect].forEach(s => {
    s.style.cssText =
      "width:100%;padding:10px;border:1px solid #BBCBD1;" +
      "border-radius:6px;background:white;color:#142B42;";
  });

  stateLabel.style.display = "block";

  measureBox.append(measureLabel, measureSelect);
  stateBox.append(stateLabel, stateSelect);
  controls.append(measureBox, stateBox);
  parent.insertBefore(controls, el);

  const panel = document.createElement("div");
  panel.style.cssText =
    "padding:18px;margin-top:12px;border:1px solid #D8E3E6;" +
    "border-radius:8px;font-family:Arial,sans-serif;" +
    "color:#263746;background:#F7FAFA;";
  parent.appendChild(panel);

  function fmt(value) {
    return value == null || !Number.isFinite(Number(value))
      ? "Unavailable"
      : Number(value).toFixed(2) + "%";
  }

  function hoverText(d) {
    if (d[measure] == null) {
      return "<b>" + d.name + "</b><br>Data unavailable";
    }

    return "<b>" + d.name + "</b><br>" +
      (measure === "inactivity"
        ? "Physical inactivity"
        : "Obesity") +
      ": " + fmt(d[measure]) +
      "<br>95% CI: " +
      fmt(d[measure + "Lower"]) +
      " – " +
      fmt(d[measure + "Upper"]);
  }

  function updatePanel() {
    const label = measure === "inactivity"
      ? "Physical inactivity prevalence"
      : "Obesity prevalence";

    if (!selected) {
      panel.innerHTML =
        "<strong>United States overview</strong>" +
        "<p>Select a state on the map or use the dropdown " +
        "to view its estimate.</p>" +
        "<small>Based on 49 states and Washington, D.C. " +
        "Tennessee is unavailable.</small>";
      return;
    }

    const d = byAbbr[selected];

    panel.innerHTML =
      "<strong>" + d.name + "</strong>" +
      "<p>" + label + ": <strong>" +
      fmt(d[measure]) + "</strong></p>" +
      "<p>95% confidence interval: " +
      fmt(d[measure + "Lower"]) + " – " +
      fmt(d[measure + "Upper"]) + "</p>" +
      (d[measure] == null
        ? "<small>No estimate available for this state.</small>"
        : "");
  }

  function updateMap() {
    const available = records.filter(d => d[measure] != null);

    const locations = available.map(d => d.abbr);
    const values = available.map(d => d[measure]);
    const hover = available.map(hoverText);

    const opacity = available.map(d =>
      !selected || d.abbr === selected ? 1 : 0.35
    );

    Plotly.restyle(el, {
      locations: [locations],
      z: [values],
      text: [hover],
      "marker.opacity": [opacity]
    }, [0]);

    updatePanel();
  }

  measureSelect.addEventListener("change", function() {
    measure = this.value;
    updateMap();
  });

  stateSelect.addEventListener("change", function() {
    selected = this.value;
    updateMap();
  });

  el.on("plotly_click", function(event) {
    if (!event.points || !event.points.length) return;

    selected = event.points[0].location;
    stateSelect.value = selected;
    updateMap();
  });

  updatePanel();
}
'
)

interactive_map <- htmlwidgets::onRender(
  map_plot,
  map_js
)


# Step 6: Save interactive map -------------------------------

htmlwidgets::saveWidget(
  interactive_map,
  file = "figures/interactive_us_map.html",
  selfcontained = FALSE
)

stopifnot(
  file.exists("figures/interactive_us_map.html")
)

message(
  "Interactive U.S. map created successfully."
)

# Preview in RStudio Viewer or browser
interactive_map
