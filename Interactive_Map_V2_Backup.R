
# ============================================================
# MOVEMENT MATTERS
# Interactive U.S. Research Dashboard - Version 2
# 2024 Behavioral Risk Factor Surveillance System
#
# Features:
#   1. Research measure filter
#   2. Age group filter
#   3. Sex filter
#   4. State selection
#   5. Clickable U.S. choropleth
#   6. State-level prevalence and confidence intervals
#   7. Active versus inactive comparison
#   8. Reset filters
#
# Required input:
#   results/state_dashboard_v2.rds
#
# Output:
#   figures/interactive_us_dashboard_v2.html
# ============================================================


# Step 1: Load packages ---------------------------------------

library(dplyr)
library(tidyr)
library(plotly)
library(htmlwidgets)
library(jsonlite)

dir.create("figures", showWarnings = FALSE)


# Step 2: Load subgroup results -------------------------------

dashboard <- readRDS(
  "results/state_dashboard_v2.rds"
)

stopifnot(
  all(c(
    "state_obesity",
    "reference_obesity",
    "state_inactivity",
    "reference_inactivity"
  ) %in% names(dashboard))
)


# Step 3: Create geographic lookup ----------------------------

state_lookup <- bind_rows(
  data.frame(
    name = state.name,
    abbr = state.abb
  ),
  data.frame(
    name = "District of Columbia",
    abbr = "DC"
  )
)


# Step 4: Prepare dashboard data ------------------------------

obesity_data <- dashboard$state_obesity %>%
  transmute(
    abbr = state_abbreviation,
    age = age_filter,
    sex = sex_filter,
    activity = activity,
    prevalence = prevalence,
    ci_lower = ci_lower,
    ci_upper = ci_upper,
    n = n,
    available = available
  )

inactivity_data <- dashboard$state_inactivity %>%
  transmute(
    abbr = state_abbreviation,
    age = age_filter,
    sex = sex_filter,
    prevalence = inactivity_percent,
    ci_lower = inactivity_lower,
    ci_upper = inactivity_upper,
    n = n,
    available = available
  )

reference_obesity <- dashboard$reference_obesity %>%
  transmute(
    age = age_filter,
    sex = sex_filter,
    activity = activity,
    prevalence = prevalence,
    ci_lower = ci_lower,
    ci_upper = ci_upper,
    n = n
  )

reference_inactivity <- dashboard$reference_inactivity %>%
  transmute(
    age = age_filter,
    sex = sex_filter,
    prevalence = inactivity_percent,
    ci_lower = inactivity_lower,
    ci_upper = inactivity_upper
  )


# Step 5: Convert R data to JavaScript ------------------------

to_json <- function(x) {
  as.character(
    jsonlite::toJSON(
      x,
      dataframe = "rows",
      auto_unbox = TRUE,
      na = "null",
      digits = 8
    )
  )
}


# Step 6: Calculate default map values ------------------------

initial_data <- obesity_data %>%
  filter(
    age == "All ages",
    sex == "All sexes",
    available
  ) %>%
  select(
    abbr,
    activity,
    prevalence
  ) %>%
  pivot_wider(
    names_from = activity,
    values_from = prevalence
  ) %>%
  mutate(
    gap = Inactive - Active
  )

initial_map <- state_lookup %>%
  left_join(
    initial_data,
    by = "abbr"
  )


# Step 7: Create interactive choropleth -----------------------

map_plot <- plot_geo(
  locationmode = "USA-states"
) %>%
  add_trace(
    type = "choropleth",
    locations = initial_map$abbr,
    z = initial_map$gap,
    text = initial_map$name,
    hoverinfo = "text",
    colorscale = list(
      c(0, "#E5F3F1"),
      c(0.5, "#69B9B0"),
      c(1, "#142B42")
    ),
    zmin = -5,
    zmax = 30,
    marker = list(
      line = list(
        color = "#FFFFFF",
        width = 0.8
      )
    ),
    colorbar = list(
      title = list(
        text = "Difference (pp)"
      ),
      thickness = 12
    )
  ) %>%
  layout(
    geo = list(
      scope = "usa",
      projection = list(
        type = "albers usa"
      ),
      showland = TRUE,
      landcolor = "#E8E8E8",
      bgcolor = "#FFFFFF"
    ),
    paper_bgcolor = "#FFFFFF",
    margin = list(
      l = 0,
      r = 0,
      t = 0,
      b = 0
    )
  )


# Step 8: Create interactive dashboard ------------------------

dashboard_js <- paste0(
  '
function(el, x) {

  const places = ', to_json(state_lookup), ';
  const obesity = ', to_json(obesity_data), ';
  const inactivity = ', to_json(inactivity_data), ';
  const refObesity = ', to_json(reference_obesity), ';
  const refInactivity = ', to_json(reference_inactivity), ';

  const minN = ', dashboard$min_n, ';

  let measure = "gap";
  let age = "All ages";
  let sex = "All sexes";
  let state = "";

  // ----------------------------------------------------------
  // Dashboard container
  // ----------------------------------------------------------

  const root = el.parentElement;

  root.style.height = "auto";
  root.style.minHeight = "750px";

  // Revised map height adjustment
  el.style.height = "500px";

  const shell = document.createElement("div");

  shell.className = "movement-dashboard";

  shell.style.cssText =
    "display:grid;" +
    "grid-template-columns:minmax(220px,270px) minmax(0,1fr);" +
    "gap:18px;" +
    "font-family:Arial,sans-serif;" +
    "color:#263746;" +
    "align-items:start;";

  const sidebar = document.createElement("aside");

  sidebar.style.cssText =
    "padding:18px;" +
    "background:#F4F8F9;" +
    "border:1px solid #DAE4E8;" +
    "border-radius:10px;";

  const main = document.createElement("div");

  main.style.minWidth = "0";

  root.insertBefore(shell, el);

  shell.append(sidebar, main);

  main.appendChild(el);

  el.style.width = "100%";


  // ----------------------------------------------------------
  // Statistics and comparison panels
  // ----------------------------------------------------------

  const info = document.createElement("div");

  info.style.cssText =
    "padding:16px;" +
    "border:1px solid #D8E3E6;" +
    "border-radius:8px;" +
    "margin-top:12px;" +
    "background:#F7FAFA;";

  main.appendChild(info);

  const graph = document.createElement("div");

  graph.style.cssText =
    "padding:16px;" +
    "border:1px solid #D8E3E6;" +
    "border-radius:8px;" +
    "margin-top:12px;" +
    "background:#FFFFFF;";

  main.appendChild(graph);


  // ----------------------------------------------------------
  // Sidebar title
  // ----------------------------------------------------------

  const heading = document.createElement("div");

  heading.innerHTML =
    "<b style=\\"color:#142B42\\">Explore the research</b>" +
    "<p style=\\"font-size:13px\\">" +
    "Explore physical inactivity and obesity " +
    "across U.S. states and demographic groups." +
    "</p>";

  sidebar.appendChild(heading);


  // ----------------------------------------------------------
  // Dropdown creation function
  // ----------------------------------------------------------

  function addControl(title, options) {

    const wrap = document.createElement("div");

    wrap.style.margin = "16px 0";

    const label = document.createElement("label");

    label.textContent = title;

    label.style.cssText =
      "display:block;" +
      "font-weight:bold;" +
      "font-size:13px;" +
      "margin-bottom:6px;";

    const select = document.createElement("select");

    select.style.cssText =
      "width:100%;" +
      "padding:9px;" +
      "background:white;" +
      "color:#142B42;" +
      "border:1px solid #B9C9D1;" +
      "border-radius:6px;";

    options.forEach(option => {

      const item = document.createElement("option");

      item.value = option[0];
      item.textContent = option[1];

      select.appendChild(item);

    });

    wrap.append(label, select);

    sidebar.appendChild(wrap);

    return select;
  }


  // ----------------------------------------------------------
  // Research measure filter
  // ----------------------------------------------------------

  const measureSelect = addControl(
    "Research measure",
    [
      ["gap", "Obesity gap by activity"],
      ["obesity", "Obesity prevalence by activity"],
      ["inactivity", "Physical inactivity prevalence"]
    ]
  );


  // ----------------------------------------------------------
  // Age group filter
  // ----------------------------------------------------------

  const ageSelect = addControl(
    "Age group",
    [
      ["All ages", "All adults"],
      ["18–24", "18–24"],
      ["25–34", "25–34"],
      ["35–44", "35–44"],
      ["45–54", "45–54"],
      ["55–64", "55–64"],
      ["65+", "65+"]
    ]
  );


  // ----------------------------------------------------------
  // Sex filter
  // ----------------------------------------------------------

  const sexSelect = addControl(
    "Sex",
    [
      ["All sexes", "All adults"],
      ["Male", "Male"],
      ["Female", "Female"]
    ]
  );


  // ----------------------------------------------------------
  // State filter
  // ----------------------------------------------------------

  const stateSelect = addControl(
    "State",
    [
      ["", "All available states"],
      ...places.map(p => [p.abbr, p.name])
    ]
  );


  // ----------------------------------------------------------
  // Reset filters button
  // ----------------------------------------------------------

  const reset = document.createElement("button");

  reset.textContent = "Reset filters";

  reset.style.cssText =
    "width:100%;" +
    "padding:10px;" +
    "border-radius:6px;" +
    "border:1px solid #9BAEB8;" +
    "background:white;" +
    "color:#142B42;" +
    "cursor:pointer;";

  sidebar.appendChild(reset);


  // ----------------------------------------------------------
  // Methodological note
  // ----------------------------------------------------------

  const note = document.createElement("p");

  note.style.cssText =
    "font-size:12px;" +
    "color:#596B78;" +
    "line-height:1.5;";

  note.textContent =
    "Source: 2024 BRFSS. " +
    "Tennessee is unavailable in this dataset. " +
    "Subgroups with fewer than " + minN +
    " respondents are suppressed. " +
    "Prevalence gaps are descriptive percentage-point differences.";

  sidebar.appendChild(note);


  // ----------------------------------------------------------
  // Formatting functions
  // ----------------------------------------------------------

  function fmt(value) {

    if (
      value == null ||
      !Number.isFinite(Number(value))
    ) {
      return "Unavailable";
    }

    return Number(value).toFixed(2) + "%";
  }

  function num(value) {

    if (
      value == null ||
      !Number.isFinite(Number(value))
    ) {
      return "Unavailable";
    }

    return Number(value).toFixed(2);
  }


  // ----------------------------------------------------------
  // Retrieve selected subgroup estimates
  // ----------------------------------------------------------

  function getObesity(abbr, activity) {

    return obesity.find(d =>
      d.abbr === abbr &&
      d.age === age &&
      d.sex === sex &&
      d.activity === activity
    );
  }

  function getInactivity(abbr) {

    return inactivity.find(d =>
      d.abbr === abbr &&
      d.age === age &&
      d.sex === sex
    );
  }

  function getReferenceObesity(activity) {

    return refObesity.find(d =>
      d.age === age &&
      d.sex === sex &&
      d.activity === activity
    );
  }

  function getReferenceInactivity() {

    return refInactivity.find(d =>
      d.age === age &&
      d.sex === sex
    );
  }

  function available(d) {

    return Boolean(
      d &&
      d.available &&
      d.prevalence != null &&
      Number.isFinite(Number(d.prevalence))
    );
  }


  // ----------------------------------------------------------
  // State statistics panel
  // ----------------------------------------------------------

  function stateDetails(abbr) {

    if (!abbr) {

      return (
        "<b>All-jurisdiction overview</b>" +
        "<p>Select a state to view its results " +
        "for the chosen age and sex group.</p>"
      );
    }

    const place = places.find(p => p.abbr === abbr);

    const name = place ? place.name : abbr;

    if (abbr === "TN") {

      return (
        "<b>Tennessee</b>" +
        "<p>Data unavailable in the supplied dataset.</p>"
      );
    }

    if (measure === "inactivity") {

      const d = getInactivity(abbr);
      const r = getReferenceInactivity();

      if (!available(d)) {

        return (
          "<b>" + name + "</b>" +
          "<p>Insufficient data for this subgroup.</p>"
        );
      }

      const difference =
        r && r.prevalence != null
          ? num(d.prevalence - r.prevalence)
          : "Unavailable";

      return (
        "<b>" + name + "</b>" +
        "<p>Physical inactivity: <b>" +
        fmt(d.prevalence) + "</b></p>" +
        "<p>95% CI: " +
        fmt(d.ci_lower) + " – " +
        fmt(d.ci_upper) + "</p>" +
        "<p>All-jurisdiction reference: " +
        fmt(r ? r.prevalence : null) + "</p>" +
        "<p>Difference: " +
        difference + " percentage points</p>"
      );
    }

    const active = getObesity(abbr, "Active");
    const inactive = getObesity(abbr, "Inactive");

    const refActive =
      getReferenceObesity("Active");

    const refInactive =
      getReferenceObesity("Inactive");

    if (!available(active) || !available(inactive)) {

      return (
        "<b>" + name + "</b>" +
        "<p>One or both activity-group estimates " +
        "are unavailable for this subgroup.</p>"
      );
    }

    const gap =
      inactive.prevalence - active.prevalence;

    const referenceGap =
      refActive && refInactive
        ? refInactive.prevalence - refActive.prevalence
        : null;

    return (
      "<b>" + name + "</b>" +

      "<p>Obesity among physically active adults: " +
      "<b>" + fmt(active.prevalence) + "</b>" +
      "<br>95% CI: " +
      fmt(active.ci_lower) + " – " +
      fmt(active.ci_upper) + "</p>" +

      "<p>Obesity among physically inactive adults: " +
      "<b>" + fmt(inactive.prevalence) + "</b>" +
      "<br>95% CI: " +
      fmt(inactive.ci_lower) + " – " +
      fmt(inactive.ci_upper) + "</p>" +

      "<p>Obesity prevalence gap: <b>" +
      num(gap) + " percentage points</b></p>" +

      "<p>All-jurisdiction reference gap: " +
      num(referenceGap) + " percentage points</p>" +

      "<small>Prevalence gaps are descriptive. " +
      "Confidence intervals for the gaps " +
      "have not been calculated.</small>"
    );
  }


  // ----------------------------------------------------------
  // Horizontal comparison bars
  // ----------------------------------------------------------

  function bar(label, value, color) {

    const width = Math.max(
      0,
      Math.min(100, Number(value) || 0)
    );

    return (
      `<div style="display:flex;gap:10px;` +
      `align-items:center;margin:10px 0">` +

      `<span style="width:125px;font-size:13px">` +
      `${label}</span>` +

      `<div style="flex:1;background:#E6ECEF;` +
      `border-radius:4px;height:18px">` +

      `<div style="width:${width}%;height:100%;` +
      `background:${color};border-radius:4px"></div>` +

      `</div>` +

      `<b style="font-size:13px;width:60px;` +
      `text-align:right">${fmt(value)}</b>` +

      `</div>`
    );
  }


  // ----------------------------------------------------------
  // Update map and dashboard
  // ----------------------------------------------------------

  function updateDashboard() {

    const locations = [];
    const values = [];
    const hover = [];

    places.forEach(place => {

      const active =
        getObesity(place.abbr, "Active");

      const inactive =
        getObesity(place.abbr, "Inactive");

      const inactiveMeasure =
        getInactivity(place.abbr);

      let value = null;

      if (
        measure === "inactivity" &&
        available(inactiveMeasure)
      ) {
        value = inactiveMeasure.prevalence;
      }

      if (
        measure !== "inactivity" &&
        available(active) &&
        available(inactive)
      ) {

        value =
          measure === "gap"
            ? inactive.prevalence - active.prevalence
            : inactive.prevalence;
      }

      locations.push(place.abbr);
      values.push(value);

      const formattedValue =
        value == null
          ? "Data unavailable"
          : measure === "gap"
            ? num(value) + " percentage points"
            : fmt(value);

      hover.push(
        "<b>" + place.name + "</b>" +
        "<br>" + formattedValue +
        "<br>Click for details"
      );
    });

    const maxValue =
      measure === "gap"
        ? 30
        : measure === "obesity"
          ? 65
          : 45;

    const minValue =
      measure === "gap" ? -5 : 0;

    Plotly.restyle(
      el,
      {
        locations: [locations],
        z: [values],
        text: [hover],
        zmin: [minValue],
        zmax: [maxValue]
      },
      [0]
    );

    // Update statistics panel

    info.innerHTML = stateDetails(state);

    // Update comparison graph

    const selectedPlace =
      places.find(p => p.abbr === state);

    const graphTitle =
      selectedPlace
        ? selectedPlace.name
        : "All-jurisdiction reference";

    const active =
      state
        ? getObesity(state, "Active")
        : getReferenceObesity("Active");

    const inactive =
      state
        ? getObesity(state, "Inactive")
        : getReferenceObesity("Inactive");

    const inactiveMeasure =
      state
        ? getInactivity(state)
        : getReferenceInactivity();

    let graphHTML =
      "<b>" + graphTitle +
      ": subgroup comparison</b>";

    if (measure === "inactivity") {

      const valid =
        state
          ? available(inactiveMeasure)
          : inactiveMeasure &&
            inactiveMeasure.prevalence != null;

      graphHTML += valid
        ? bar(
            "Physically inactive",
            inactiveMeasure.prevalence,
            "#D28A62"
          )
        : "<p>Estimate unavailable.</p>";

    } else {

      const activeValid =
        state
          ? available(active)
          : active && active.prevalence != null;

      const inactiveValid =
        state
          ? available(inactive)
          : inactive && inactive.prevalence != null;

      graphHTML += activeValid && inactiveValid
        ? bar(
            "Physically active",
            active.prevalence,
            "#287E9E"
          ) +
          bar(
            "Physically inactive",
            inactive.prevalence,
            "#D28A62"
          )
        : "<p>One or both estimates unavailable.</p>";
    }

    graph.innerHTML = graphHTML;
  }


  // ----------------------------------------------------------
  // Dropdown event handlers
  // ----------------------------------------------------------

  measureSelect.onchange = function() {
    measure = this.value;
    updateDashboard();
  };

  ageSelect.onchange = function() {
    age = this.value;
    updateDashboard();
  };

  sexSelect.onchange = function() {
    sex = this.value;
    updateDashboard();
  };

  stateSelect.onchange = function() {
    state = this.value;
    updateDashboard();
  };


  // ----------------------------------------------------------
  // Reset button
  // ----------------------------------------------------------

  reset.onclick = function() {

    measure = "gap";
    age = "All ages";
    sex = "All sexes";
    state = "";

    measureSelect.value = measure;
    ageSelect.value = age;
    sexSelect.value = sex;
    stateSelect.value = state;

    updateDashboard();
  };


  // ----------------------------------------------------------
  // Clickable map states
  // ----------------------------------------------------------

  el.on("plotly_click", function(event) {

    if (
      !event.points ||
      !event.points.length
    ) {
      return;
    }

    state = event.points[0].location;

    stateSelect.value = state;

    updateDashboard();
  });


  // ----------------------------------------------------------
  // Responsive layout
  // ----------------------------------------------------------

  const style = document.createElement("style");

  style.textContent =
    "@media(max-width:700px){" +
    ".movement-dashboard{" +
    "grid-template-columns:1fr!important;" +
    "}}";

  document.head.appendChild(style);


  // ----------------------------------------------------------
  // Initialize dashboard
  // ----------------------------------------------------------

  updateDashboard();

  Plotly.Plots.resize(el);

}
'
)


# Step 9: Attach interactive controls -------------------------

interactive_dashboard <- htmlwidgets::onRender(
  map_plot,
  dashboard_js
)


# Step 10: Save dashboard -------------------------------------

htmlwidgets::saveWidget(
  interactive_dashboard,
  file = "figures/interactive_us_dashboard_v2.html",
  selfcontained = FALSE
)

stopifnot(
  file.exists(
    "figures/interactive_us_dashboard_v2.html"
  )
)

message(
  "Interactive dashboard created successfully."
)


# Step 11: Preview --------------------------------------------

interactive_dashboard
