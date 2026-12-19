# ============================================================
# CONTIGUOUS UNITED STATES INDEX CRIME RATES, 2016
# Shiny dashboard | FBI UCR data processed by ICPSR (37059)
# ============================================================

library(shiny)
library(leaflet)
library(DT)
library(dplyr)
library(sf)

# 1. LOAD AND ORGANIZE DATA-----------------------------------
# Shared objects are created once per R worker, not per session
# Restrict the dashboard (not the source files) to the lower 48 and D.C
# Calculate combined crime totals and rates without treating missing counts as zero
prepare_counties <- function(dat) {
  dat %>%
    filter(!is.na(state), !state %in% c("Alaska", "Hawaii")) %>%
    mutate(
      total_total = violent_total + property_total,
      total_rate = if_else(
        is.finite(CPOPCRIM) & CPOPCRIM > 0 & is.finite(total_total),
        total_total / CPOPCRIM * 100000,
        NA_real_
      ),
      total_rate_label = case_when(
        is.na(total_rate) ~ "N/A",
        COVIND == 0 ~ paste0(round(total_rate, 1), "*"),
        TRUE ~ as.character(round(total_rate, 1))
      )
    )
}

county_data <- prepare_counties(readRDS("crime_2016.rds"))
county_map <- prepare_counties(readRDS("crime_map_2016.rds"))

crime_choices <- c(
  "Violent Crime" = "violent_rate",
  "Property Crime" = "property_rate",
  "Total Crime" = "total_rate")

state_choices <- c("All", sort(unique(county_data$state)))

# Format numeric values without changing the underlying data
fmt <- function(x, digits = 0) {
  ifelse(is.na(x), "N/A",
         formatC(x, format = "f", digits = digits, big.mark = ","))
}

# Calculate a state rate using matching counts and denominators
# No reporting-completeness cutoff is applied
aggregate_rate <- function(total, population) {
  valid <- is.finite(total) & is.finite(population) & population > 0
  if (!any(valid)) return(NA_real_)
  sum(total[valid]) / sum(population[valid]) * 100000
}

# State estimates use only counties with calculable rates
# Keep the population and number of contributing counties visible
state_data <- county_data %>%
  group_by(state) %>%
  summarise(
    census_population = sum(census_population, na.rm = TRUE),
    counties = n(),
    violent_counties = sum(is.finite(violent_rate)),
    property_counties = sum(is.finite(property_rate)),
    total_counties = sum(is.finite(total_rate)),
    violent_population = sum(CPOPCRIM[is.finite(violent_rate)], na.rm = TRUE),
    property_population = sum(CPOPCRIM[is.finite(property_rate)], na.rm = TRUE),
    total_population = sum(CPOPCRIM[is.finite(total_rate)], na.rm = TRUE),
    violent_rate_state = aggregate_rate(violent_total, CPOPCRIM),
    property_rate_state = aggregate_rate(property_total, CPOPCRIM),
    total_rate_state = aggregate_rate(total_total, CPOPCRIM),
    total_total = if (total_counties > 0) sum(total_total[is.finite(total_rate)]) else NA_real_,
    violent_total = if (violent_counties > 0) sum(violent_total[is.finite(violent_rate)]) else NA_real_,
    property_total = if (property_counties > 0) sum(property_total[is.finite(property_rate)]) else NA_real_,
    .groups = "drop"
  ) %>%
  rename(
    violent_rate = violent_rate_state,
    property_rate = property_rate_state,
    total_rate = total_rate_state)

states_only <- state_data %>% filter(state != "District of Columbia")

# Dissolve county boundaries to create state polygons once at startup
# Use an equal-area projected CRS for geographic aggregation, then return to WGS84 for compatibility with Leaflet
state_map <- county_map %>%
  filter(!is.na(state)) %>%
  select(state) %>%
  st_transform(9311) %>%
  st_make_valid() %>%
  group_by(state) %>%
  summarise(.groups = "drop") %>%
  st_transform(4326) %>%
  left_join(state_data, by = "state")

# Split county data and polygons for faster state-level filtering
county_tables <- split(county_data, county_data$state)
county_maps <- split(county_map, county_map$state)

# Use separate lower-48 color scales for state and county views
# D.C. remains selectable but does not determine the state color scale
make_palettes <- function(dat) {
  setNames(lapply(unname(crime_choices), function(v) {
    domain <- range(dat[[v]], na.rm = TRUE)
    pal <- colorNumeric("YlOrRd", domain = domain, na.color = "#D9D9D9")
    bounded_pal <- function(x) pal(pmin(pmax(x, domain[1]), domain[2]))
    attributes(bounded_pal) <- attributes(pal)
    bounded_pal
  }), unname(crime_choices))
}

state_palettes <- make_palettes(states_only)
county_palettes <- make_palettes(county_data)

# National geographic extent used to calculate the initial map viewport
# Leaflet uses [longitude, latitude] in R, but [latitude, longitude] in JS
us_bounds <- st_bbox(state_map)

# Fit all lower-48 states, regardless of the size of the map container
reset_view <- function(map) {
  map %>% fitBounds(
    unname(us_bounds["xmin"]), unname(us_bounds["ymin"]),
    unname(us_bounds["xmax"]), unname(us_bounds["ymax"]))
}

# 2. USER INTERFACE-------------------------------------------
ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { background-color: #f7f8fa; color: #263238; }
    h2 { font-weight: 600; margin-bottom: 25px; }
    .well { background: white; border: 1px solid #ddd;
            border-radius: 8px; box-shadow: none; }
    .tab-content { background: white; padding: 18px;
                   border: 1px solid #ddd; border-top: none;
                   border-radius: 0 0 8px 8px; }
    .leaflet-container { border-radius: 5px; }
    .leaflet .legend > div:last-child {
        clear: both;
        display: flex;
        align-items: center;
        padding-top: 6px;
    }
    .leaflet .legend {
        font-size: 11px;
        line-height: 15px;
        padding: 6px 8px;
    }
    .leaflet .legend i {
        float: none;
        flex-shrink: 0;
        width: 12px;
        height: 12px;
        margin-right: 5px;
    }
    .table-wrapper {
        position: relative;
        padding-left: 36px;
    }
    .clear-filter-btn {
        position: absolute;
        left: 0;
        top: 123px;
        padding: 5px 8px;
        z-index: 10;
        background-color: white;
        border: 1px solid #ddd;
    }
    .clear-filter-btn:hover {
        background-color: #e9ecef;
    }
    .zero-covind::after {
        content: '*';
    }
    .missing-value {
        color: #767676;
        font-style: italic;
    }"))),
  p("Created by Dylan Maddux",
    style = "color: #888; font-size: 14px; float: right;
           margin-top: 20px; margin-right: 5px;"),
  titlePanel("United States Index Crime Rates, 2016"),
  p("Violent, property and total offenses per 100,000 reporting population in the contiguous US",
    style = "color: #666;"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      selectInput("state", "Select State", state_choices, selected = "All"),
      selectInput("crime", "Crime Type", crime_choices),
      hr(),
      helpText("Select or click a state to explore its counties. Click another state to switch, or use the map reset button to return to All."),
      helpText("Gray data polygons indicate unavailable rates. Pale neighboring states can be selected."),
      helpText("COVIND (0–100) measures population-weighted reporting completeness."),
      helpText("* indicates an available crime rate with COVIND = 0."),
      hr(),
      downloadButton("download", "Download Data")
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        id = "tabs",
        tabPanel("Map", value = "map",
                 leafletOutput("map", height = "500px"),
                 textOutput("map_note")),
        tabPanel(
          "Data", value = "table",
          br(),
          div(
            class = "table-wrapper",
            actionButton(
              "clear_filters",
              label = NULL,
              icon = icon("eraser"),
              title = "Clear all filters",
              class = "btn-default btn-sm clear-filter-btn"
            ),
            DTOutput("table")
          )
        ),
        tabPanel(
          "Methodology", value = "methodology",
          
          # Project overview
          h3("Project Overview"),
          p("This project provides an interactive dashboard for exploring the geographic distribution of reported crime across the United States in 2016. By integrating federal crime statistics, Census population estimates, and geographic boundary data, the dashboard enables users to compare crime rates at both the state and county levels."),
          p("Built in R using Shiny, dplyr, sf, Leaflet, and DT, the project demonstrates data integration, geographic standardization, statistical analysis, and interactive visualization. Its purpose is exploratory rather than predictive or causal."),
          
          # Dashboard functionality
          h3("Using the Dashboard"),
          tags$ul(
            tags$li(
              strong("Geographic exploration: "),
              "Select a state through the dropdown menu or interactive map to explore its constituent counties. The reset control restores the national view."
            ),
            tags$li(
              strong("Crime type: "),
              "Compare violent, property, or total index crime rates."
            ),
            tags$li(
              strong("Map visualization: "),
              "Darker shades represent higher crime rates, while gray polygons indicate unavailable data. State and county views use separate color scales."
            ),
            tags$li(
              strong("Data tables and downloads: "),
              "Explore searchable, sortable statistics and export data for the selected geographic area."
            )
          ),
          
          # Data sources and selection
          h3("Data Sources and Selection"),
          p("Three publicly available datasets form the basis of the analysis:"),
          tags$ul(
            tags$li(
              strong("Crime data: "),
              tags$a(
                "ICPSR Study 37059, Part 4: Crimes Reported",
                href = "https://doi.org/10.3886/ICPSR37059",
                target = "_blank"
              ),
              " — FBI Uniform Crime Reporting (UCR) statistics aggregated to the county level by ICPSR."
            ),
            tags$li(
              strong("Population data: "),
              tags$a(
                "US Census Bureau 2010–2020 Intercensal Population Estimates",
                href = "https://www.census.gov/data/tables/time-series/demo/popest/intercensal-2010-2020-counties.html",
                target = "_blank"
              ),
              " — Revised county-level population estimates for July 1, 2016."
            ),
            tags$li(
              strong("Geographic data: "),
              tags$a(
                "US Census Bureau Cartographic Boundary Files",
                href = "https://www.census.gov/geographies/mapping-files/time-series/geo/carto-boundary-file.html",
                target = "_blank"
              ),
              " — 2016 county boundaries accessed through the tigris package in R."
            )
          ),
          p("The year 2016 represents the most recent release identified within the historical ICPSR county-level reporting series used for this project. More recent crime data sources were considered but introduce additional challenges involving agency-level aggregation, overlapping jurisdictions, and incomplete reporting. The selected dataset provides an established methodology for addressing these challenges."),
          p(
            "Further technical documentation is available in the ",
            tags$a(
              "ICPSR Study 37059 Codebook",
              href = "https://www.icpsr.umich.edu/web/NACJD/studies/37059/datadocumentation",
              target = "_blank"
            ),
            "."
          ),
          
          # Data preparation and validation
          h3("Data Preparation and Validation"),
          p("The datasets were cleaned, standardized, and integrated in R through the following procedures:"),
          tags$ul(
            tags$li(
              strong("Data integration: "),
              "Merged crime statistics, Census population estimates, and geographic boundaries using standardized five-digit FIPS codes."
            ),
            tags$li(
              strong("Geographic reconciliation: "),
              "Resolved historical county identifiers, including obsolete independent cities in Virginia and a discontinued county-equivalent record in Montana."
            ),
            tags$li(
              strong("Data validation: "),
              "Checked for duplicate identifiers, unmatched geographic records, missing observations, and inconsistencies between published crime totals and individual offense counts."
            ),
            tags$li(
              strong("Variable engineering: "),
              "Calculated standardized offense totals and population-adjusted crime rates using consistent definitions."
            ),
            tags$li(
              strong("Missing data management: "),
              "Preserved unavailable observations without treating missing values as zero crime."
            )
          ),
          p("The original crime dataset contained 3,179 records. Following geographic reconciliation and Census data integration, the prepared nationwide dataset contained 3,142 county and county-equivalent observations, with no duplicate FIPS identifiers or unmatched geographic names."),
          p("The dashboard covers the contiguous 48 states and Washington, D.C. Alaska and Hawaii are excluded from the application, while D.C. is excluded from the state-level color scale due to its predominantly urban composition and distinct administrative status."),
          
          # Crime definitions
          h3("Crime Definitions"),
          p("The analysis encompasses eight offense categories associated with the historical UCR index crime framework."),
          tags$table(
            class = "table table-bordered",
            style = "max-width: 800px;",
            tags$thead(
              tags$tr(
                tags$th("Measure"),
                tags$th("Included Offenses")
              )
            ),
            tags$tbody(
              tags$tr(
                tags$td(strong("Violent Crime")),
                tags$td("Murder, rape, robbery, and aggravated assault")
              ),
              tags$tr(
                tags$td(strong("Property Crime")),
                tags$td("Burglary, larceny, motor vehicle theft, and arson")
              ),
              tags$tr(
                tags$td(strong("Total Index Crime")),
                tags$td("Violent and property offenses combined")
              )
            )
          ),
          p("Unlike the published ICPSR PROPERTY variable, this project's property crime measure includes arson, consistent with its classification under the FBI's Uniform Crime Reporting framework. Arson is generally excluded from official aggregate property crime estimates due to inconsistent agency participation and variations in reporting practices, which may affect the reliability of comparisons across geographic areas."),
          p("Total index crime represents the sum of these eight offense categories, not all criminal activity or a standardized measure of crime severity."),
          
          # Crime rate calculations
          h3("Crime Rate Calculations"),
          h4("County-Level Rates"),
          p("Crime rates are standardized per 100,000 individuals to facilitate comparisons between areas of different population sizes."),
          withMathJax(
            helpText(
              "$$\\text{Crime Rate} =
      \\frac{\\text{Total Offenses}}{\\text{Reporting Population}}
      \\times 100,000$$"
            )
          ),
          p("The denominator is the reporting population (CPOPCRIM) provided by ICPSR. Census population estimates serve as supplementary information and are not used to calculate crime rates."),
          h4("State-Level Rates"),
          p("State rates aggregate offense counts and corresponding reporting populations from counties with available rates."),
          withMathJax(
            helpText(
              "$$\\text{State Crime Rate} =\\;
      \\frac{\\sum \\text{County Offenses}}
      {\\sum \\text{Reporting Populations}}
      \\times\\; 100,000$$"
            )
          ),
          p("This population-weighted approach avoids assigning equal influence to counties of substantially different population sizes. Total crime rates include only counties with both violent and property offense totals available. When all three state measures are displayed, the reporting population refers to total crime; the individual crime rates may use different contributing counties."),
          p("These calculations are derived from county-level data and do not represent official statewide FBI estimates."),
          
          # Reporting completeness and missing data
          h3("Reporting Completeness and Missing Data"),
          p("The ICPSR coverage indicator (COVIND) measures population-weighted reporting completeness on a scale from 0 to 100. A value of 100 does not necessarily indicate participation by every law enforcement agency within a county."),
          p("The following rules were applied:"),
          tags$ul(
            tags$li("Records with both zero reporting population and zero reporting completeness are treated as missing."),
            tags$li("Rates are unavailable when reporting populations are zero or missing, or required offense counts are unavailable."),
            tags$li("An asterisk (*) identifies an available rate with a reporting completeness indicator of zero."),
            tags$li("No additional statistical imputation or reporting completeness thresholds are applied.")
          ),
          p("The analysis retains the original ICPSR estimation procedures for incomplete reporting. Tribal agency records and other special jurisdiction records without conventional county assignments are excluded from county-based aggregation, potentially limiting representation of these areas."),
          
          # Analytical limitations
          h3("Limitations"),
          p("Several considerations are important when interpreting the dashboard:"),
          tags$ul(
            tags$li(
              strong("Historical scope: "),
              "The data reflect reported crime in 2016, not current conditions."
            ),
            tags$li(
              strong("Incomplete reporting: "),
              "Underreporting and inconsistent agency participation may affect geographic comparisons. ICPSR identifies Mississippi and South Dakota as having particularly limited offense data."
            ),
            tags$li(
              strong("Geographic allocation: "),
              "Some crime statistics are distributed across counties through estimation procedures rather than directly observed at the county level."
            ),
            tags$li(
              strong("Small populations: "),
              "Relatively minor changes in offense counts can substantially affect rates in sparsely populated areas."
            ),
            tags$li(
              strong("Interpretation: "),
              "Geographic associations should not be interpreted as evidence of causal relationships."
            )
          ),
          
          # Future development
          h3("Future Development"),
          p("Future development will focus on integrating multiple reporting years and introducing an interactive year-selection filter to explore changes in crime rates over time. This expansion will require harmonizing historical county boundaries, offense definitions, reporting methodologies, and population estimates, particularly following the FBI's transition toward the National Incident-Based Reporting System (NIBRS) in 2021.")
        )
      )
    )
  )
)

# 3. SERVER---------------------------------------------------
server <- function(input, output, session) {
  
  # Select state summaries or county data for the chosen state
  selected_data <- reactive({
    req(input$state)
    if (input$state == "All") state_data else county_tables[[input$state]]
  })
  
  selected_map <- reactive({
    req(input$state)
    if (input$state == "All") state_map else county_maps[[input$state]]
  })
  
  crime_label <- reactive({
    names(crime_choices)[match(input$crime, crime_choices)]
  })
  
  # Initialize the basemap and install a persistent top-right reset control
  # The reset control is added directly through Leaflet JS, so clearControls()
  # (used for legends) does not remove it
  output$map <- renderLeaflet({
    leaflet(options = leafletOptions(
      preferCanvas = TRUE,
      minZoom = 2,
      maxZoom = 16,
      maxBoundsViscosity = 1,
      zoomSnap = 0.25,
      worldCopyJump = FALSE,
      inertia = FALSE
    )) %>%
      addProviderTiles(providers$Esri.WorldGrayCanvas,
                       options = providerTileOptions(noWrap = TRUE)) %>%
      reset_view() %>%
      htmlwidgets::onRender("
        function(el, x, bounds) {
          var map = this;
          var home = L.latLngBounds([bounds[1], bounds[0]],
                                   [bounds[3], bounds[2]]);

          // Restrict movement to the original national viewport
          var homeZoom = null;

          // Disable dragging when fully zoomed out
          // Re-enable dragging when zoomed in
          function syncDragging() {
            if (homeZoom === null) return;

            if (map.getZoom() <= homeZoom + 1e-8) {
              map.dragging.disable();
            } else {
              map.dragging.enable();
            }
          }

          // Calculate geographic boundaries using the map dimensions
          function lockExtent() {
            var size = map.getSize();
            if (!size.x || !size.y) return;

            var z = map.getBoundsZoom(home, false);
            if (!isFinite(z)) return;

            homeZoom = z;

            // Calculate the center of the national view
            var center = map.project(home.getSouthWest(), z)
              .add(map.project(home.getNorthEast(), z))
              .divideBy(2);

            var half = size.divideBy(2);

            // Convert the viewport edges into geographic boundaries
            var outer = L.latLngBounds(
              map.unproject(center.subtract(half), z),
              map.unproject(center.add(half), z)
            );

            // Apply strict movement and zoom restrictions
            map.setMaxBounds(null);
            map.setMinZoom(z);
            map.setMaxBounds(outer);

            if (map.getZoom() <= z + 1e-8) {
              map.setView(map.unproject(center, z), z, {
                animate: false
              });
            } else {
              map.panInsideBounds(outer, {
                animate: false
              });
            }

            syncDragging();
          }

          // Recalculate boundaries when the map loads or resizes
          map.whenReady(lockExtent);
          map.on('resize', lockExtent);
          map.on('zoomend', syncDragging);

          var reset = L.control({position: 'topright'});
          reset.onAdd = function() {
            var bar = L.DomUtil.create('div', 'leaflet-bar');
            var button = L.DomUtil.create('a', '', bar);
            button.href = '#';
            button.title = 'Reset';
            button.setAttribute('aria-label', button.title);
            button.setAttribute('role', 'button');
            button.innerHTML = '&#x26F6;';
            button.style.fontSize = '22px';

            L.DomEvent.disableClickPropagation(bar);
            L.DomEvent.on(button, 'click', function(e) {
              L.DomEvent.stop(e);
              Shiny.setInputValue(el.id + '_reset', Date.now(),
                                  {priority: 'event'});
            });

            return bar;
          };
          reset.addTo(map);
        }
      ", data = unname(as.numeric(us_bounds)))
  })
  
  # Reset both the geographic selection and map position, even when All
  # is already selected and the user has manually zoomed in
  observeEvent(input$map_reset, {
    if (input$state == "All") {
      reset_view(leafletProxy("map", session = session))
    } else {
      updateSelectInput(session, "state", selected = "All")
    }
  })
  
  # Update only polygons and legend as inputs change
  previous_state <- reactiveVal(NULL)
  
  observe({
    req(input$tabs == "map", input$state, input$crime)
    
    dat <- selected_map()
    proxy <- leafletProxy("map", session = session) %>%
      clearShapes() %>% clearControls()
    
    if (is.null(dat) || nrow(dat) == 0) return(invisible(NULL))
    
    values <- dat[[input$crime]]
    
    # Keep other states visible and selectable in the county view
    # Their neutral fill is not part of the county crime color scale
    if (input$state != "All") {
      neighbors <- state_map %>% filter(state != input$state)
      proxy <- proxy %>% addPolygons(
        data = neighbors, layerId = paste0("state:", neighbors$state),
        fillColor = "#ECEFF1", fillOpacity = 0.55,
        color = "#777777", weight = 1,
        label = lapply(paste0("<b>", neighbors$state, "</b> — click to select"), htmltools::HTML),
        highlightOptions = highlightOptions(weight = 2, fillOpacity = 0.8)
      )
    }
    
    # State and county views use separately precomputed palettes
    if (input$state == "All") {
      pal <- state_palettes[[input$crime]]
      legend_values <- states_only[[input$crime]]
      location <- dat$state
      ids <- paste0("state:", dat$state)
      rate_text <- fmt(values, 1)
      popup_text <- NULL
      labels <- lapply(
        paste0("<b>", htmltools::htmlEscape(location), "</b>: ", rate_text),
        htmltools::HTML
      )
    } else {
      pal <- county_palettes[[input$crime]]
      legend_values <- county_data[[input$crime]]
      location <- dat$county
      ids <- paste0("county:", dat$fips)
      rate_text <- dat[[paste0(input$crime, "_label")]]
      rate_text[is.na(rate_text)] <- "N/A"
      
      # County popups show rates, population and reporting completeness
      popup_text <- paste0(
        "<b>", htmltools::htmlEscape(location), "</b>",
        "<br>", crime_label(), ": ", rate_text,
        " per 100,000<br>Census population: ", fmt(dat$census_population),
        "<br>Reporting population: ", fmt(dat$CPOPCRIM),
        "<br>COVIND: ", fmt(dat$COVIND, 1)
      )
      labels <- paste0(location, ": ", rate_text)
    }
    
    proxy <- proxy %>%
      addPolygons(data = dat, layerId = ids,
                  fillColor = pal(values), fillOpacity = 0.8,
                  color = "#666666", weight = 0.5, opacity = 1,
                  smoothFactor = 1,
                  popup = popup_text,
                  label = labels,
                  highlightOptions = highlightOptions(weight = 2, color = "#333333",
                                                      fillOpacity = 0.95, bringToFront = TRUE))
    
    if (any(is.finite(legend_values))) {
      proxy <- proxy %>% addLegend(position = "bottomright", pal = pal,
                                   values = legend_values, title = paste0(crime_label(), "<br>per 100,000"),
                                   opacity = 0.8, na.label = "Unavailable")
    }
    
    # Preserve the user's zoom when only the crime type changes
    if (!identical(isolate(previous_state()), input$state)) {
      if (input$state == "All") {
        reset_view(proxy)
      } else {
        b <- st_bbox(dat)
        proxy %>% fitBounds(unname(b["xmin"]), unname(b["ymin"]),
                            unname(b["xmax"]), unname(b["ymax"]))
      }
      previous_state(input$state)
    }
  })
  
  # A state polygon is selectable from either the national or county view
  # County polygons retain their own popups and do not change the selector
  observeEvent(input$map_shape_click, {
    id <- input$map_shape_click$id
    if (!is.null(id) && startsWith(id, "state:")) {
      target <- sub("^state:", "", id)
      if (target %in% state_choices[-1] && target != input$state) {
        updateSelectInput(session, "state", selected = target)
      }
    }
  })
  
  # Report how many geographic units have a calculated rate
  output$map_note <- renderText({
    req(input$crime)
    dat <- selected_map()
    
    if (is.null(dat) || nrow(dat) == 0) {
      return("Map boundaries unavailable; see the Data tab.")
    }
    
    if (input$state == "All") {
      dat <- dat %>% filter(state != "District of Columbia")
    }
    
    paste0(
      sum(is.finite(dat[[input$crime]])), " of ", nrow(dat),
      if (input$state == "All") " states" else " counties",
      " have available rates. ",
      if (input$state == "All") {
        "Click a state to explore counties. State and county color scales differ."
      } else {
        "Click a gray neighboring state to switch."
      }
    )
  })
  
  # Display crime totals and rates according to the selected crime type
  # Preserve numeric sorting, missing-value styling, and COVIND asterisks
  output$table <- renderDT({
    req(input$crime %in% unname(crime_choices))
    dat <- selected_data()
    validate(need(!is.null(dat) && nrow(dat) > 0, "No data available."))
    is_state_view <- input$state == "All"
    
    # Set geographic identifiers and the relevant reporting population
    if (is_state_view) {
      dat <- dat %>% transmute(
        State = state,
        `Census Population` = census_population,
        `Reporting Population` = switch(
          input$crime,
          "violent_rate" = violent_population,
          "property_rate" = property_population,
          "total_rate" = total_population
        ),
        `Violent Crimes` = violent_total,
        `Property Crimes` = property_total,
        `Total Crimes` = total_total,
        `Violent Crime Rate` = violent_rate,
        `Property Crime Rate` = property_rate,
        `Total Crime Rate` = total_rate,
        Counties = counties)
    } else {
      dat <- dat %>% transmute(
        County = county,
        `Census Population` = census_population,
        `Reporting Population` = CPOPCRIM,
        COVIND = COVIND,
        `Violent Crimes` = violent_total,
        `Property Crimes` = property_total,
        `Total Crimes` = total_total,
        `Violent Crime Rate` = violent_rate,
        `Property Crime Rate` = property_rate,
        `Total Crime Rate` = total_rate)
    }
    
    # In the all-measures state table, identify which denominator is shown
    if (is_state_view && input$crime == "total_rate") {
      dat <- dat %>%
        rename(`Total Crime Reporting Population` = `Reporting Population`)
    }
    
    # Keep only the selected crime counts and rates, retaining column order
    crime_columns <- c(
      "Violent Crimes", "Property Crimes", "Total Crimes",
      "Violent Crime Rate", "Property Crime Rate", "Total Crime Rate"
    )
    
    selected_columns <- switch(
      input$crime,
      violent_rate = c("Violent Crimes", "Violent Crime Rate"),
      property_rate = c("Property Crimes", "Property Crime Rate"),
      total_rate = crime_columns
    )
    
    dat <- dat %>%
      select(-all_of(setdiff(crime_columns, selected_columns)))
    
    # Resolve formatting columns after filtering to avoid stale indices
    rate_cols <- intersect(
      c("Violent Crime Rate", "Property Crime Rate", "Total Crime Rate"),
      names(dat)
    )
    count_cols <- intersect(
      c("Census Population", "Reporting Population",
        "Total Crime Reporting Population", "Violent Crimes", "Property Crimes", "Total Crimes", "Counties"),
      names(dat)
    )
    
    dat <- dat %>%
      mutate(across(all_of(rate_cols), as.numeric))
    
    # DataTables uses zero-based indices. State rows have no COVIND column
    rate_indices <- match(rate_cols, names(dat)) - 1L
    covind_index <- if (is_state_view) -1L else match("COVIND", names(dat)) - 1L
    
    # Use one renderer for both geographic levels, preserving numeric data
    row_style <- JS(sprintf("
      function(row, data) {
        data.forEach(function(value, i) {
          var missing = value === null || value === undefined;
          var cell = $('td', row).eq(i);
          cell.toggleClass('missing-value', missing);
          if (missing) cell.text('N/A');
        });

        var covindIndex = %d;
        var covind = data[covindIndex];
        var zeroCovind = covindIndex >= 0 &&
          covind !== null && covind !== undefined &&
          covind !== '' && Number(covind) === 0;

        [%s].forEach(function(i) {
          var value = data[i];
          var available = value !== null && value !== undefined &&
            value !== '' && isFinite(Number(value));
          $('td', row).eq(i).toggleClass(
            'zero-covind', zeroCovind && available
          );
        });
      }
    ", covind_index, paste(rate_indices, collapse = ", ")))
    
    tbl <- datatable(
      dat, rownames = FALSE, escape = TRUE, selection = "none",
      filter = list(
        position = "top",
        clear = TRUE,
        plain = TRUE
      ),
      callback = JS("
  $(document)
    .off('keydown.minFilter', '#table input')
    .on('keydown.minFilter', '#table input', function(e) {
      if (e.key !== 'Enter') return;

      var input = $(this);
      var cell = input.closest('td');
      var slider = cell.find('[data-min][data-max]');
      if (!slider.length) return;

      var value = input.val().trim();
      if (value === '' || !isFinite(Number(value))) return;

      var min = Number(slider.attr('data-min'));
      var max = Number(slider.attr('data-max'));
      var lower = Math.min(Math.max(Number(value), min), max);

      input.val(lower + ' ... ' + max);
      input.trigger('input').trigger('change').trigger('keyup');
      e.preventDefault();
    });

  // Align the clear filters button with the table filter row
  function positionClearButton() {
    var wrapper = $('#table').closest('.table-wrapper');
    var button = wrapper.find('.clear-filter-btn');

    var filterRow = $(table.table().container())
      .find('.dataTables_scrollHead thead tr, .dt-scroll-head thead tr')
      .filter(':visible')
      .last();

    if (!filterRow.length) return;

    var top = filterRow.offset().top - wrapper.offset().top +
      (filterRow.outerHeight() - button.outerHeight()) / 2;

    button.css('top', top + 'px');
  }

  // Reposition when the table loads, redraws, or resizes
  requestAnimationFrame(positionClearButton);

  table.on('draw.dt', positionClearButton);

  $(window)
    .off('resize.clearFilterPosition')
    .on('resize.clearFilterPosition', positionClearButton);

  return table;"),
      options = list(
        dom = "lrtip",
        pageLength = 50,
        lengthMenu = if (is_state_view) {
          c(10, 25, 50)
        } else {
          c(10, 25, 50, 100)
        },
        scrollX = TRUE,
        deferRender = TRUE,
        columnDefs = list(list(
          targets = "_all",
          defaultContent = "N/A"
        )),
        rowCallback = row_style
      )
    )
    
    # Round displayed values while retaining numerical sorting and filtering
    tbl <- formatRound(tbl, count_cols, digits = 0)
    tbl <- formatRound(tbl, rate_cols, digits = 1)
    
    if (!is_state_view) {
      tbl <- formatRound(tbl, "COVIND", digits = 1)
    }
    
    tbl
  }, server = TRUE)
  
  # Reset all table filters
  observeEvent(input$clear_filters, {
    dataTableProxy("table") %>%
      clearSearch()
  })
  
  # Download all records for the selected geographic area, including raw rates
  output$download <- downloadHandler(
    filename = function() paste0("crime_2016_", gsub(" ", "_", input$state), ".csv"),
    content = function(file) write.csv(selected_data(), file, row.names = FALSE, na = "")
  )
}

# 4. RUN APPLICATION-----------------------------------------
shinyApp(ui, server)