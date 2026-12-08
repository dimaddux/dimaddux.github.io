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
# Restrict the dashboard (not the source files) to the lower 48 and D.C.
# Calculate combined crime totals and rates without treating missing counts as zero
prepare_counties <- function(dat) {
  dat %>%
    filter(!is.na(state), !state %in% c("Alaska", "Hawaii")) %>%
    mutate(
      total_total = violent_total + property_total,
      total_rate = if_else(CPOPCRIM > 0,
                           total_total / CPOPCRIM * 100000, NA_real_),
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
# No reporting-completeness or population-coverage cutoff is applied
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
# Use projected coordinates for the geometric union, then return to WGS84
state_map <- county_map %>%
  filter(!is.na(state)) %>%
  select(state) %>%
  st_transform(2163) %>%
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

# Full national extent and a small margin for coastlines and map controls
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
    .leaflet .legend i {
        float: none;
        flex-shrink: 0;
        margin-right: 6px;
    }
    .table-wrapper {
    position: relative;
    padding-left: 36px;
    }
    .leaflet .legend {
        font-size: 11px;
        line-height: 15px;
        padding: 6px 8px;
    }
        .leaflet .legend i {
        width: 12px;
        height: 12px;
        margin-right: 5px;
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
    color: #B0B0B0;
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
      helpText("Gray polygons indicate unavailable crime rates."),
      helpText("COVIND (0–100) represents the proportion of county data that is reported for a given year."),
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
        tabPanel("Methodology", value = "methodology",
                 h3("Data sources"),
                 tags$p(tags$a("ICPSR Study 37059, Part 4: Crimes Reported",
                               href = "https://doi.org/10.3886/ICPSR37059",
                               target = "_blank"),
                        " — FBI UCR data processed by ICPSR for research."),
                 p("Supplementary population: US Census 2010–2020 intercensal estimates for 2016. Geography: 2016 Census county boundaries."),
                 h3("Crime definitions"),
                 p("Violent crime: murder, rape, robbery and aggravated assault."),
                 p("Property crime: burglary, larceny, motor vehicle theft and arson. This differs from the published ICPSR PROPERTY total."),
                 p("Total crime: violent crime plus property crime, including arson."),
                 h3("Rates and missing data"),
                 p("County rates divide offense totals by CPOPCRIM and multiply by 100,000. Rates are unavailable when reporting population is zero or missing, or required offense counts are missing."),
                 p("State rates aggregate counts and reporting populations from counties with calculable rates. They are not official statewide FBI estimates. Special jurisdictions are excluded from the county-based aggregation."),
                 p("No additional imputation or coverage-based exclusions are applied. ICPSR estimates may include adjustments for incomplete reporting and geographic allocation."),
                 p("COVIND measures population-weighted reporting completeness. An asterisk marks an available county rate with COVIND = 0. The population coverage ratio compares UCR reporting population with Census population; it is approximate and may exceed 100%."),
                 p("Rates may not represent the entire county or state population. Rates for small reporting populations may be unstable. State and county maps use separate national color scales."),
                 p("Geographic scope: the contiguous 48 states and Washington, D.C. Alaska and Hawaii are excluded from maps, tables, downloads and color scales. D.C. is excluded from the state-level color scale."),
                 p("Total state crime rates use the counties with both offense totals available and a positive reporting population. If contributing counties differ by crime type, the combined rate need not equal the sum of separately calculated state rates.")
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
    crime_prefix <- sub("_rate$", "", input$crime)
    
    # Leave other states visible and clickable in the county view
    # Neutral outlines/fill are not part of the county crime color scale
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
      details <- NULL
    } else {
      pal <- county_palettes[[input$crime]]
      legend_values <- county_data[[input$crime]]
      location <- paste(dat$county, sep = ", ")
      ids <- paste0("county:", dat$fips)
      rate_text <- dat[[paste0(input$crime, "_label")]]
      rate_text[is.na(rate_text)] <- "N/A"
      details <- paste0("<br>Reporting population: ", fmt(dat$CPOPCRIM),
                        "<br>COVIND: ", fmt(dat$COVIND, 1))
    }
    
    # Add crime rates, population figures and reporting information to popups
    popup_text <- paste0("<b>", htmltools::htmlEscape(location), "</b>",
                         "<br>", crime_label(), ": ", rate_text,
                         " per 100,000<br>Census population: ", fmt(dat$census_population),
                         details)
    
    proxy <- proxy %>%
      addPolygons(data = dat, layerId = ids,
                  fillColor = pal(values), fillOpacity = 0.8,
                  color = "#666666", weight = 0.5, opacity = 1,
                  smoothFactor = 1,
                  popup = if (input$state == "All") NULL else popup_text,
                  label = if (input$state == "All") {
                    lapply(paste0("<b>", htmltools::htmlEscape(location), "</b>: ", rate_text), htmltools::HTML)
                  } else {
                    paste0(location, ": ", rate_text)
                  },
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
  
  # Display all three crime types in the table regardless of the map selection
  # DT renderers preserve numeric sorting while adding asterisks to display text
  output$table <- renderDT({
    dat <- selected_data()
    validate(need(!is.null(dat) && nrow(dat) > 0, "No data available."))
    
    if (input$state == "All") {
      dat <- dat %>% transmute(
        State = state,
        `Census Population` = census_population,
        `Reporting Population` = total_population,
        `Violent Crimes` = violent_total,
        `Property Crimes` = property_total,
        `Total Crimes` = total_total,
        `Violent Crime Rate` = violent_rate,
        `Property Crime Rate` = property_rate,
        `Total Crime Rate` = total_rate,
        Counties = counties)
      defs <- list()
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
      defs <- list()
    }
    
    rate_cols <- c(
      "Violent Crime Rate",
      "Property Crime Rate",
      "Total Crime Rate"
    )
    
    dat <- dat %>%
      mutate(across(all_of(rate_cols), as.numeric))
    
    tbl <- datatable(
      dat, rownames = FALSE, escape = TRUE,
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

  return table;"),
      options = list(
        dom = "lrtip",
        pageLength = 50,
        lengthMenu = if (input$state == "All") {
          c(10, 25, 50)
        } else {
          c(10, 25, 50, 100)
        },
        scrollX = TRUE,
        deferRender = TRUE,
        columnDefs = c(
          defs,
          list(list(
            targets = "_all",
            defaultContent = "N/A"
          ))
        ),
        rowCallback = if (input$state != "All") {
          JS("
    function(row, data) {
      // Display and style missing values
      data.forEach(function(value, i) {
        var missing = value === null || value === undefined;
        var cell = $('td', row).eq(i);
        cell.toggleClass('missing-value', missing);
        if (missing) {
          cell.text('N/A');
        }
      });

      // Add asterisks when COVIND equals zero
      [7, 8, 9].forEach(function(i) {
        $('td', row).eq(i).toggleClass(
          'zero-covind',
          data[3] !== null &&
          data[3] !== '' &&
          Number(data[3]) === 0 &&
          data[i] !== null &&
          data[i] !== '' &&
          isFinite(Number(data[i]))
        );
      });
    }
  ")
        } else {
          JS("
    function(row, data) {
      // Display and style missing values
      data.forEach(function(value, i) {
        var missing = value === null || value === undefined;
        var cell = $('td', row).eq(i);
        cell.toggleClass('missing-value', missing);
        if (missing) {
          cell.text('N/A');
        }
      });
    }
  ")
        }
      )
    )
    
    # Format population and offense counts
    count_cols <- c(
      "Census Population",
      "Reporting Population",
      "Violent Crimes",
      "Property Crimes",
      "Total Crimes"
    )
    
    tbl <- formatRound(tbl, count_cols, digits = 0)
    
    # Format crime rates
    tbl <- formatRound(tbl, rate_cols, digits = 1)
    
    # Apply geographic-level-specific formatting
    if (input$state == "All") {
      tbl <- formatRound(tbl, "Counties", digits = 0)
    } else {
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