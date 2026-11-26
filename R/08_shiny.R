# ==============================================================================
# 8. INTERACTIVE WEB APPLICATIONS WITH SHINY (bslib + plotly + leaflet)
# ==============================================================================
# OUTLINE:
#   1. The Shiny Mental Model: UI, Server, and the Reactivity Graph
#   2. Global Scope: Package Loading & Data Preparation (Runs ONCE on Startup)
#   3. Modern UI Architecture with bslib: Sidebars, Value Boxes, and Tabs
#   4. Reactive Programming Core: reactive(), req(), and bindEvent()
#   5. Dynamic Outputs: KPIs, Plotly Charts, DT Tables, and CSV Downloads
#   6. High-Performance Mapping: leafletProxy() & Map-Click Interactivity
#   7. Launching the Application: shinyApp(ui, server)
# ==============================================================================
# HOW TO RUN THIS SCRIPT:
#   - In RStudio / Positron: Open this file and click the green "Run App" button
#     in the top-right of the editor pane.
#   - From the R Console:    shiny::runApp("08_shiny_app.R")
# ==============================================================================


# ==============================================================================
# 1. PACKAGE INSTALLATION & LOADING (GLOBAL SCOPE)
# ==============================================================================
# TEACHING NOTE: Everything written BEFORE `ui <- ...` and `server <- ...` runs
# strictly ONCE when the Shiny app starts up. Always load packages, read large
# datasets, and do heavy pre-processing here—NEVER inside `server()`, or every
# new user who opens the webpage will force R to reload the entire dataset!

lop <- c("shiny", "bslib", "data.table", "ggplot2",
         "scales", "viridis", "plotly", "leaflet", "DT")

to_install <- setdiff(x = lop,
                      y = .packages(all.available = TRUE))
if (length(to_install)) install.packages(pkgs = to_install)

invisible(lapply(X = lop,
                 FUN = library,
                 character.only = TRUE))
rm(lop, to_install)


# ==============================================================================
# 2. DATA PREPARATION (GLOBAL SCOPE)
# ==============================================================================
# Load the cleaned CHMI data.table from script 04 if available in your working
# directory. Otherwise, generate a realistic synthetic dataset matching the
# exact same schema so this app runs standalone out-of-the-box.

if (file.exists("chmi_clean.rds")) {
  dt <- readRDS(file = "chmi_clean.rds")
  setDT(dt)
} else {
  set.seed(42)
  stations_ref <- data.table(
    station_id = c("Modletin_21778", "Churanov_11457", "Kocelovice_11487",
                   "Svratouch_11683", "LysaHora_11787", "Pribyslav_11659"),
    location   = c("Modletín", "Churáňov", "Kocelovice",
                   "Svratouch", "Lysá hora", "Přibyslav"),
    region     = c("Kraj Vysočina", "Jihočeský", "Jihočeský",
                   "Pardubický", "Moravskoslezský", "Kraj Vysočina"),
    lon        = c(15.72, 13.61, 13.84, 16.03, 18.45, 15.76),
    lat        = c(49.80, 49.07, 49.47, 49.73, 49.55, 49.58),
    elevation  = c(585, 1118, 519, 737, 1322, 533)
  )
  dates <- seq.Date(from = as.Date("1990-01-01"),
                    to = as.Date("2024-12-01"),
                    by = "month")

  dt <- rbindlist(lapply(X = seq_len(nrow(stations_ref)), FUN = function(i) {
    st <- stations_ref[i]
    n  <- length(dates)
    yr <- as.integer(format(dates, "%Y"))
    rbind(
      data.table(st, date = dates, year = yr, variable = "rain", unit = "mm",
                 val = round(rgamma(n, shape = 2.5, scale = 25 + st$elevation / 40), 1)),
      data.table(st, date = dates, year = yr, variable = "pH", unit = "pH",
                 val = round(pmin(7.2, 4.3 + (yr - 1990) * 0.045 + rnorm(n, 0, 0.35)), 2)),
      data.table(st, date = dates, year = yr, variable = "SO4(2-)", unit = "ug/l",
                 val = round(pmax(150, 4500 * exp(-0.07 * (yr - 1990)) + rnorm(n, 0, 350)), 0))
    )
  }))
}

# Pre-compute static UI choices in global scope
available_vars    <- sort(unique(as.character(dt$variable)))
available_regions <- sort(unique(as.character(dt$region)))
available_locs    <- sort(unique(as.character(dt$location)))
min_year          <- min(dt$year, na.rm = TRUE)
max_year          <- max(dt$year, na.rm = TRUE)


# ==============================================================================
# 3. THE SHINY MENTAL MODEL & USER INTERFACE (UI)
# ==============================================================================
#
#   THE REACTIVITY GRAPH:
#
#      [ INPUTS ]           [ REACTIVE EXPRESSIONS ]          [ OUTPUTS ]
#    input$variable   --->     filtered_dt()         --->  output$trend_plot
#    input$regions    --->   (cached, lazy eval)     --->  output$station_map
#    input$year_range --->                           --->  output$data_table
#
#   - UI     : Defines WHAT the user sees (HTML layout, inputs, output placeholders).
#   - SERVER : Defines HOW inputs are transformed into outputs in R.
#   - Every `*Output("my_id")` in the UI MUST match `output$my_id <- render*({...})`
#     in the Server.

ui <- page_sidebar(
  title = "CHMI Wet Deposition Explorer",
  theme = bs_theme(version = 5, bootswatch = "cosmo"),

  # --- SIDEBAR: USER CONTROLS (INPUTS) ---
  sidebar = sidebar(
    width = 300,
    title = "Filter Controls",

    # 1. Dropdown selector for the analyte/variable
    selectInput(
      inputId  = "variable",
      label    = "1. Select Analyte / Variable:",
      choices  = available_vars,
      selected = "SO4(2-)"
    ),

    # 2. Checkboxes for administrative regions
    checkboxGroupInput(
      inputId  = "regions",
      label    = "2. Administrative Regions:",
      choices  = available_regions,
      selected = available_regions
    ),

    # 3. Dual-handle slider for time window
    sliderInput(
      inputId = "year_range",
      label   = "3. Year Range:",
      min     = min_year,
      max     = max_year,
      value   = c(min_year, max_year),
      sep     = ""  # Removes comma formatting from years (e.g., 2000 instead of 2,000)
    ),

    # 4. Single-station focus selector (also updated when clicking the Leaflet map!)
    selectInput(
      inputId  = "focus_station",
      label    = "4. Focus Station (or click map):",
      choices  = available_locs,
      selected = available_locs[1]
    ),

    hr(),

    # 5. Action button to reset all filters (triggers observeEvent in server)
    actionButton(
      inputId = "reset_btn",
      label   = "Reset All Filters",
      icon    = icon("rotate-left"),
      class   = "btn-outline-secondary w-100 mb-2"
    ),

    # 6. Download button wired to downloadHandler() in server
    downloadButton(
      outputId = "download_csv",
      label    = "Download Filtered CSV",
      class    = "btn-primary w-100"
    )
  ),

  # --- MAIN PANEL: KPI VALUE BOXES ---
  # layout_columns() places cards cleanly side-by-side on a responsive 12-col grid.
  layout_columns(
    fill = FALSE,
    value_box(
      title    = "Filtered Observations",
      value    = textOutput(outputId = "kpi_obs"),
      theme    = "primary",
      showcase = icon("database")
    ),
    value_box(
      title    = "Active Stations",
      value    = textOutput(outputId = "kpi_stations"),
      theme    = "info",
      showcase = icon("location-dot")
    ),
    value_box(
      title    = "Mean Value",
      value    = textOutput(outputId = "kpi_mean"),
      theme    = "success",
      showcase = icon("chart-line")
    )
  ),

  # --- MAIN PANEL: TABBED INTERACTIVE VIEWS ---
  navset_card_tab(
    full_screen = TRUE,  # Adds an expand-to-fullscreen icon on the card

    # TAB 1: Interactive Regional Trend (Plotly)
    nav_panel(
      title = "Regional Trends (Plotly)",
      icon  = icon("chart-area"),
      plotlyOutput(outputId = "trend_plot", height = "460px")
    ),

    # TAB 2: Interactive Station Map (Leaflet) + Click-to-Inspect
    nav_panel(
      title = "Station Map (Leaflet)",
      icon  = icon("map-location-dot"),
      layout_columns(
        col_widths = c(7, 5),
        card(
          card_header("Click any station marker to inspect its time series"),
          leafletOutput(outputId = "station_map", height = "430px")
        ),
        card(
          card_header(textOutput(outputId = "focus_header")),
          plotlyOutput(outputId = "station_plot", height = "430px")
        )
      )
    ),

    # TAB 3: Searchable, Sortable Data Table (DT)
    nav_panel(
      title = "Data Explorer (DT)",
      icon  = icon("table"),
      DTOutput(outputId = "data_table")
    )
  )
)


# ==============================================================================
# 4. SERVER LOGIC (REACTIVITY ENGINE)
# ==============================================================================
# Unlike global scope, `server()` runs ONCE PER USER SESSION. Every browser tab
# gets its own isolated `input`, `output`, and `session` objects.

server <- function(input, output, session) {

  # ----------------------------------------------------------------------------
  # A. REACTIVE EXPRESSIONS (CACHED DATA PIPELINES)
  # ----------------------------------------------------------------------------
  # PRO-TIP: Never repeat the same filtering code inside multiple `render*()`
  # blocks. Wrap it in `reactive({...})` once! Shiny caches the result and only
  # recomputes it when one of the referenced `input$*` values actually changes.
  #
  # Note: Inside the server, you call a reactive like a function: `filtered_dt()`.

  filtered_dt <- reactive({
    # DEFENSIVE PROGRAMMING WITH req():
    # If the user unchecks ALL regions, `input$regions` becomes NULL.
    # `req()` silently pauses downstream outputs instead of flashing a red error!
    req(input$variable, input$regions, input$year_range)

    dt[variable == input$variable &
         region %chin% input$regions &
         year %between% input$year_range]
  })

  # Derived reactive: Station-level spatial summary for the Leaflet map
  station_summary <- reactive({
    d <- filtered_dt()
    req(nrow(d) > 0)

    d[lon > 0 & lat > 0,
      .(mean_val  = round(mean(val, na.rm = TRUE), 2),
        max_val   = round(max(val, na.rm = TRUE), 2),
        n_obs     = .N,
        region    = region[1],
        elevation = elevation[1],
        lon       = lon[1],
        lat       = lat[1]),
      by = location]
  })


  # ----------------------------------------------------------------------------
  # B. KPI VALUE BOX OUTPUTS
  # ----------------------------------------------------------------------------

  output$kpi_obs <- renderText({
    comma(nrow(filtered_dt()))
  })

  output$kpi_stations <- renderText({
    uniqueN(filtered_dt()$location)
  })

  output$kpi_mean <- renderText({
    d <- filtered_dt()
    req(nrow(d) > 0)
    unit_lbl <- if ("unit" %in% names(d)) unique(d$unit)[1] else ""
    paste(round(mean(d$val, na.rm = TRUE), 2), unit_lbl)
  })


  # ----------------------------------------------------------------------------
  # C. PLOTLY OUTPUT 1: REGIONAL ANNUAL TRENDS
  # ----------------------------------------------------------------------------

  output$trend_plot <- renderPlotly({
    d <- filtered_dt()
    req(nrow(d) > 0)

    agg <- d[, .(mean_val = round(mean(val, na.rm = TRUE), 2),
                 n_obs    = .N),
             by = .(region, year)]

    p <- ggplot(data = agg,
                mapping = aes(x = year,
                              y = mean_val,
                              color = region,
                              group = region,
                              text = paste0("<b>Region:</b> ", region,
                                            "<br><b>Year:</b> ", year,
                                            "<br><b>Mean ", input$variable, ":</b> ", mean_val,
                                            "<br><b>Samples:</b> ", n_obs))) +
      geom_line(linewidth = 0.9, alpha = 0.85) +
      geom_point(size = 1.8) +
      scale_color_viridis_d(option = "turbo", name = "Region") +
      scale_y_continuous(labels = label_comma()) +
      labs(title = paste("Annual Mean", input$variable, "by Region"),
           x = "Year",
           y = input$variable) +
      theme_minimal()

    ggplotly(p = p, tooltip = "text") |>
      layout(hovermode = "closest")
  })


  # ----------------------------------------------------------------------------
  # D. LEAFLET MAP WITH leafletProxy() & CLICK INTERACTIVITY
  # ----------------------------------------------------------------------------
  # TEACHING GOTCHA: Do NOT put changing markers inside `renderLeaflet()`!
  # If you do, every slider drag destroys and redraws the entire map, resetting
  # the user's zoom level and pan position.
  #
  # SOLUTION:
  #   1. `renderLeaflet()` draws ONLY the static basemap ONCE.
  #   2. `observe()` + `leafletProxy()` updates ONLY the markers and legend.

  output$station_map <- renderLeaflet({
    leaflet() |>
      addProviderTiles(provider = providers$CartoDB.Positron) |>
      setView(lng = 15.5, lat = 49.8, zoom = 7)
  })

  observe({
    st <- station_summary()

    pal <- colorNumeric(palette = "viridis",
                        domain  = st$mean_val,
                        reverse = TRUE)

    popups <- paste0(
      "<strong>", st$location, "</strong> (", st$region, ")<br/>",
      "<b>Elevation:</b> ", st$elevation, " m<br/>",
      "<b>Mean ", input$variable, ":</b> ", st$mean_val, "<br/>",
      "<b>Max ", input$variable, ":</b> ", st$max_val, "<br/>",
      "<b>Samples:</b> ", st$n_obs
    )

    leafletProxy(mapId = "station_map", data = st) |>
      clearMarkers() |>
      clearControls() |>
      addCircleMarkers(
        lng         = ~lon,
        lat         = ~lat,
        layerId     = ~location,  # CRITICAL: Sends `location` back on click!
        radius      = ~scales::rescale(elevation, to = c(7, 15)),
        fillColor   = ~pal(mean_val),
        color       = "#222222",
        weight      = 1.2,
        fillOpacity = 0.85,
        popup       = popups,
        label       = ~paste0(location, ": ", mean_val)
      ) |>
      addLegend(position = "bottomright",
                pal      = pal,
                values   = ~mean_val,
                title    = paste("Mean", input$variable),
                opacity  = 0.9)
  })

  # BI-DIRECTIONAL INTERACTION: Listen for clicks on Leaflet circle markers!
  # Leaflet automatically creates an input named `<mapId>_marker_click`.
  observeEvent(eventExpr = input$station_map_marker_click, {
    click <- input$station_map_marker_click
    req(click$id)

    # Programmatically sync the sidebar dropdown to the clicked station
    updateSelectInput(session  = session,
                      inputId  = "focus_station",
                      selected = click$id)
  })


  # ----------------------------------------------------------------------------
  # E. PLOTLY OUTPUT 2: SINGLE-STATION FOCUS CHART (LINKED TO MAP CLICKS)
  # ----------------------------------------------------------------------------

  output$focus_header <- renderText({
    paste("Time Series:", input$focus_station, "—", input$variable)
  })

  output$station_plot <- renderPlotly({
    req(input$focus_station, input$variable, input$year_range)

    st_dt <- dt[location == input$focus_station &
                  variable == input$variable &
                  year %between% input$year_range]
    req(nrow(st_dt) > 0)

    p <- ggplot(data = st_dt,
                mapping = aes(x = date, y = val)) +
      geom_col(fill = "#3498db", alpha = 0.85) +
      labs(x = "Date", y = input$variable) +
      theme_minimal()

    ggplotly(p = p)
  })


  # ----------------------------------------------------------------------------
  # F. INTERACTIVE TABLE (DT)
  # ----------------------------------------------------------------------------

  output$data_table <- renderDT({
    datatable(
      data     = filtered_dt()[, .(date, location, region, elevation, variable, val)],
      filter   = "top",
      rownames = FALSE,
      options  = list(pageLength = 12, scrollX = TRUE)
    )
  })


  # ----------------------------------------------------------------------------
  # G. SIDE EFFECTS: RESET BUTTON & CSV DOWNLOAD HANDLER
  # ----------------------------------------------------------------------------

  # observeEvent() executes a side effect ONLY when `input$reset_btn` is clicked
  observeEvent(eventExpr = input$reset_btn, {
    updateSelectInput(session, "variable", selected = "SO4(2-)")
    updateCheckboxGroupInput(session, "regions", selected = available_regions)
    updateSliderInput(session, "year_range", value = c(min_year, max_year))
    updateSelectInput(session, "focus_station", selected = available_locs[1])
  })

  # downloadHandler() streams the current reactive data.table to the user's browser
  output$download_csv <- downloadHandler(
    filename = function() {
      paste0("chmi_", gsub("[^A-Za-z0-9]", "_", input$variable), "_", Sys.Date(), ".csv")
    },
    content = function(file) {
      fwrite(x = filtered_dt(), file = file)
    }
  )
}


# ==============================================================================
# 5. LAUNCH THE SHINY APPLICATION
# ==============================================================================

shinyApp(ui = ui, server = server)
