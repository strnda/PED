# Load required packages
library(shiny)
library(bslib)
library(data.table)
library(ggplot2)
library(scales)
library(plotly)
library(leaflet)
library(DT)

# Paths
project_dir <- "D:/unive/WS-2026-2027/environmenta data/shiny_app"
output_dir <- file.path(project_dir, "output")
if (!dir.exists(output_dir)) dir.create(output_dir)

# Load thesis dataset
dt <- fread(file.path(project_dir, "input", "Data_1998_2018.csv"))
dt[, date := as.IDate(date)]

# Coordinates for the 14 Czech regions (WGS84 for leaflet)
region_coords <- data.table(
  region = c("Prague", "Central-Bohemian", "South-Bohemian", "Pilsen",
             "Karlovy-Vary", "Usti", "Liberec", "Hradec-Kralove",
             "Pardubice", "Vysocina", "South-Moravian", "Olomouc",
             "Zlin", "Moravian-Silesian"),
  lat = c(50.0755, 49.97, 49.00, 49.65, 50.15, 50.55, 50.73,
          50.35, 49.95, 49.45, 49.10, 49.70, 49.22, 49.82),
  lon = c(14.4378, 14.50, 14.35, 13.38, 12.75, 13.90, 15.05,
          15.83, 16.20, 15.65, 16.61, 17.25, 17.67, 18.26)
)
dt <- merge(dt, region_coords, by = "region", all.x = TRUE)

# Dropdown choices
env_vars <- c(
  "Mean temp (C)" = "tmean",
  "Min temp (C)" = "tmin",
  "Max temp (C)" = "tmax",
  "PM10 (ug/m3)" = "pm10",
  "PM2.5 (ug/m3)" = "pm25",
  "O3 (ug/m3)" = "o3",
  "NO2 (ug/m3)" = "no2",
  "SO2 (ug/m3)" = "so2",
  "CO (ug/m3)" = "co",
  "EAQI" = "eaqi"
)

mort_vars <- c(
  "All-cause" = "mort_all",
  "Age 0-64" = "mort_0_64",
  "Age 65-74" = "mort_65_74",
  "Age 75-84" = "mort_75_84",
  "Age 85+" = "mort_85plus"
)

regions_list <- sort(unique(dt$region))
yr_min <- min(dt$year, na.rm = TRUE)
yr_max <- max(dt$year, na.rm = TRUE)


# UI
ui <- page_sidebar(
  title = "Mortality, Temperature & Air Pollution in Czechia (1998-2018)",
  theme = bs_theme(version = 5, bootswatch = "cosmo"),
  
  sidebar = sidebar(
    width = 290,
    selectInput("env_var", "Environmental variable:", env_vars, selected = "pm10"),
    selectInput("mort_var", "Mortality group:", mort_vars, selected = "mort_all"),
    sliderInput("years", "Year range:", min = yr_min, max = yr_max,
                value = c(yr_min, yr_max), sep = ""),
    selectInput("regions", "Regions:", regions_list,
                selected = c("Prague", "Moravian-Silesian", "South-Moravian", "Usti"),
                multiple = TRUE),
    selectInput("focus_reg", "Focus region (or click map):", regions_list,
                selected = "Prague"),
    hr(),
    actionButton("reset", "Reset filters", class = "btn-outline-secondary w-100 mb-2"),
    downloadButton("dl_csv", "Download CSV", class = "btn-primary w-100")
  ),
  
  layout_columns(
    fill = FALSE,
    value_box("Rows", textOutput("n_rows"), theme = "primary"),
    value_box("Total deaths", textOutput("tot_deaths"), theme = "danger"),
    value_box("Mean value", textOutput("mean_env"), theme = "info")
  ),
  
  navset_card_tab(
    full_screen = TRUE,
    nav_panel(
      "Trends & Relationship",
      layout_columns(
        col_widths = c(7, 5),
        card(card_header("Annual trend by region"), plotlyOutput("trend_plot", height = "420px")),
        card(card_header("Monthly exposure vs mortality"), plotlyOutput("scatter_plot", height = "420px"))
      )
    ),
    nav_panel(
      "Map",
      layout_columns(
        col_widths = c(7, 5),
        card(card_header("Click a region marker"), leafletOutput("map", height = "420px")),
        card(card_header(textOutput("focus_title")), plotlyOutput("focus_plot", height = "420px"))
      )
    ),
    nav_panel(
      "Data",
      DTOutput("table")
    )
  )
)


# Server
server <- function(input, output, session) {
  
  # Filter main dataset once
  filt_dt <- reactive({
    req(input$regions, input$years, input$env_var, input$mort_var)
    dt[region %chin% input$regions & year %between% input$years]
  })
  
  # Regional summary for leaflet map
  map_dt <- reactive({
    req(input$years, input$env_var, input$mort_var)
    ev <- input$env_var
    mv <- input$mort_var
    
    dt[year %between% input$years, .(
      mean_val = round(mean(get(ev), na.rm = TRUE), 2),
      deaths = sum(get(mv), na.rm = TRUE),
      lat = lat[1],
      lon = lon[1]
    ), by = region]
  })
  
  # KPI boxes
  output$n_rows <- renderText(comma(nrow(filt_dt())))
  output$tot_deaths <- renderText(comma(sum(filt_dt()[[input$mort_var]], na.rm = TRUE)))
  output$mean_env <- renderText(round(mean(filt_dt()[[input$env_var]], na.rm = TRUE), 2))
  
  # Annual trend chart
  output$trend_plot <- renderPlotly({
    d <- filt_dt()
    req(nrow(d) > 0)
    ev <- input$env_var
    
    agg <- d[, .(val = round(mean(get(ev), na.rm = TRUE), 2)),
             by = .(region, year)][!is.nan(val)]
    
    p <- ggplot(agg, aes(x = year, y = val, color = region, group = region)) +
      geom_line(linewidth = 0.8) +
      geom_point(size = 1.5) +
      scale_color_viridis_d(option = "turbo") +
      labs(x = "Year", y = ev, color = "Region") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # Monthly scatter plot
  output$scatter_plot <- renderPlotly({
    d <- filt_dt()
    req(nrow(d) > 0)
    ev <- input$env_var
    mv <- input$mort_var
    
    m_dt <- d[, .(x_val = mean(get(ev), na.rm = TRUE),
                  y_val = mean(get(mv), na.rm = TRUE)),
              by = .(region, year, month)][!is.nan(x_val)]
    
    p <- ggplot(m_dt, aes(x = x_val, y = y_val, color = region)) +
      geom_point(alpha = 0.45, size = 1.4) +
      geom_smooth(method = "loess", se = FALSE, linewidth = 0.8) +
      scale_color_viridis_d(option = "turbo") +
      labs(x = ev, y = paste("Mean daily", mv)) +
      theme_minimal() +
      theme(legend.position = "none")
    
    ggplotly(p)
  })
  
  # Leaflet map with free OpenStreetMap tiles
  output$map <- renderLeaflet({
    ms <- map_dt()
    req(nrow(ms) > 0)
    
    pal <- colorNumeric("viridis", domain = ms$mean_val, reverse = TRUE)
    pop <- paste0("<b>", ms$region, "</b><br>",
                  "Mean ", input$env_var, ": ", ms$mean_val, "<br>",
                  "Total deaths: ", comma(ms$deaths))
    
    leaflet(ms) |>
      addTiles() |>
      setView(lng = 15.5, lat = 49.8, zoom = 7) |>
      addCircleMarkers(
        lng = ~lon, lat = ~lat, layerId = ~region,
        radius = ~rescale(deaths, to = c(8, 20)),
        fillColor = ~pal(mean_val), color = "#333333",
        weight = 1, fillOpacity = 0.85,
        popup = pop, label = ~region
      ) |>
      addLegend("bottomright", pal = pal, values = ~mean_val,
                title = input$env_var, opacity = 0.85)
  })
  
  # Update dropdown when user clicks a map marker
  observeEvent(input$map_marker_click, {
    req(input$map_marker_click$id)
    updateSelectInput(session, "focus_reg", selected = input$map_marker_click$id)
  })
  
  # Focus region time series
  output$focus_title <- renderText(paste("Monthly series:", input$focus_reg))
  
  output$focus_plot <- renderPlotly({
    req(input$focus_reg, input$env_var, input$years)
    ev <- input$env_var
    
    f_dt <- dt[region == input$focus_reg & year %between% input$years,
               .(val = round(mean(get(ev), na.rm = TRUE), 2)),
               by = .(year, month)][!is.nan(val)]
    f_dt[, ym := as.Date(sprintf("%d-%02d-01", year, month))]
    req(nrow(f_dt) > 0)
    
    p <- ggplot(f_dt, aes(x = ym, y = val)) +
      geom_line(color = "#2980b9", linewidth = 0.7) +
      labs(x = "Date", y = ev) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # Data table with rounded decimals
  output$table <- renderDT({
    cols <- c("date", "region", "mort_all", "mort_0_64", "mort_65_74",
              "mort_75_84", "mort_85plus", "tmean", "pm10", "pm25", "o3", "eaqi")
    datatable(filt_dt()[, ..cols], filter = "top", rownames = FALSE,
              options = list(pageLength = 12, scrollX = TRUE)) |>
      formatRound(columns = c("tmean", "pm10", "pm25", "o3"), digits = 2)
  })
  
  # Reset filters
  observeEvent(input$reset, {
    updateSelectInput(session, "env_var", selected = "pm10")
    updateSelectInput(session, "mort_var", selected = "mort_all")
    updateSliderInput(session, "years", value = c(yr_min, yr_max))
    updateSelectInput(session, "regions",
                      selected = c("Prague", "Moravian-Silesian", "South-Moravian", "Usti"))
    updateSelectInput(session, "focus_reg", selected = "Prague")
  })
  
  # Download filtered data
  output$dl_csv <- downloadHandler(
    filename = function() paste0("czechia_", input$env_var, ".csv"),
    content = function(file) fwrite(filt_dt(), file)
  )
}

shinyApp(ui = ui, server = server)