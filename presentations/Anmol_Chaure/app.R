# SHINY APP: salmonellosis eu dashboard 
# Country weather = climate (ERA5 temperature and precipitation) for one year
# case count data    = salmonellosis cases for one year
#
# data sources (both free and public):
#   cases:   ECDC annual epidemiological reports 2018 + 2023 - salmonellosis, Table 1
#            (confirmed cases + rate per 100,000; TESSy data). 
#            Had to scrap values from the report PDFs as ECDC surveillance atlas isnt working.
#   climate: ERA5 reanalysis via the Open-Meteo Historical Weather API
#            (no API key for non-commercial use)
#            https://open-meteo.com/en/docs/historical-weather-api
#

rm(list = ls())

# ==============================================================================
# config
# ==============================================================================
cases_csv <- "data/ecdc_cases_2014_2023.csv"

# ERA5 download is cached here, so it only runs on first launch
climate_cache <- "data/era5_country_yearly.rds"


library(shiny)
library(bslib)
library(bsicons)
library(data.table)
library(leaflet)
library(jsonlite)
library(giscoR)
library(sf)
library(countrycode)
library(plotly)
library(DT)


# ==============================================================================
# data  
# ==============================================================================

# case count table
cases_y <- fread(cases_csv)[, .(disease, code, year = as.integer(year),
                                cases = as.numeric(cases),
                                rate  = as.numeric(rate))]
#names(cases_y)
# [1] "code"  "year"  "cases" "rate" 


# relative cases 
cases_y[, cases_rel := cases / mean(cases, na.rm = TRUE), by = .(disease, code)]
# names(cases_y)
# [1] "code"      "year"      "cases"     "rate"     
# [5] "cases_rel"




# building country polygons 
# resolution = "20" 
shp <- gisco_get_countries(country = unique(cases_y$code),
                           resolution = "20", epsg = "4326")
shp <- st_make_valid(shp)
shp$code <- shp$CNTR_ID
shp$name <- countrycode(shp$code, "eurostat", "country.name")
xy <- st_coordinates(suppressWarnings(st_point_on_surface(shp)))
shp$lon <- xy[, 1]
shp$lat <- xy[, 2]

years <- sort(unique(cases_y$year))





#caching era5 from open meteo
get_era5_point <- function(code, lat, lon, y0, y1) {
  url <- paste0(
    "https://archive-api.open-meteo.com/v1/archive",
    "?latitude=", round(lat, 3), "&longitude=", round(lon, 3),
    "&start_date=", y0, "-01-01&end_date=", y1, "-12-31",
    "&daily=temperature_2m_mean,precipitation_sum",
    "&models=era5&timezone=UTC")
  j <- fromJSON(url)
  d <- data.table(date = as.Date(j$daily$time),
                  tmean = as.numeric(j$daily$temperature_2m_mean),
                  prec  = as.numeric(j$daily$precipitation_sum))
  d[, .(temperature   = mean(tmean, na.rm = TRUE),       # °c, annual mean
        precipitation = sum(prec, na.rm = TRUE) / 52),   # mm per week
    by = .(year = as.integer(format(date, "%Y")))][, code := code][]
}


# solves the missing countries issue
climate_y <- if (file.exists(climate_cache)) readRDS(climate_cache) else
  data.table(year = integer(), temperature = numeric(),
             precipitation = numeric(), code = character())

y_end   <- min(max(years), as.integer(format(Sys.Date(), "%Y")) - 1)  # full years only
missing <- setdiff(shp$code, climate_y$code)

if (length(missing)) {
  message("downloading ", length(missing), " countries: ",
          paste(missing, collapse = ", "))
  dir.create(dirname(climate_cache), showWarnings = FALSE, recursive = TRUE)
  
  for (cc in missing) {
    i <- which(shp$code == cc)
    for (attempt in 1:4) {               # retry
      res <- tryCatch(get_era5_point(cc, shp$lat[i], shp$lon[i],
                                     min(years), y_end),
                      error = function(e) e)
      if (!inherits(res, "error")) break
      wait <- 30 * attempt
      message("  ", cc, " failed (", conditionMessage(res), "). Waiting ",
              wait, " s, attempt ", attempt, "/4")
      Sys.sleep(wait)
    }
    if (inherits(res, "error")) {
      message("  ", cc, " skipped - run the app again later to retry")
    } else {
      climate_y <- rbind(climate_y, res, use.names = TRUE)
      saveRDS(climate_y, climate_cache)  # saves after every country
      message("  ", cc, " ok")
    }
    Sys.sleep(3)                         # spacing between countries
  }
}

still_missing <- setdiff(shp$code, climate_y$code)
if (length(still_missing))
  warning("no data for", paste(still_missing, collapse = ", "))

# merge case count and weather data
yearly <- merge(cases_y, climate_y, by = c("code", "year"), all = TRUE)



# extravting country names
yearly <- merge(yearly, st_drop_geometry(shp)[, c("code", "name")],
                by = "code", all.x = TRUE)
setorder(yearly, code, year)

DEFAULT_COUNTRY <- if ("CZ" %in% shp$code) "CZ" else shp$code[1]


# final UI 
# components : 
#
# 
ui <- page_sidebar(
  title = span("Foodborne Zoonoses across EU explorer",
               style = "font-size: 1rem; font-weight: 600;"),
  theme = bs_theme(version = 5, bootswatch = "cosmo", font_scale = 0.9),
  window_title = "salm dashboard",
  fillable = FALSE,            # page scroll
  
  sidebar = sidebar(
    width = 280,
    open = list(desktop = "open", mobile = "closed"),
    sliderInput("year", "Year:",
                min = min(years), max = max(years), value = max(years),
                step = 1, sep = "", animate = TRUE),
    selectInput("climate_var", "Country colour (climate):",
                choices = c("Temperature (°C)"        = "temperature",
                            "Precipitation (mm/week)" = "precipitation")),
    selectInput("disease", "Cases:",
                choices = c("Salmonellosis", "Campylobacteriosis")),
    selectInput("bubble_mode", "size of circles (cases):",
                choices = c("Cases vs country's own average" = "rel",
                            "Rate per 100,000"               = "rate",
                            "Absolute cases"                 = "abs")),
    hr()
  ),
  
  # kpi for selected year + country
  layout_columns(
    fill = FALSE,
    value_box(title = "EU/EEA confirmed cases", value = textOutput("kpi_cases"),
              showcase = bs_icon("virus"), theme = "danger"),
    value_box(title = "Mean temperature (all countries)",
              value = textOutput("kpi_temp"),
              showcase = bs_icon("thermometer-half"), theme = "warning"),
    value_box(title = "Countries reporting", value = textOutput("kpi_n"),
              showcase = bs_icon("globe-europe-africa"), theme = "primary")
  ),
  
  #  ===== map ====
  card(full_screen = TRUE, height = 480,
       card_header(textOutput("map_title", inline = TRUE)),
       card_body(padding = 0, leafletOutput("map", height = "100%"))),
  
  # === line chart/ yearly plot ===
  layout_columns(
    col_widths = c(7, 5),
    card(full_screen = TRUE, height = 520,
         card_header(textOutput("country_title", inline = TRUE)),
         card_body(plotlyOutput("trend_plot", height = "100%"))),
    card(full_screen = TRUE, height = 520,
         card_header(class = "d-flex justify-content-between align-items-center",
                     span("data explorer"),
                     downloadButton("download_csv", "CSV",
                                    class = "btn-sm btn-outline-secondary")),
         card_body(DTOutput("year_table")))
  )
)


# running server 
server <- function(input, output, session) {
  
  # selects countries 
  selected <- reactiveVal(DEFAULT_COUNTRY)
  
  observe(selected(input$map_shape_click$id)) |>
    bindEvent(input$map_shape_click)
  observe(selected(input$map_marker_click$id)) |>
    bindEvent(input$map_marker_click)
  
  observe({
    yrs <- yearly[disease == input$disease & !is.na(cases), year]
    #message("disease: ", input$disease, " | slider max: ", max(yrs))
    updateSliderInput(session, "year", max = max(yrs),
                      value = min(input$year, max(yrs)))
  }) |> bindEvent(input$disease)
  
  # reactive databases 
  year_data <- reactive({
    req(input$year)
    yearly[year == input$year & disease == input$disease]
  })
  
  country_data <- reactive({
    req(selected())
    yearly[code == selected() & disease == input$disease][order(year)]
  })
  
  country_name <- reactive({
    n <- shp$name[shp$code == selected()]
    if (length(n)) n else selected()
  })
  
  # kpi values
  output$kpi_cases <- renderText({
    format(sum(year_data()$cases, na.rm = TRUE), big.mark = ",")
  })
  output$kpi_temp <- renderText({
    t <- mean(climate_y[year == input$year]$temperature, na.rm = TRUE)
    if (is.nan(t)) "no data" else paste0(round(t, 1), " °C")
  })
  output$kpi_n <- renderText(sum(!is.na(year_data()$cases)))
  
  output$map_title <- renderText(
    paste0(input$year, ": weather variable = ",
           if (input$climate_var == "temperature") "mean temperature"
           else "precipitation", ", data = ", tolower(input$disease), " cases"))
  
  # ====map base ====
  output$map <- renderLeaflet({
    leaflet() |>
      addProviderTiles(providers$Esri.WorldGrayCanvas) |>
      addMapPane("bubbles", zIndex = 450) |>
      setView(lng = 12, lat = 52, zoom = 4)
  })
  
  # cliate + case on map
  observe({
    v    <- input$climate_var
    d    <- climate_y[year == input$year, .(code, val = get(v))]
    s    <- merge(shp, d, by = "code", all.x = TRUE)
    sel  <- s$code == selected()
    pal  <- colorNumeric(if (v == "temperature") "YlOrRd" else "Blues",
                         domain = yearly[[v]], na.color = "#dddddd")
    unit <- if (v == "temperature") "°C" else "mm/week"
    
    leafletProxy("map", data = s) |>
      clearShapes() |>
      removeControl("climate_legend") |>
      addPolygons(layerId = ~code,
                  fillColor = ~pal(val), fillOpacity = 0.7,
                  color = ifelse(sel, "#222222", "white"),
                  weight = ifelse(sel, 3, 1),
                  label = ~paste0(name, ": ",
                                  ifelse(is.na(val), "no data",
                                         paste(round(val, 1), unit))),
                  highlightOptions = highlightOptions(weight = 2,
                                                      color = "#555555",
                                                      bringToFront = FALSE)) |>
      addLegend("bottomright", pal = pal, values = yearly[[v]],
                title = paste0(input$year, "<br>", unit),
                layerId = "climate_legend", opacity = 0.8)
  })
  
  # case bubles 
  observe({
    d <- year_data()[!is.na(cases), .(code, cases, rate, cases_rel)]
    s <- merge(st_drop_geometry(shp), d, by = "code")
    if (nrow(s) == 0) {
      leafletProxy("map") |> clearMarkers()
      return()
    }
    max_cases <- max(yearly[disease == input$disease]$cases, na.rm = TRUE)
    max_rate  <- max(yearly[disease == input$disease]$rate,  na.rm = TRUE)
    
    if (input$bubble_mode == "rel") {
      s$radius <- 4 + 12 * s$cases_rel
      s$fill   <- ifelse(s$cases_rel >= 1, "#cb181d", "#2171b5")
    } else if (input$bubble_mode == "rate") {
      s$radius <- ifelse(is.na(s$rate), 3, 3 + 22 * sqrt(s$rate / max_rate))
      s$fill   <- "#6a3d9a"
    } else {
      s$radius <- 3 + 22 * sqrt(s$cases / max_cases)
      s$fill   <- "#08306b"
    }
    s$pct <- round(100 * (s$cases_rel - 1))
    
    leafletProxy("map", data = s) |>
      clearMarkers() |>
      addCircleMarkers(layerId = ~code,
                       lng = ~lon, lat = ~lat, radius = ~radius,
                       color = "white", weight = 1.5,
                       fillColor = ~fill, fillOpacity = 0.8,
                       options = pathOptions(pane = "bubbles"),
                       label = ~paste0(name, " ", input$year, ": ",
                                       format(round(cases), big.mark = ","),
                                       " cases (", ifelse(pct >= 0, "+", ""),
                                       pct, "% vs its average). Click for trend."))
  })
  
  # ==line chart temp, precip + cases ==
  output$country_title <- renderText(
    paste0(country_name(), ": regional temperature, precipitation and cases"))
  
  output$trend_plot <- renderPlotly({
    d <- country_data()
    req(nrow(d) > 0)
    yr <- input$year
    
    mark_year <- list(type = "line", x0 = yr, x1 = yr, y0 = 0, y1 = 1,
                      yref = "paper", line = list(color = "#999999", dash = "dot"))
    
    p_cases <- plot_ly(d, x = ~year, y = ~cases, type = "scatter",
                       mode = "lines+markers", name = "Cases",
                       line = list(color = "#cb181d"),
                       marker = list(color = "#cb181d"),
                       hovertemplate = "%{x}: %{y:,} cases<extra></extra>") |>
      layout(yaxis = list(title = "Cases"))
    
    p_temp <- plot_ly(d, x = ~year, y = ~temperature, type = "scatter",
                      mode = "lines+markers", name = "Temperature",
                      line = list(color = "#fd8d3c"),
                      marker = list(color = "#fd8d3c"),
                      hovertemplate = "%{x}: %{y:.1f} °C<extra></extra>") |>
      layout(yaxis = list(title = "Temp (°C)"))
    
    p_prec <- plot_ly(d, x = ~year, y = ~precipitation, type = "scatter",
                      mode = "lines+markers", name = "Precipitation",
                      line = list(color = "#2171b5"),
                      marker = list(color = "#2171b5"),
                      hovertemplate = "%{x}: %{y:.1f} mm/week<extra></extra>") |>
      layout(yaxis = list(title = "Precip (mm/wk)"))
    
    subplot(p_cases, p_temp, p_prec, nrows = 3, shareX = TRUE,
            titleY = TRUE, heights = c(0.4, 0.3, 0.3)) |>
      layout(showlegend = FALSE,
             hovermode = "x unified",
             xaxis = list(dtick = 1, title = ""),
             shapes = list(mark_year)) |>
      config(displaylogo = FALSE)
  })
  
  # table yearly
  table_data <- reactive({
    country_data()[, .(Year = year,
                       Cases = cases,
                       `Rate /100k` = rate,
                       `Temp (°C)` = round(temperature, 1),
                       `Precip (mm/wk)` = round(precipitation, 1))]
  })
  
  output$year_table <- renderDT({
    datatable(table_data(),
              rownames = FALSE,
              options = list(dom = "t", pageLength = 20, ordering = TRUE,
                             columnDefs = list(list(className = "dt-right",
                                                    targets = 1:4)))) |>
      formatRound("Cases", digits = 0, mark = ",") |>
      formatStyle("Year", target = "row",
                  backgroundColor = styleEqual(input$year, "#fff3cd"))
  })
  
  # csv download for the data table
  output$download_csv <- downloadHandler(
    filename = function() paste0("salm_climate_", selected(), ".csv"),
    content  = function(file) fwrite(country_data(), file)
  )
}


# ==============================================================================
# launching the app on browser by default
# ==============================================================================
options(shiny.launch.browser = TRUE)
shinyApp(ui, server)
