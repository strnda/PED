# ==============================================================================
#  SKIN EFFECT EXPLORER
#  Evaluation of the skin effect from the initial section of a pumping test
# ------------------------------------------------------------------------------
#  Course : Presentation of Environmental Data (PED), FZP CZU Prague
#  Author : Ijaz Azeem Khan
#  Data   : SYNTHETIC pumping tests
#
#  Run    : open this file in RStudio and click "Run App"
#           or in the console: shiny::runApp("path/to/PED_PumpingTestApp")
# ==============================================================================

library(shiny)
library(bslib)
library(plotly)
library(DT)

source("R/hydraulics.R", local = TRUE)
source("R/plots.R", local = TRUE)

# ---- Global data (loaded once) -----------------------------------------------
if (!file.exists("data/tests.csv"))
  stop("data/tests.csv is missing.")
TESTS <- read.csv("data/tests.csv", stringsAsFactors = FALSE)
DATA  <- setNames(lapply(seq_len(nrow(TESTS)), function(i) load_test(TESTS[i, ])),
                  TESTS$test_id)
TEST_CHOICES <- setNames(TESTS$test_id, paste0(TESTS$test_id, " - ", TESTS$name))

default_win <- function(p) log10(c(p$duration / 10, p$duration))
default_ts  <- function(p) if (!is.na(p$T_prior)) "prior" else "obs"

f2  <- function(x, d = 2) ifelse(is.finite(x), formatC(x, format = "f", digits = d), "-")
fe  <- function(x) ifelse(is.finite(x), formatC(x, format = "e", digits = 2), "-")
pct <- function(est, ref) ifelse(is.finite(est) & is.finite(ref),
                                 sprintf("%+.2f", est - ref), "-")

# Results for every test with the default settings (Comparison tab)
COMPARE <- do.call(rbind, lapply(seq_len(nrow(TESTS)), function(i) {
  p <- TESTS[i, ]; d <- DATA[[p$test_id]]$d; w <- 10^default_win(p)
  ev <- evaluate_test(d, p, w, w, default_ts(p), "data")
  data.frame(test_id = p$test_id, name = p$name, W_true = p$W_true,
             W_A = ev$A$W, W_B = ev$B$W, radial_ok = ev$A$radial_ok,
             B_in_range = ev$B$in_range, T_used = ev$T, S_used = ev$S,
             s_end = tail(d$s_pw, 1), Q = p$Q,
             s_skin_A = ev$A$s_skin, s_skin_B = ev$B$s_skin)
}))

# ---- Theme -------------------------------------------------------------------
theme <- bs_theme(version = 5, bootswatch = "flatly",
                  primary = "#1e3a8a", secondary = "#0891b2",
                  base_font = font_collection("Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
                  "navbar-bg" = "#1e3a8a")

explain <- function(...) div(class = "small text-muted", style = "line-height:1.45;", ...)

# ==============================================================================
# UI
# ==============================================================================
ui <- page_navbar(
  id = "nav",
  title = tags$span(icon("water"), "Skin Effect Explorer"),
  theme = theme,
  fillable = FALSE,
  header = tags$head(tags$style(HTML("
      .value-box-title{font-size:.85rem}
      .bslib-value-box .value-box-value{font-size:1.7rem}
      .card-header{font-weight:600}
      .flag-ok{color:#15803d;font-weight:600}
      .flag-bad{color:#b91c1c;font-weight:600}
      table.res td{padding:3px 10px} table.res td:first-child{color:#475569}
  "))),

  sidebar = sidebar(
    width = 320,
    conditionalPanel(
      "input.nav != 'sim' && input.nav != 'about' && input.nav != 'compare'",
      selectInput("test", "Pumping test", TEST_CHOICES),
      uiOutput("test_note"),
      hr(),
      radioButtons("ts_source", "Source of T and S",
                   c("Observation well (Cooper-Jacob)" = "obs",
                     "Prior long-term test" = "prior")),
      radioButtons("c_source", "Wellbore storage C (Method B)",
                   c("From unit-slope data (Eq. 8)" = "data",
                     "From casing geometry (π·rc²)" = "geom")),
      hr(),
      sliderInput("win_obs", "Obs. well window, log10(t [s])", min = 0, max = 4.1,
                  value = c(3, 4), step = 0.05),
      sliderInput("win_pw", "Pumped well window, log10(t [s])", min = 0, max = 4.1,
                  value = c(3, 4), step = 0.05),
      uiOutput("win_text"),
      actionButton("reset", "Reset windows", icon = icon("rotate-left"),
                   class = "btn-sm btn-outline-primary")
    ),
    conditionalPanel(
      "input.nav == 'sim'",
      h6("Aquifer"),
      sliderInput("sim_logT", "log10 T [m²/s]", -5, -1, -3, 0.1),
      sliderInput("sim_logS", "log10 S [-]", -5, -1.5, -4, 0.1),
      h6("Well and test"),
      sliderInput("sim_Q", "Pumping rate Q [L/s]", 0.1, 30, 5, 0.1),
      sliderInput("sim_rw", "Well radius rw [m]", 0.025, 0.5, 0.15, 0.005),
      sliderInput("sim_rc", "Casing radius rc [m]", 0.025, 0.5, 0.15, 0.005),
      sliderInput("sim_W", "Skin factor W (true)", 0, 60, 10, 0.5),
      sliderInput("sim_dur", "Test duration [min]", 5, 600, 120, 5),
      sliderInput("sim_robs", "Observation well distance [m]", 1, 100, 10, 1),
      h6("Logger"),
      sliderInput("sim_noise", "Sensor noise [mm]", 0, 20, 3, 0.5),
      selectInput("sim_dt", "First logging interval [s]", c(0.1, 0.5, 1, 2, 5), 1),
      actionButton("sim_run", "Run pumping test", icon = icon("play"),
                   class = "btn-primary w-100")
    ),
    conditionalPanel(
      "input.nav == 'compare'",
      explain("This page evaluates all six tests with the default settings:",
              "the last log cycle as the fitting window, T and S from the",
              "observation well (or from a prior test where one exists), and C",
              "from the unit-slope data.")
    ),
    conditionalPanel(
      "input.nav == 'about'",
      explain("Synthetic data. Every test in this app is generated from the",
              "analytical solution and degraded with realistic logger noise.",
              "Because the true parameters are known, the app shows how",
              "accurately each method recovers them.")
    )
  ),

  # ---------------------------------------------------------------- Overview --
  nav_panel(
    "Overview", value = "overview", icon = icon("gauge"),
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box("Reference skin factor", textOutput("vb_true"),
                showcase = icon("bullseye"), theme = "primary",
                p(textOutput("vb_true_sub", inline = TRUE))),
      value_box("Method A - Cooper-Jacob", textOutput("vb_A"),
                showcase = icon("chart-line"), theme = "success",
                p(uiOutput("vb_A_sub", inline = TRUE))),
      value_box("Method B - Early time", textOutput("vb_B"),
                showcase = icon("stopwatch"), theme = "purple",
                p(uiOutput("vb_B_sub", inline = TRUE))),
      value_box("Well efficiency", textOutput("vb_eff"),
                showcase = icon("faucet-drip"), theme = "info",
                p(textOutput("vb_eff_sub", inline = TRUE)))
    ),
    layout_columns(
      col_widths = c(8, 4),
      card(full_screen = TRUE, card_header("Pumping test record"),
           plotlyOutput("p_overview", height = "430px")),
      card(card_header("Test and estimated parameters"), uiOutput("info_table"))
    ),
    card(card_header("What is the skin effect?"),
         explain(
           p("A real well is never ideal. Drilling damage, clogging of the screen and gravel pack,",
             "mineral incrustation and biofouling create an additional hydraulic resistance",
             "around the well. To deliver the same pumping rate Q, the water level in the well must",
             "drop further than in an ideal well. This extra drawdown is the skin effect, and its",
             "size is expressed by the dimensionless skin factor W."),
           p(strong("Method A"), "(Cooper-Jacob with skin) needs the late straight line on the",
             "semi-log plot, which may take hours to appear in wells with large storage or",
             "strong skin.", strong("Method B"), "(Kahuda & Pech, 2020) uses only the first minutes",
             "of the test, which are dominated by wellbore storage. This app compares both methods",
             "on synthetic tests where the true W is known.")))
  ),

  # ---------------------------------------------------------- Data & QA ------
  nav_panel(
    "Data & QA", value = "data", icon = icon("table"),
    layout_columns(
      col_widths = c(7, 5),
      card(full_screen = TRUE, card_header("Raw logger record (water level below top of casing)"),
           plotlyOutput("p_raw", height = "380px")),
      card(card_header("Quality check"), uiOutput("qa_text"),
           downloadButton("dl_raw", "Raw CSV", class = "btn-sm"),
           downloadButton("dl_proc", "Processed drawdown CSV", class = "btn-sm"))
    ),
    card(card_header("Logger data"), DTOutput("tbl_raw"))
  ),

  # -------------------------------------------------------- Diagnostic -------
  nav_panel(
    "Diagnostic plot", value = "diag", icon = icon("magnifying-glass-chart"),
    layout_columns(
      col_widths = c(8, 4),
      card(full_screen = TRUE, card_header("Which part of the test is which?"),
           plotlyOutput("p_diag", height = "520px")),
      card(card_header("How to read it"),
           explain(
             p(strong("Unit slope"), "(s grows 10x when t grows 10x): water comes out of the",
               "casing itself (wellbore storage). This period yields C, not T."),
             p(strong("Hump in the derivative:"), "the transition, when the storage and the",
               "skin act together. Method B works here."),
             p(strong("Flat derivative"), "at Q/(4πT): infinite-acting radial flow. Only here is",
               "the Cooper-Jacob straight line valid, and Method A needs it."),
             p("The red line marks the start of radial flow, tD ≈ (60 + 3.5W)·CD",
               "(Agarwal et al., 1970). If the test ends before it, Method A is not valid."),
             p("The derivative t·ds/dt = ds/d(ln t) is computed on log-binned data",
               "(Bourdet-type) to suppress logger noise.")))
    )
  ),

  # -------------------------------------------------------- Method A ---------
  nav_panel(
    "Method A: Cooper-Jacob", value = "A", icon = icon("chart-line"),
    layout_columns(
      col_widths = c(6, 6),
      card(full_screen = TRUE, card_header("Observation well"),
           plotlyOutput("p_A_obs", height = "380px")),
      card(full_screen = TRUE, card_header("Pumped well"),
           plotlyOutput("p_A_pw", height = "380px"))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Results"), uiOutput("A_results")),
      card(card_header("Equations"),
           withMathJax(explain(
             "$$T = \\frac{0.183\\,Q}{\\Delta s} \\qquad S = \\frac{2.25\\,T\\,t_0}{r^2} \\qquad u = \\frac{r^2 S}{4Tt} < 0.01$$",
             "$$s_w = \\frac{Q}{4\\pi T}\\left[\\ln\\frac{2.246\\,T\\,t}{r_w^2 S} + 2W\\right]
               \\;\\Rightarrow\\; W = \\frac{2\\pi T s_w}{Q} - \\frac{1}{2}\\ln\\frac{2.246\\,T\\,t}{r_w^2 S}$$",
             "$$s_{skin} = \\frac{Q}{2\\pi T}\\,W$$",
             p("Δs is the drawdown per log cycle and t₀ is where the straight line crosses s = 0.",
               "W is averaged over all points in the pumped-well window."))))
    )
  ),

  # -------------------------------------------------------- Method B ---------
  nav_panel(
    "Method B: Early time", value = "B", icon = icon("stopwatch"),
    layout_columns(
      col_widths = c(6, 6),
      card(full_screen = TRUE, card_header("Log-log plot - wellbore storage"),
           plotlyOutput("p_B_ll", height = "380px")),
      card(full_screen = TRUE, card_header("Semi-log plot - first straight line"),
           plotlyOutput("p_B_sl", height = "380px"))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Results, step by step"), uiOutput("B_results")),
      card(card_header("Equations (Kahuda & Pech, 2020)"),
           withMathJax(explain(
             "$$C = \\frac{Q\\,t_B}{s_B}\\;\\;(\\text{Eq. 8}) \\qquad C_D = \\frac{C}{2\\pi r_w^2 S}\\;\\;(\\text{Eq. 6})$$",
             "$$W = \\frac{1}{0.166}\\left[\\frac{2\\pi T s^*}{Q} - 0.1908\\,\\log C_D - 0.2681\\right]\\;\\;(\\text{Eq. 34})$$",
             p("B is any point on the early unit-slope line. The first semi-log straight line is",
               "the line of maximum slope. t* is where it crosses the time axis, and s* is the",
               "measured drawdown at t*. The correlation is valid for",
               "10² ≤ C_D ≤ 10⁷ and 0 ≤ W ≤ 100."))))
    )
  ),

  # -------------------------------------------------- Ideal vs real ----------
  nav_panel(
    "Ideal vs real well", value = "ideal", icon = icon("scale-balanced"),
    layout_columns(
      col_widths = c(8, 4),
      card(full_screen = TRUE, card_header("Forward check"),
           plotlyOutput("p_ideal", height = "480px")),
      card(card_header("Additional drawdown"), uiOutput("ideal_text"))
    )
  ),

  # ---------------------------------------------------- Sensitivity ----------
  nav_panel(
    "Sensitivity", value = "sens", icon = icon("sliders"),
    layout_columns(
      col_widths = c(6, 6),
      card(full_screen = TRUE, card_header("How much does S matter?"),
           plotlyOutput("p_sens_S", height = "400px"),
           explain("T is kept fixed, and the storativity used in both methods is multiplied",
                   "by a factor from 0.1 to 10. S is the least reliable parameter in practice:",
                   "in the department's earlier theses, S varied by two orders of magnitude for the same well.")),
      card(full_screen = TRUE, card_header("How much does the fitting window matter?"),
           plotlyOutput("p_sens_win", height = "400px"),
           explain("Method A recomputed with the window start moved from early to late time",
                   "(the end is fixed at the end of the test). W_A stabilises only after the start",
                   "of radial flow (red line)."))
    )
  ),

  # ---------------------------------------------------- Comparison -----------
  nav_panel(
    "Comparison", value = "compare", icon = icon("table-columns"),
    layout_columns(
      col_widths = c(7, 5),
      card(full_screen = TRUE, card_header("Skin factor: reference vs Method A vs Method B"),
           plotlyOutput("p_compare", height = "420px")),
      card(card_header("Well A: evaluation of rehabilitation"), uiOutput("rehab"))
    ),
    card(card_header("All tests"), DTOutput("tbl_compare"),
         explain("Error = estimate − reference. Method A is flagged when its window starts",
                 "before radial flow; Method B is flagged outside 10² ≤ C_D ≤ 10⁷, 0 ≤ W ≤ 100."))
  ),

  # ----------------------------------------------------- Simulator -----------
  nav_panel(
    "Simulator", value = "sim", icon = icon("flask"),
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box("True W", textOutput("sim_vb_true"), theme = "primary",
                showcase = icon("bullseye")),
      value_box("Method A", textOutput("sim_vb_A"), theme = "success",
                showcase = icon("chart-line"), p(uiOutput("sim_vb_A_sub", inline = TRUE))),
      value_box("Method B", textOutput("sim_vb_B"), theme = "purple",
                showcase = icon("stopwatch"), p(uiOutput("sim_vb_B_sub", inline = TRUE))),
      value_box("Dimensionless storage CD", textOutput("sim_vb_CD"), theme = "info",
                showcase = icon("database"), p(textOutput("sim_vb_CD_sub", inline = TRUE)))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(full_screen = TRUE, card_header("Semi-log"), plotlyOutput("p_sim_sl", height = "400px")),
      card(full_screen = TRUE, card_header("Log-log diagnostic"), plotlyOutput("p_sim_ll", height = "400px"))
    ),
    card(explain("Design your own pumping test. Try it: set W = 30 and a 30-min test, and the late",
                 "straight line never appears, so Method A fails while Method B still works. Then",
                 "lengthen the test until Method A recovers."),
         downloadButton("dl_sim", "Download simulated test (CSV)", class = "btn-sm"))
  ),

  # --------------------------------------------------------- About -----------
  nav_panel(
    "About", value = "about", icon = icon("circle-info"),
    card(card_header("About this application"),
         withMathJax(div(
           h5("Purpose"),
           p("This app was built for the course", em("Presentation of Environmental Data"),
             "(FŽP, CZU Prague). It also supports the diploma thesis",
             em("Evaluation of the skin effect from the initial section of the hydrodynamic test on the real well"),
             "(supervisor prof. Ing. Pavel Pech, CSc.). It evaluates the skin factor of a well",
             "from a constant-rate pumping test with two methods and compares them."),
           h5("Data"),
           p(strong("All data are synthetic."), "Six tests (four field-type wells and two",
             "physical-model runs) were generated by", code("generate_data.R"), "from the",
             "analytical solution below, then degraded by a realistic logger schedule, Gaussian",
             "sensor noise, sensor resolution, ±0.4 % pumping-rate fluctuation and logger drop-outs.",
             "The wells are fictitious. The model sleeve test takes its reference W from",
             "Hawkins' formula: \\(W = (K/K_s - 1)\\ln(r_s/r_w)\\)."),
           h5("Forward model"),
           p("Constant-rate pumping from a well of finite radius with wellbore storage and an",
             "infinitesimal skin in an infinite confined aquifer. Laplace-domain solution for the",
             "pumped well (Agarwal et al., 1970; Kahuda & Pech, 2020):"),
           p("$$\\bar s_{wD}(p) = \\frac{K_0(\\sqrt p) + W\\sqrt p\\,K_1(\\sqrt p)}
              {p\\left\\{\\sqrt p\\,K_1(\\sqrt p) + C_D\\,p\\,[K_0(\\sqrt p) + W\\sqrt p\\,K_1(\\sqrt p)]\\right\\}}$$"),
           p("It is inverted numerically with the Stehfest algorithm (N = 12). The solver was",
             "verified against s = Qt/C at early time (error < 0.2 %), against Cooper-Jacob with skin",
             "at late time (< 0.03 %), and against Theis for the observation well. Applied to",
             "noise-free curves, the Kahuda & Pech correlation recovers the true W within ±0.3 for",
             "10² ≤ C_D ≤ 10⁵ and 0 ≤ W ≤ 50."),
           h5("Tools"),
           p("R, shiny, bslib, plotly and DT. Hydraulics are written in base R (", code("R/hydraulics.R"), ")."),
           h5("References"),
           tags$ul(
             tags$li("Agarwal, R.G., Al-Hussainy, R. & Ramey, H.J. (1970). An investigation of wellbore storage and skin effect in unsteady liquid flow: I. Analytical treatment. SPE Journal, 10(3), 279-290."),
             tags$li("Cooper, H.H. & Jacob, C.E. (1946). A generalized graphical method for evaluating formation constants and summarizing well-field history. Trans. AGU, 27(4), 526-534."),
             tags$li("Hawkins, M.F. (1956). A note on the skin effect. Trans. AIME, 207, 356-357."),
             tags$li("Kahuda, D. & Pech, P. (2020). A new method for the evaluation of well rehabilitation from the early portion of a pumping test. Water, 12(3), 744."),
             tags$li("Kruseman, G.P. & de Ridder, N.A. (1990). Analysis and Evaluation of Pumping Test Data. ILRI, Wageningen."),
             tags$li("Stehfest, H. (1970). Numerical inversion of Laplace transforms. Comm. ACM, 13(1), 47-49."),
             tags$li("Theis, C.V. (1935). The relation between the lowering of the piezometric surface and the rate and duration of discharge of a well using ground-water storage. Trans. AGU, 16(2), 519-524."),
             tags$li("van Everdingen, A.F. (1953). The skin effect and its influence on the productive capacity of a well. Petroleum Transactions AIME, 198, 171-176.")
           ),
           p(class = "text-muted small", "Author: Ijaz Azeem Khan, Environmental Modelling, FŽP CZU Prague.")
         )))
  ),
  nav_spacer(),
  nav_item(tags$span(class = "navbar-text small", "Synthetic data · PED project"))
)

# ==============================================================================
# SERVER
# ==============================================================================
server <- function(input, output, session) {

  # ---- Selected test ---------------------------------------------------------
  p  <- reactive(TESTS[TESTS$test_id == input$test, ])
  dd <- reactive(DATA[[input$test]])
  d  <- reactive(dd()$d)

  set_defaults <- function() {
    pp <- p(); w <- default_win(pp); mx <- ceiling(log10(pp$duration) * 20) / 20
    mn <- floor(log10(min(d()$t)) * 20) / 20
    freezeReactiveValue(input, "win_obs"); freezeReactiveValue(input, "win_pw")
    updateSliderInput(session, "win_obs", min = mn, max = mx, value = w)
    updateSliderInput(session, "win_pw",  min = mn, max = mx, value = w)
    updateRadioButtons(session, "ts_source", selected = default_ts(pp))
  }
  observeEvent(input$test, set_defaults())
  observeEvent(input$reset, set_defaults())

  ev <- reactive({
    req(input$win_obs, input$win_pw)
    evaluate_test(d(), p(), 10^input$win_obs, 10^input$win_pw,
                  input$ts_source, input$c_source)
  })

  output$test_note <- renderUI({
    pp <- p()
    div(class = "small", style = "background:#f1f5f9;border-radius:6px;padding:8px;",
        icon(if (pp$type == "model") "cube" else "location-dot"), " ",
        strong(if (pp$type == "model") "Physical model" else "Field well"),
        " · ", pp$date, br(), pp$note,
        if (is.na(pp$T_prior)) NULL else
          div(class = "mt-1", em(sprintf("Prior test: T = %s m²/s, S = %s", fe(pp$T_prior), fe(pp$S_prior)))))
  })
  output$win_text <- renderUI({
    explain(sprintf("Obs. window: %s - %s s", f2(10^input$win_obs[1], 0), f2(10^input$win_obs[2], 0)), br(),
            sprintf("Pumped-well window: %s - %s s", f2(10^input$win_pw[1], 0), f2(10^input$win_pw[2], 0)))
  })

  # ---- Overview --------------------------------------------------------------
  output$vb_true <- renderText(f2(p()$W_true))
  output$vb_true_sub <- renderText(if (p()$test_id == "M1") "from Hawkins' formula (sleeve)" else "used to generate the data")
  output$vb_A <- renderText(if (isTRUE(ev()$A$ok)) f2(ev()$A$W) else "-")
  output$vb_A_sub <- renderUI({
    a <- ev()$A; req(a$ok)
    if (a$radial_ok) span(sprintf("error %s · radial flow reached", pct(a$W, p()$W_true)))
    else span(class = "fw-bold", icon("triangle-exclamation"), " late line not reached")
  })
  output$vb_B <- renderText(f2(ev()$B$W))
  output$vb_B_sub <- renderUI({
    b <- ev()$B
    if (b$in_range) span(sprintf("error %s · CD = %s", pct(b$W, p()$W_true), f2(b$CD, 0)))
    else span(icon("triangle-exclamation"), " outside the validity range")
  })
  output$vb_eff <- renderText({
    e <- ev(); req(e$ok)
    t_end <- max(d()$t); s_end <- tail(d()$s_pw, 1)
    sprintf("%.0f %%", 100 * ideal_well(t_end, p()$Q, e$T, e$S, p()$rw) / s_end)
  })
  output$vb_eff_sub <- renderText({
    sprintf("ideal / measured drawdown · Q/s = %.2f L/s/m", 1000 * p()$Q / tail(d()$s_pw, 1))
  })
  output$p_overview <- renderPlotly(plot_overview(d(), ev(), p()))
  output$info_table <- renderUI({
    pp <- p(); e <- ev()
    rows <- list(
      c("Pumping rate Q", sprintf("%.2f L/s", pp$Q * 1000)),
      c("Well radius rw / casing rc", sprintf("%.3f / %.3f m", pp$rw, pp$rc)),
      c("Observation well distance", sprintf("%.1f m", pp$r_obs)),
      c("Test duration", sprintf("%.0f min", pp$duration / 60)),
      c("T used", paste(fe(e$T), "m²/s", if (isTRUE(e$used_prior)) "(prior)" else "(obs. well)")),
      c("T true", paste(fe(pp$T_true), "m²/s")),
      c("S used", fe(e$S)), c("S true", fe(pp$S_true)),
      c("C estimated / true", sprintf("%.4f / %.4f m²", e$B$C, pp$C_true)),
      c("Final drawdown", sprintf("%.3f m", tail(d()$s_pw, 1))))
    tags$table(class = "res", lapply(rows, function(r) tags$tr(tags$td(r[1]), tags$td(strong(r[2])))))
  })

  # ---- Data & QA ----------------------------------------------------------------
  output$p_raw <- renderPlotly({
    r <- dd()$raw
    base_plot(xlab = "Time [min]", ylab = "Depth to water [m]", xlog = FALSE) |>
      add_trace(x = r$time_s / 60, y = r$wl_pw_m, type = "scatter", mode = "lines",
                name = "Pumped well", line = list(color = COL$pw)) |>
      add_trace(x = r$time_s / 60, y = r$wl_ow_m, type = "scatter", mode = "lines",
                name = "Observation well", line = list(color = COL$ow)) |>
      layout(yaxis = list(autorange = "reversed"))
  })
  output$qa_text <- renderUI({
    r <- dd()$raw; pp <- p()
    dtt <- diff(r$time_s)
    tags$table(class = "res",
      tags$tr(tags$td("Records"), tags$td(strong(nrow(r)))),
      tags$tr(tags$td("Logger intervals"), tags$td(strong(paste(sort(unique(round(dtt, 2))), collapse = ", "), "s"))),
      tags$tr(tags$td("Drop-outs (NA) removed"), tags$td(strong(dd()$n_bad))),
      tags$tr(tags$td("Static level, pumped well"), tags$td(strong(sprintf("%.3f m", pp$wl_static_pw)))),
      tags$tr(tags$td("Static level, obs. well"), tags$td(strong(sprintf("%.3f m", pp$wl_static_ow)))),
      tags$tr(tags$td("Mean Q ± sd"), tags$td(strong(sprintf("%.3f ± %.3f L/s (CV %.1f %%)",
              1000 * mean(r$Q_m3s), 1000 * sd(r$Q_m3s), 100 * sd(r$Q_m3s) / mean(r$Q_m3s))))),
      tags$tr(tags$td("Sensor resolution / noise"), tags$td(strong(sprintf("%g mm / %g mm", 1000 * pp$resolution, 1000 * pp$noise_sd))))
    )
  })
  output$tbl_raw <- renderDT(datatable(dd()$raw, rownames = FALSE,
                                       options = list(pageLength = 10, scrollX = TRUE)))
  output$dl_raw <- downloadHandler(function() paste0(input$test, "_raw.csv"),
                                   function(f) write.csv(dd()$raw, f, row.names = FALSE))
  output$dl_proc <- downloadHandler(function() paste0(input$test, "_drawdown.csv"),
                                    function(f) write.csv(d(), f, row.names = FALSE))

  # ---- Diagnostic -----------------------------------------------------------------
  output$p_diag <- renderPlotly(plot_diagnostic(d(), ev(), p()))

  # ---- Method A -------------------------------------------------------------------
  output$p_A_obs <- renderPlotly(plot_methodA_obs(d(), ev(), p(), 10^input$win_obs))
  output$p_A_pw  <- renderPlotly(plot_methodA_pw(d(), ev(), p(), 10^input$win_pw))
  output$A_results <- renderUI({
    e <- ev(); a <- e$A; ts <- e$ts; pp <- p()
    flag <- function(ok, yes, no) span(class = if (ok) "flag-ok" else "flag-bad",
                                       icon(if (ok) "check" else "xmark"), if (ok) yes else no)
    tagList(
      tags$table(class = "res",
        tags$tr(tags$td("Slope Δs (obs. well)"), tags$td(strong(if (ts$ok) sprintf("%.4f m / log cycle", ts$fit$m) else "-"))),
        tags$tr(tags$td("T (obs. well)"), tags$td(strong(fe(ts$T), "m²/s"), sprintf(" (true %s)", fe(pp$T_true)))),
        tags$tr(tags$td("S (obs. well)"), tags$td(strong(fe(ts$S)), sprintf(" (true %s)", fe(pp$S_true)))),
        tags$tr(tags$td("u at window start"), tags$td(strong(f2(ts$u, 4)), " ",
                flag(isTRUE(ts$u < 0.01), "u < 0.01", "u ≥ 0.01: window too early"))),
        tags$tr(tags$td("T and S used for W"), tags$td(strong(if (e$used_prior) "prior test" else "observation well"))),
        tags$tr(tags$td("T from pumped-well slope"), tags$td(strong(fe(a$T_pw), "m²/s"))),
        tags$tr(tags$td(strong("Skin factor W_A")), tags$td(strong(style = "font-size:1.2rem;color:#16a34a;",
                f2(a$W)), sprintf(" ± %.2f  (reference %s)", a$W_sd, f2(pp$W_true)))),
        tags$tr(tags$td("Skin drawdown s_skin"), tags$td(strong(sprintf("%.3f m", a$s_skin)))),
        tags$tr(tags$td("Radial flow starts at"), tags$td(strong(sprintf("%.0f s", a$t_rad)), " ",
                flag(a$radial_ok, "window is in radial flow", "window starts too early: W_A is biased")))
      ))
  })

  # ---- Method B -------------------------------------------------------------------
  output$p_B_ll <- renderPlotly(plot_methodB_loglog(d(), ev(), p()))
  output$p_B_sl <- renderPlotly(plot_methodB_semilog(d(), ev(), p()))
  output$B_results <- renderUI({
    e <- ev(); b <- e$B; pp <- p()
    tagList(
      tags$table(class = "res",
        tags$tr(tags$td("1. Wellbore storage C"), tags$td(strong(sprintf("%.4f m²", b$C)),
                sprintf(" (π·rc² = %.4f)", pi * pp$rc^2),
                if (!b$unit_slope_found && input$c_source == "data") span(class = "flag-bad", " unit slope not found"))),
        tags$tr(tags$td("2. Dimensionless C_D"), tags$td(strong(f2(b$CD, 0)), sprintf(" (true %s)", f2(pp$CD_true, 0)))),
        tags$tr(tags$td("3. Max. slope of first line"), tags$td(strong(sprintf("%.4f m / log cycle", b$m)))),
        tags$tr(tags$td("   t* (intersection)"), tags$td(strong(sprintf("%.2f s", b$t_star)))),
        tags$tr(tags$td("   s* (drawdown at t*)"), tags$td(strong(sprintf("%.4f m", b$s_star)))),
        tags$tr(tags$td("   2πTs*/Q"), tags$td(strong(f2(2 * pi * e$T * b$s_star / pp$Q, 3)))),
        tags$tr(tags$td(strong("4. Skin factor W_B")), tags$td(strong(style = "font-size:1.2rem;color:#9333ea;",
                f2(b$W)), sprintf("  (reference %s)", f2(pp$W_true)))),
        tags$tr(tags$td("Skin drawdown s_skin"), tags$td(strong(sprintf("%.3f m", b$s_skin)))),
        tags$tr(tags$td("Validity range"), tags$td(span(class = if (b$in_range) "flag-ok" else "flag-bad",
                icon(if (b$in_range) "check" else "xmark"),
                if (b$in_range) "10² ≤ C_D ≤ 10⁷ and 0 ≤ W ≤ 100" else "outside the range: extrapolation"))),
        tags$tr(tags$td("Data needed"), tags$td(strong(sprintf("first %.0f s of the test", b$t_m * 3))))
      ))
  })

  # ---- Ideal vs real -------------------------------------------------------------
  output$p_ideal <- renderPlotly(plot_ideal_real(d(), ev(), p()))
  output$ideal_text <- renderUI({
    e <- ev(); pp <- p(); t_end <- max(d()$t); s_end <- tail(d()$s_pw, 1)
    s_id <- ideal_well(t_end, pp$Q, e$T, e$S, pp$rw)
    tagList(
      tags$table(class = "res",
        tags$tr(tags$td("Measured drawdown at end"), tags$td(strong(sprintf("%.3f m", s_end)))),
        tags$tr(tags$td("Ideal-well drawdown at end"), tags$td(strong(sprintf("%.3f m", s_id)))),
        tags$tr(tags$td("Difference"), tags$td(strong(sprintf("%.3f m", s_end - s_id)))),
        tags$tr(tags$td("s_skin from W_A"), tags$td(strong(sprintf("%.3f m", e$A$s_skin)))),
        tags$tr(tags$td("s_skin from W_B"), tags$td(strong(sprintf("%.3f m", e$B$s_skin)))),
        tags$tr(tags$td("Well efficiency"), tags$td(strong(sprintf("%.0f %%", 100 * s_id / s_end))))),
      explain(tags$p(class = "mt-2", "The gap between the dashed ideal-well curve and the measured data",
                "is the price of the skin: energy spent on extra lift. Both model curves are",
                "recomputed from the estimated T, S, C and W. If a curve follows the data over the",
                "whole test, that estimate is internally consistent.")))
  })

  # ---- Sensitivity -----------------------------------------------------------------
  output$p_sens_S <- renderPlotly({
    e <- ev(); pp <- p(); dd_ <- d(); req(e$ok)
    k <- 10^seq(-1, 1, by = 0.1)
    wa <- sapply(k, function(f) method_A_W(dd_, pp$Q, e$T, e$S * f, pp$rw, pp$rc, 10^input$win_pw)$W)
    wb <- sapply(k, function(f) method_B(dd_, pp$Q, e$T, e$S * f, pp$rw,
                  C_override = if (input$c_source == "geom") pi * pp$rc^2 else NA)$W)
    base_plot(xlab = "Multiplier applied to S", ylab = "Estimated W") |>
      add_curve(k, wa, "Method A", COL$A) |>
      add_curve(k, wb, "Method B", COL$B) |>
      add_curve(range(k), rep(pp$W_true, 2), "Reference W", COL$true, "dot", 1.5)
  })
  output$p_sens_win <- renderPlotly({
    e <- ev(); pp <- p(); dd_ <- d(); req(e$ok)
    t_end <- max(dd_$t)
    starts <- 10^seq(log10(max(min(dd_$t), 1)), log10(t_end / 3), length.out = 30)
    wa <- sapply(starts, function(s) { r <- method_A_W(dd_, pp$Q, e$T, e$S, pp$rw, pp$rc, c(s, t_end)); if (r$ok) r$W else NA })
    yr <- range(c(wa, pp$W_true, e$B$W), na.rm = TRUE); yr <- yr + c(-1, 1) * diff(yr) * 0.1
    base_plot(xlab = "Start of the pumped-well window [s]", ylab = "W_A") |>
      add_curve(starts, wa, "Method A (W_A)", COL$A) |>
      add_curve(range(starts), rep(pp$W_true, 2), "Reference W", COL$true, "dot", 1.5) |>
      add_curve(range(starts), rep(e$B$W, 2), "Method B (W_B)", COL$B, "dash", 1.5) |>
      add_vline(e$A$t_rad, yr[1], yr[2], "Start of radial flow", "#dc2626")
  })

  # ---- Comparison -----------------------------------------------------------------
  output$p_compare <- renderPlotly({
    cmp <- COMPARE
    plot_ly(cmp, x = ~test_id, y = ~W_true, type = "bar", name = "Reference",
            marker = list(color = COL$true)) |>
      add_trace(y = ~W_A, name = "Method A (Cooper-Jacob)", marker = list(color = COL$A)) |>
      add_trace(y = ~W_B, name = "Method B (early time)", marker = list(color = COL$B)) |>
      layout(barmode = "group", xaxis = list(title = ""), yaxis = list(title = "Skin factor W"),
             legend = list(orientation = "h", y = -0.15)) |>
      config(displaylogo = FALSE)
  })
  output$tbl_compare <- renderDT({
    cm <- COMPARE
    out <- data.frame(Test = cm$test_id, Description = cm$name,
                      `W reference` = round(cm$W_true, 2),
                      `W_A` = round(cm$W_A, 2), `Error A` = round(cm$W_A - cm$W_true, 2),
                      `Radial flow reached` = ifelse(cm$radial_ok, "yes", "NO"),
                      `W_B` = round(cm$W_B, 2), `Error B` = round(cm$W_B - cm$W_true, 2),
                      `B in valid range` = ifelse(cm$B_in_range, "yes", "NO"),
                      check.names = FALSE)
    datatable(out, rownames = FALSE, options = list(dom = "t", pageLength = 10)) |>
      formatStyle(c("Radial flow reached", "B in valid range"),
                  color = styleEqual(c("yes", "NO"), c("#15803d", "#b91c1c")), fontWeight = "bold")
  })
  output$rehab <- renderUI({
    b <- COMPARE[COMPARE$test_id == "A1", ]; a <- COMPARE[COMPARE$test_id == "A2", ]
    sc_b <- 1000 * b$Q / b$s_end; sc_a <- 1000 * a$Q / a$s_end
    row <- function(lbl, v1, v2, unit = "", d = 2, better_low = TRUE) {
      ch <- if (better_low) (v1 - v2) / v1 else (v2 - v1) / v1
      tags$tr(tags$td(lbl), tags$td(f2(v1, d), unit), tags$td(f2(v2, d), unit),
              tags$td(strong(class = "flag-ok", sprintf("%+.0f %%", 100 * ch))))
    }
    tagList(
      tags$table(class = "res table table-sm",
        tags$thead(tags$tr(tags$th(""), tags$th("Before"), tags$th("After"), tags$th("Improvement"))),
        row("W (Method A)", b$W_A, a$W_A),
        row("W (Method B)", b$W_B, a$W_B),
        row("s_skin (Method A)", b$s_skin_A, a$s_skin_A, " m", 3),
        row("Drawdown at 3 h", b$s_end, a$s_end, " m", 3),
        row("Specific capacity Q/s", sc_b, sc_a, " L/s/m", 2, better_low = FALSE)),
      explain("T and S belong to the aquifer, so they should not change after cleaning. Only W",
              "should drop. Both methods detect the improvement. This is how rehabilitation was",
              "evaluated in the department's earlier theses (Mirza 2016, Islam 2020, Marfo 2021)."))
  })

  # ---- Simulator --------------------------------------------------------------------
  sim <- eventReactive(input$sim_run, {
    T <- 10^input$sim_logT; S <- 10^input$sim_logS; Q <- input$sim_Q / 1000
    rw <- input$sim_rw; rc <- input$sim_rc; W <- input$sim_W
    dur <- input$sim_dur * 60; dt1 <- as.numeric(input$sim_dt)
    t <- unique(c(seq(dt1, min(600, dur), by = dt1),
                  if (dur > 600) seq(600, dur, by = max(10, dt1 * 10))))
    m <- simulate_test(t, Q, T, S, rw, rc, W, input$sim_robs)
    nz <- input$sim_noise / 1000
    d <- data.frame(t = t, s_pw = m$s_pw + rnorm(length(t), 0, nz),
                    s_ow = m$s_ow + rnorm(length(t), 0, nz))
    pp <- data.frame(test_id = "SIM", Q = Q, rw = rw, rc = rc, r_obs = input$sim_robs,
                     T_prior = T, S_prior = S, W_true = W, duration = dur,
                     T_true = T, S_true = S)
    w <- c(dur / 10, dur)
    list(d = d, p = pp, ev = evaluate_test(d, pp, w, w, "prior", "data"),
         CD = rc^2 / (2 * rw^2 * S), t_rad = t_radial_start(T, S, rw, rc, W))
  }, ignoreNULL = FALSE)

  output$sim_vb_true <- renderText(f2(sim()$p$W_true))
  output$sim_vb_A <- renderText(f2(sim()$ev$A$W))
  output$sim_vb_A_sub <- renderUI({
    s <- sim()
    if (s$ev$A$radial_ok) span("radial flow reached") else
      span(icon("triangle-exclamation"), sprintf(" needs > %.0f min of pumping", s$t_rad / 60))
  })
  output$sim_vb_B <- renderText(f2(sim()$ev$B$W))
  output$sim_vb_B_sub <- renderUI({
    b <- sim()$ev$B
    if (b$in_range) span(sprintf("uses only the first %.0f s", b$t_m * 3))
    else span(icon("triangle-exclamation"), " outside the validity range")
  })
  output$sim_vb_CD <- renderText(f2(sim()$CD, 0))
  output$sim_vb_CD_sub <- renderText(sprintf("radial flow from %.1f min", sim()$t_rad / 60))
  output$p_sim_sl <- renderPlotly({
    s <- sim(); plot_methodA_pw(s$d, s$ev, s$p, c(s$p$duration / 10, s$p$duration))
  })
  output$p_sim_ll <- renderPlotly({ s <- sim(); plot_diagnostic(s$d, s$ev, s$p) })
  output$dl_sim <- downloadHandler(
    function() "simulated_pumping_test.csv",
    function(f) {
      s <- sim()
      write.csv(data.frame(time_s = s$d$t, drawdown_pw_m = round(s$d$s_pw, 4),
                           drawdown_ow_m = round(s$d$s_ow, 4)), f, row.names = FALSE)
    })
}

shinyApp(ui, server)
