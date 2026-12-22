# ==============================================================================
# plots.R  -  plotly helpers shared by all tabs
# ==============================================================================

COL <- list(pw = "#2563eb", ow = "#ea580c", ideal = "#64748b", A = "#16a34a",
            B = "#9333ea", true = "#0f172a", win = "rgba(22,163,74,0.10)",
            winB = "rgba(147,51,234,0.10)", deriv = "#0891b2")

base_plot <- function(xlab = "Time t [s]", ylab = "Drawdown s [m]",
                      xlog = TRUE, ylog = FALSE, title = NULL) {
  plot_ly() |>
    layout(title = if (!is.null(title)) list(text = title, font = list(size = 14)),
           xaxis = list(title = xlab, type = if (xlog) "log" else "linear",
                        exponentformat = "power", gridcolor = "#e5e7eb"),
           yaxis = list(title = ylab, type = if (ylog) "log" else "linear",
                        exponentformat = "power", gridcolor = "#e5e7eb"),
           # legend pinned to the bottom edge of the whole figure (not the plot
           # area), so it never overlaps the x-axis title, however many rows it has
           legend = list(orientation = "h", x = 0, xref = "container",
                         y = 0, yref = "container", yanchor = "bottom"),
           margin = list(t = 40), hovermode = "closest",
           plot_bgcolor = "#ffffff", paper_bgcolor = "#ffffff") |>
    config(displaylogo = FALSE,
           toImageButtonOptions = list(format = "png", scale = 2))
}

add_pts <- function(p, x, y, name, color, size = 4, symbol = "circle") {
  add_trace(p, x = x, y = y, type = "scatter", mode = "markers", name = name,
            marker = list(color = color, size = size, symbol = symbol,
                          opacity = 0.75),
            hovertemplate = paste0(name, "<br>t = %{x:.4g} s<br>s = %{y:.4g} m<extra></extra>"))
}

add_curve <- function(p, x, y, name, color, dash = "solid", width = 2.5) {
  add_trace(p, x = x, y = y, type = "scatter", mode = "lines", name = name,
            line = list(color = color, dash = dash, width = width),
            hovertemplate = paste0(name, "<br>t = %{x:.4g} s<br>s = %{y:.4g} m<extra></extra>"))
}

# Shaded time window (drawn as a filled trace so it works on log axes)
add_window <- function(p, t1, t2, y0, y1, name, fill = COL$win) {
  add_trace(p, x = c(t1, t2, t2, t1, t1), y = c(y0, y0, y1, y1, y0),
            type = "scatter", mode = "lines", fill = "toself",
            fillcolor = fill, line = list(width = 0), name = name,
            hoverinfo = "skip")
}

add_vline <- function(p, t, y0, y1, name, color, dash = "dot") {
  add_trace(p, x = c(t, t), y = c(y0, y1), type = "scatter", mode = "lines",
            name = name, line = list(color = color, dash = dash, width = 1.5),
            hovertemplate = paste0(name, ": t = %{x:.4g} s<extra></extra>"))
}

# Semi-log straight line s = a + m log10(t) drawn between t1 and t2
add_semilog_line <- function(p, a, m, t1, t2, name, color, dash = "solid") {
  tt <- 10^seq(log10(t1), log10(t2), length.out = 50)
  add_curve(p, tt, a + m * log10(tt), name, color, dash, width = 2)
}

# ------------------------------------------------------------------------------
# Composite plots
# ------------------------------------------------------------------------------
plot_overview <- function(d, ev, p) {
  ymax <- max(d$s_pw, na.rm = TRUE) * 1.05
  g <- base_plot(title = "Semi-log plot: pumped well vs observation well") |>
    add_pts(d$t, d$s_pw, "Pumped well (measured)", COL$pw) |>
    add_pts(d$t, d$s_ow, paste0("Observation well, r = ", p$r_obs, " m"), COL$ow)
  if (isTRUE(ev$ok)) {
    tt <- 10^seq(log10(min(d$t)), log10(max(d$t)), length.out = 70)
    g <- add_curve(g, tt, ideal_well(tt, p$Q, ev$T, ev$S, p$rw),
                   "Ideal well (W = 0, no storage)", COL$ideal, "dash")
  }
  g |> layout(yaxis = list(range = c(0, ymax)))
}

plot_diagnostic <- function(d, ev, p) {
  dp <- log_derivative(d$t, d$s_pw)
  do <- log_derivative(d$t, d$s_ow)
  dp <- dp[is.finite(dp$dsdlnt) & dp$dsdlnt > 0, ]
  do <- do[is.finite(do$dsdlnt) & do$dsdlnt > 0, ]
  k  <- d$s_pw > 0; ko <- d$s_ow > 1e-4
  ymin <- max(1e-4, min(c(d$s_pw[k], dp$dsdlnt), na.rm = TRUE) / 2)
  ymax <- max(d$s_pw, na.rm = TRUE) * 2
  g <- base_plot(ylab = "s and t·ds/dt [m]", ylog = TRUE,
                 title = "Log-log diagnostic plot with derivative") |>
    add_pts(d$t[k], d$s_pw[k], "Pumped well s", COL$pw, 3) |>
    add_pts(dp$t, dp$dsdlnt, "Pumped well t·ds/dt", COL$deriv, 7, "diamond") |>
    add_pts(d$t[ko], d$s_ow[ko], "Observation well s", COL$ow, 3) |>
    add_pts(do$t, do$dsdlnt, "Obs. well t·ds/dt", "#f59e0b", 6, "triangle-up")
  if (isTRUE(ev$ok)) {
    C <- ev$B$C
    tu <- 10^seq(log10(min(d$t)), log10(min(max(d$t), 50 * min(d$t))), length.out = 20)
    g <- add_curve(g, tu, p$Q * tu / C, "Unit slope s = Q·t/C (wellbore storage)", COL$B, "dash", 2)
    lvl <- p$Q / (4 * pi * ev$T)
    g <- add_curve(g, range(d$t), c(lvl, lvl), "Radial flow: t·ds/dt = Q/(4πT)", COL$A, "dash", 2)
    if (isTRUE(ev$A$ok)) g <- add_vline(g, ev$A$t_rad, ymin, ymax,
                                        "Start of radial flow (Agarwal rule)", "#dc2626")
  }
  g |> layout(yaxis = list(range = log10(c(ymin, ymax))))
}

plot_methodA_obs <- function(d, ev, p, win) {
  ymax <- max(d$s_ow, na.rm = TRUE) * 1.1
  g <- base_plot(title = "Step 1 - Observation well: T and S") |>
    add_window(win[1], win[2], 0, ymax, "Fitting window") |>
    add_pts(d$t, d$s_ow, "Observation well", COL$ow)
  if (isTRUE(ev$ts$ok)) {
    f <- ev$ts$fit
    g <- add_semilog_line(g, f$a, f$m, ev$ts$t0, max(d$t),
                          "Cooper-Jacob line", COL$A)
  }
  g |> layout(yaxis = list(range = c(0, ymax)))
}

plot_methodA_pw <- function(d, ev, p, win) {
  ymax <- max(d$s_pw, na.rm = TRUE) * 1.1
  g <- base_plot(title = "Step 2 - Pumped well: skin factor W") |>
    add_window(win[1], win[2], 0, ymax, "Fitting window") |>
    add_pts(d$t, d$s_pw, "Pumped well", COL$pw)
  if (isTRUE(ev$A$ok)) {
    a <- ev$A
    tt <- 10^seq(log10(min(d$t)), log10(max(d$t)), length.out = 60)
    sCJ <- p$Q / (4 * pi * ev$T) * (log(2.246 * ev$T * tt / (p$rw^2 * ev$S)) + 2 * a$W)
    g <- add_curve(g, tt, sCJ, sprintf("Cooper-Jacob with skin, W = %.2f", a$W), COL$A)
    g <- add_vline(g, a$t_rad, 0, ymax, "Start of radial flow (Agarwal rule)", "#dc2626")
  }
  g |> layout(yaxis = list(range = c(0, ymax)))
}

plot_methodB_loglog <- function(d, ev, p) {
  k <- d$s_pw > 0
  b <- ev$B
  g <- base_plot(ylog = TRUE, title = "Step 1 - Unit-slope line: wellbore storage C") |>
    add_pts(d$t[k], d$s_pw[k], "Pumped well", COL$pw, 3)
  tu <- 10^seq(log10(min(d$t)), log10(max(d$t)), length.out = 40)
  su <- p$Q * tu / b$C
  keep <- su < max(d$s_pw) * 3
  g <- add_curve(g, tu[keep], su[keep], sprintf("s = Q·t/C, C = %.4f m²", b$C), COL$B, "dash", 2)
  g <- add_pts(g, b$unit_pts$t, b$unit_pts$s, "Points used for C (Eq. 8)", "#dc2626", 10, "star")
  g
}

plot_methodB_semilog <- function(d, ev, p) {
  b <- ev$B
  tmax <- min(max(d$t), b$t_m * 30)
  dd <- d[d$t <= tmax, ]
  ymax <- max(dd$s_pw) * 1.1
  g <- base_plot(title = "Step 2 - First straight line (maximum slope), t* and s*") |>
    add_pts(dd$t, dd$s_pw, "Pumped well", COL$pw) |>
    add_semilog_line(b$s_m - b$m * log10(b$t_m), b$m, b$t_star, tmax,
                     "Line of maximum slope", COL$B) |>
    add_vline(b$t_star, 0, ymax, "t* (line crosses s = 0)", "#dc2626") |>
    add_pts(b$t_star, b$s_star, "s* = measured drawdown at t*", "#dc2626", 14, "x")
  g |> layout(yaxis = list(range = c(0, ymax)))
}

plot_ideal_real <- function(d, ev, p) {
  tt <- 10^seq(log10(min(d$t)), log10(max(d$t)), length.out = 70)
  rc_eff <- sqrt(ev$B$C / pi)
  ymax <- max(d$s_pw, na.rm = TRUE) * 1.1
  g <- base_plot(title = "Ideal well vs real well - forward check of both estimates") |>
    add_pts(d$t, d$s_pw, "Measured (pumped well)", COL$pw, 4) |>
    add_curve(tt, ideal_well(tt, p$Q, ev$T, ev$S, p$rw),
              "Ideal well (W = 0, no storage)", COL$ideal, "dash")
  if (isTRUE(ev$A$ok))
    g <- add_curve(g, tt, simulate_test(tt, p$Q, ev$T, ev$S, p$rw, rc_eff, max(ev$A$W, 0))$s_pw,
                   sprintf("Model with W_A = %.2f", ev$A$W), COL$A)
  g <- add_curve(g, tt, simulate_test(tt, p$Q, ev$T, ev$S, p$rw, rc_eff, max(ev$B$W, 0))$s_pw,
                 sprintf("Model with W_B = %.2f", ev$B$W), COL$B, "dashdot")
  g |> layout(yaxis = list(range = c(0, ymax)))
}
