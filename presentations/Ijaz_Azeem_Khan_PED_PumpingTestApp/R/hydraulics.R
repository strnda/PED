# ==============================================================================
# hydraulics.R  -  Pumping-test engine
# ------------------------------------------------------------------------------
# Real well (finite radius) with WELLBORE STORAGE and SKIN in an infinite,
# homogeneous, confined aquifer, pumped at a constant rate.
#
#   Forward model : Laplace-domain solution (Agarwal et al. 1970; Kahuda & Pech
#                   2020) inverted numerically with the Stehfest (1970) algorithm.
#   Method A      : Cooper-Jacob with the skin factor inserted (late time).
#   Method B      : early-time method of Kahuda & Pech (2020), Eq. 34.
#
# Symbols (SI units)
#   Q   pumping rate [m3/s]          T   transmissivity [m2/s]
#   S   storativity [-]              rw  well (screen) radius [m]
#   rc  casing radius where the water level moves [m]
#   W   skin factor = coefficient of additional resistance [-]
#   C   wellbore storage coefficient = pi * rc^2 [m2]
#   CD  dimensionless wellbore storage = C / (2 pi rw^2 S) = rc^2 / (2 rw^2 S)
#   tD  = T t / (S rw^2)             sD  = 2 pi T s / Q
# ==============================================================================

# ---- Stehfest coefficients ---------------------------------------------------
stehfest_V <- function(N = 12) {
  stopifnot(N %% 2 == 0)
  V <- numeric(N)
  for (i in 1:N) {
    acc <- 0
    for (k in floor((i + 1) / 2):min(i, N / 2)) {
      acc <- acc + k^(N / 2) * factorial(2 * k) /
        (factorial(N / 2 - k) * factorial(k) * factorial(k - 1) *
           factorial(i - k) * factorial(2 * k - i))
    }
    V[i] <- (-1)^(N / 2 + i) * acc
  }
  V
}
.V12 <- stehfest_V(12)

# ---- Laplace-domain dimensionless drawdowns ----------------------------------
# Exponentially scaled Bessel functions keep the ratio stable for large p.
lap_sw <- function(p, CD, W) {
  x  <- sqrt(p)
  k0 <- besselK(x, 0, expon.scaled = TRUE)
  k1 <- besselK(x, 1, expon.scaled = TRUE)
  num <- k0 + W * x * k1
  num / (p * (x * k1 + CD * p * num))
}

lap_obs <- function(p, CD, W, rD) {
  x  <- sqrt(p)
  k0 <- besselK(x, 0, expon.scaled = TRUE)
  k1 <- besselK(x, 1, expon.scaled = TRUE)
  k0r <- besselK(rD * x, 0, expon.scaled = TRUE)
  den <- p * (x * k1 + CD * p * (k0 + W * x * k1))
  (k0r / den) * exp(-(rD - 1) * x)
}

stehfest_invert <- function(Fp, tD, V = .V12) {
  N <- length(V)
  vapply(tD, function(t) {
    a <- log(2) / t
    a * sum(V * Fp((1:N) * a))
  }, numeric(1))
}

# ---- Dimensional forward model -----------------------------------------------
# Returns drawdown [m] in the pumped well and, if r_obs is given, in an
# observation well at distance r_obs [m].
simulate_test <- function(t, Q, T, S, rw, rc, W, r_obs = NA) {
  CD <- rc^2 / (2 * rw^2 * S)
  tD <- T * t / (S * rw^2)
  sw <- Q / (2 * pi * T) *
    stehfest_invert(function(p) lap_sw(p, CD, W), tD)
  out <- data.frame(t = t, s_pw = sw)
  if (!is.na(r_obs)) {
    rD <- r_obs / rw
    out$s_ow <- Q / (2 * pi * T) *
      stehfest_invert(function(p) lap_obs(p, CD, W, rD), tD)
    out$s_ow[out$s_ow < 0] <- 0
  }
  out
}

# Ideal well (no skin, no storage) - the reference curve for the skin effect
ideal_well <- function(t, Q, T, S, rw) {
  simulate_test(t, Q, T, S, rw, rc = 1e-9, W = 0)$s_pw
}

# ---- Helpers for data analysis -----------------------------------------------
# Log-binning: averages noisy logger data into bins of equal log-width.
log_bin <- function(t, s, per_cycle = 12) {
  ok <- t > 0 & is.finite(s)
  t <- t[ok]; s <- s[ok]
  lt <- log10(t)
  edges <- seq(floor(min(lt) * per_cycle) / per_cycle,
               ceiling(max(lt) * per_cycle) / per_cycle + 1 / per_cycle,
               by = 1 / per_cycle)
  g <- cut(lt, edges, include.lowest = TRUE)
  b <- data.frame(t = 10^tapply(lt, g, mean), s = tapply(s, g, mean),
                  n = as.vector(table(g)))
  b <- b[!is.na(b$t) & b$n > 0, ]
  rownames(b) <- NULL
  b
}

# Bourdet-type derivative  t ds/dt = ds/d(ln t), on log-binned data
log_derivative <- function(t, s, per_cycle = 12) {
  b <- log_bin(t, s, per_cycle)
  n <- nrow(b)
  if (n < 3) return(data.frame(t = numeric(0), dsdlnt = numeric(0)))
  lt <- log(b$t)
  d <- rep(NA_real_, n)
  for (i in 2:(n - 1)) {
    dl <- lt[i] - lt[i - 1]; dr <- lt[i + 1] - lt[i]
    d[i] <- ((b$s[i] - b$s[i - 1]) / dl * dr +
               (b$s[i + 1] - b$s[i]) / dr * dl) / (dl + dr)
  }
  data.frame(t = b$t, s = b$s, dsdlnt = d)[2:(n - 1), ]
}

# Straight line s = a + m log10(t) through the points within [t1, t2]
fit_semilog <- function(t, s, t1, t2) {
  k <- t >= t1 & t <= t2 & is.finite(s)
  if (sum(k) < 3) return(NULL)
  f <- lm(s[k] ~ log10(t[k]))
  list(a = unname(coef(f)[1]), m = unname(coef(f)[2]), n = sum(k),
       r2 = summary(f)$r.squared, t1 = t1, t2 = t2)
}

# ---- METHOD A: Cooper-Jacob with skin ----------------------------------------
# 1) Observation well, late straight line -> T and S
# 2) Pumped well, late straight line      -> W (averaged over the window)
# Step 1: T and S from the observation well (late straight line)
method_A_TS <- function(d, Q, r_obs, win) {
  fo <- fit_semilog(d$t, d$s_ow, win[1], win[2])
  if (is.null(fo) || fo$m <= 0) return(list(ok = FALSE, msg = "Observation-well window too short."))
  T  <- 0.183 * Q / fo$m                     # Delta s per log cycle = slope m
  t0 <- 10^(-fo$a / fo$m)                    # time where the line crosses s = 0
  S  <- 2.25 * T * t0 / r_obs^2
  list(ok = TRUE, T = T, S = S, t0 = t0, fit = fo,
       u = r_obs^2 * S / (4 * T * win[1]))   # must be < 0.01 for Cooper-Jacob
}

# Step 2: skin factor from the pumped well, Cooper-Jacob equation with skin
#   W = 2 pi T s_w / Q - 1/2 ln(2.246 T t / (rw^2 S))
method_A_W <- function(d, Q, T, S, rw, rc, win) {
  fp <- fit_semilog(d$t, d$s_pw, win[1], win[2])
  if (is.null(fp)) return(list(ok = FALSE, msg = "Pumped-well window too short."))
  k  <- d$t >= win[1] & d$t <= win[2]
  Wi <- 2 * pi * T * d$s_pw[k] / Q - 0.5 * log(2.246 * T * d$t[k] / (rw^2 * S))
  W  <- mean(Wi)
  t_rad <- t_radial_start(T, S, rw, rc, W)
  list(ok = TRUE, W = W, W_sd = sd(Wi), fit = fp,
       T_pw = 0.183 * Q / fp$m,              # T seen by the pumped well
       t_rad = t_rad, radial_ok = win[1] >= t_rad,
       s_skin = Q / (2 * pi * T) * W)
}

# Time at which the pumped-well response reaches the Cooper-Jacob line
# (Agarwal et al. 1970: tD ~ (60 + 3.5 W) CD)
t_radial_start <- function(T, S, rw, rc, W) {
  CD <- rc^2 / (2 * rw^2 * S)
  (60 + 3.5 * max(W, 0)) * CD * S * rw^2 / T
}

# ---- METHOD B: Kahuda & Pech (2020) early-time method -------------------------
# Step 1  C  from the unit-slope (storage) part:  C = Q tB / sB      (Eq. 8)
# Step 2  CD = C / (2 pi rw^2 S)                                     (Eq. 6)
# Step 3  first semi-log straight line = line of MAXIMUM slope;
#         t* = its intersection with the time axis, s* = drawdown at t*
# Step 4  W = (1/0.166) [2 pi T s*/Q - 0.1908 log10(CD) - 0.2681]   (Eq. 34)
method_B <- function(d, Q, T, S, rw, per_cycle = 12, C_override = NA) {
  res <- list(ok = FALSE)
  b <- log_bin(d$t, d$s_pw, per_cycle)
  b <- b[b$s > 0, ]
  if (nrow(b) < 6) { res$msg <- "Not enough data."; return(res) }

  # Step 1: unit-slope points (local log-log slope close to 1)
  ll <- diff(log10(b$s)) / diff(log10(b$t))
  idx <- which(ll > 0.85 & ll < 1.15)
  first_run <- if (length(idx)) idx[cumsum(c(1, diff(idx) != 1)) == 1] else integer(0)
  if (length(first_run) >= 1) {
    pts <- head(first_run, 3)               # earliest, least-affected points
    C <- median(Q * b$t[pts] / b$s[pts])
    unit_slope_found <- TRUE
  } else {
    pts <- 1:2
    C <- median(Q * b$t[pts] / b$s[pts])
    unit_slope_found <- FALSE
  }
  if (!is.na(C_override)) C <- C_override
  CD <- C / (2 * pi * rw^2 * S)

  # Step 3: line of maximum slope on the semi-log plot
  sl <- diff(b$s) / diff(log10(b$t))
  sl_s <- stats::filter(sl, rep(1 / 3, 3), sides = 2)   # light smoothing
  sl_s[is.na(sl_s)] <- sl[is.na(sl_s)]
  j <- which.max(sl_s)
  m <- sl_s[j]
  tm <- sqrt(b$t[j] * b$t[j + 1]); sm <- (b$s[j] + b$s[j + 1]) / 2
  t_star <- tm * 10^(-sm / m)
  s_star <- approx(log10(d$t), d$s_pw, xout = log10(t_star), rule = 2)$y
  if (t_star < min(d$t)) {
    s_star <- approx(log10(b$t), b$s, xout = log10(t_star), rule = 2)$y
  }

  W <- (1 / 0.166) * (2 * pi * T * s_star / Q - 0.1908 * log10(CD) - 0.2681)
  list(ok = TRUE, C = C, CD = CD, unit_pts = b[pts, ], unit_slope_found = unit_slope_found,
       m = m, t_m = tm, s_m = sm, t_star = t_star, s_star = s_star, W = W,
       in_range = CD >= 1e2 && CD <= 1e7 && W >= 0 && W <= 100,
       s_skin = Q / (2 * pi * T) * W)
}

# Skin factor of a sleeve of thickness (rs - rw) and conductivity Ks around a
# well in an aquifer of conductivity K (Hawkins 1956) - reference for the model
hawkins_W <- function(K, Ks, rw, rs) (K / Ks - 1) * log(rs / rw)

# ---- Full evaluation of one test (used by every tab) -------------------------
# ts_source: "obs" = T, S from the observation well; "prior" = known values
# c_source : "data" = C from unit slope (Eq. 8); "geom" = C = pi rc^2
evaluate_test <- function(d, p, win_obs, win_pw, ts_source = "obs",
                          c_source = "data") {
  ts <- method_A_TS(d, p$Q, p$r_obs, win_obs)
  use_prior <- ts_source == "prior" && !is.na(p$T_prior)
  T <- if (use_prior) p$T_prior else ts$T
  S <- if (use_prior) p$S_prior else ts$S
  if (is.null(T) || !is.finite(T)) return(list(ok = FALSE, ts = ts))
  a <- method_A_W(d, p$Q, T, S, p$rw, p$rc, win_pw)
  b <- method_B(d, p$Q, T, S, p$rw,
                C_override = if (c_source == "geom") pi * p$rc^2 else NA)
  list(ok = TRUE, ts = ts, T = T, S = S, used_prior = use_prior, A = a, B = b)
}

# Read one logger file and convert water levels to drawdown (simple QA)
load_test <- function(p, dir = "data") {
  raw <- read.csv(file.path(dir, paste0(p$test_id, ".csv")))
  d <- data.frame(t = raw$time_s,
                  s_pw = raw$wl_pw_m - p$wl_static_pw,
                  s_ow = raw$wl_ow_m - p$wl_static_ow,
                  Q = raw$Q_m3s)
  n_bad <- sum(!complete.cases(d))
  list(raw = raw, d = d[complete.cases(d), ], n_bad = n_bad)
}
