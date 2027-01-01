library(shiny)
library(ggplot2)
library(parallel)
library(later)

# --- United Theme & Palette ---
THEME_PALETTE <- list(
  bg_page      = "#f4f6f9",
  bg_card      = "#ffffff",
  bg_dark      = "#0f172a",
  ink_primary  = "#0f172a",
  ink_body     = "#334155",
  ink_muted    = "#475569",
  border_light = "#e2e8f0",
  accent_blue  = "#2563eb",
  accent_green = "#16a34a",
  accent_red   = "#dc2626",
  accent_amber = "#f59e0b",
  shock_mid    = "#ea580c",
  shock_hi     = "#fef08a"
)

render_app_css <- function(pal) {
  css <- '
    :root {
      --bg-page: __BG_PAGE__;
      --bg-card: __BG_CARD__;
      --bg-dark: __BG_DARK__;
      --ink-primary: __INK_PRIMARY__;
      --ink-body: __INK_BODY__;
      --ink-muted: __INK_MUTED__;
      --border-light: __BORDER_LIGHT__;
      --accent-blue: __ACCENT_BLUE__;
      --accent-green: __ACCENT_GREEN__;
      --accent-red: __ACCENT_RED__;
    }
    body {
      background-color: var(--bg-page);
      color: var(--ink-body);
      font-family: "Inter", "Segoe UI", system-ui, -apple-system, sans-serif;
    }
    .navbar-default {
      background-color: var(--bg-dark);
      border-color: #1e293b;
      border-radius: 0;
      box-shadow: 0 2px 8px rgba(15, 23, 42, 0.14);
    }
    .navbar-default .navbar-brand,
    .navbar-default .navbar-nav > li > a {
      color: #cbd5e1 !important;
      font-weight: 500;
    }
    .navbar-default .navbar-nav > .active > a,
    .navbar-default .navbar-nav > .active > a:focus,
    .navbar-default .navbar-nav > .active > a:hover {
      background-color: #1e293b !important;
      color: #ffffff !important;
      border-bottom: 3px solid var(--accent-blue);
    }
    .well {
      background-color: var(--bg-card);
      border: 1px solid var(--border-light);
      border-radius: 8px;
      box-shadow: 0 1px 3px rgba(15, 23, 42, 0.05);
    }
    .panel-heading-label {
      font-size: 0.78rem;
      font-weight: 700;
      text-transform: uppercase;
      letter-spacing: 0.06em;
      color: var(--ink-muted);
      margin-bottom: 10px;
    }
    .metric-box {
      background: var(--bg-card);
      border: 1px solid var(--border-light);
      border-left: 4px solid var(--accent-blue);
      padding: 13px 15px;
      margin-bottom: 14px;
      border-radius: 8px;
      box-shadow: 0 1px 3px rgba(15, 23, 42, 0.05);
    }
    .metric-title { font-size: 0.72rem; text-transform: uppercase; letter-spacing: 0.05em; color: var(--ink-muted); font-weight: 700; }
    .metric-value { font-size: 1.5rem; font-weight: 700; color: var(--ink-primary); margin-top: 2px; }
    .metric-sub { font-size: 0.8rem; color: var(--ink-muted); margin-top: 2px; }
    .alert-hot { border-left-color: var(--accent-red); }
    .alert-cool { border-left-color: var(--accent-green); }
    .content-card {
      background: var(--bg-card);
      border: 1px solid var(--border-light);
      padding: 22px 26px;
      border-radius: 8px;
      box-shadow: 0 1px 3px rgba(15, 23, 42, 0.05);
      margin-bottom: 18px;
      line-height: 1.65;
    }
    .nav-tabs > li.active > a,
    .nav-tabs > li.active > a:focus,
    .nav-tabs > li.active > a:hover {
      font-weight: 600;
      color: var(--accent-blue);
      border-top: 2px solid var(--accent-blue);
    }
    .btn-primary {
      background-color: var(--accent-blue);
      border-color: var(--accent-blue);
    }
    .btn,
    .btn:focus,
    .btn:active,
    .shiny-bound-output {
      transition: none !important;
      animation: none !important;
    }
    .entry-btn {
      height: 38px;
      padding: 0 14px;
      display: inline-flex;
      align-items: center;
      justify-content: center;
      gap: 6px;
      white-space: nowrap;
      vertical-align: middle;
      transform: none !important;
    }
    .sim-controls-row {
      display: flex;
      justify-content: center;
      align-items: center;
      gap: 8px;
      height: 42px;
      contain: layout style;
    }
    .sim-status-stack {
      height: 46px;
      margin-top: 8px;
      display: block;
      width: 100%;
      overflow: hidden;
      contain: strict;
    }
    #sim_time_text,
    #sim_worker_info {
      display: block;
      width: 100%;
      text-align: center;
      font-variant-numeric: tabular-nums lining-nums;
      font-feature-settings: "tnum" 1, "lnum" 1;
      white-space: nowrap;
      overflow: hidden;
      box-sizing: border-box;
      transform: translateZ(0);
    }
    #sim_time_text {
      height: 24px;
      line-height: 24px;
      font-weight: 700;
      font-size: 1.02rem;
      color: var(--ink-primary);
    }
    #sim_worker_info {
      height: 20px;
      line-height: 20px;
      font-size: 0.78rem;
      color: var(--ink-body);
    }
    .shiny-plot-output {
      overflow: hidden;
    }
    .recalculating,
    .recalculating *,
    .shiny-plot-output.recalculating,
    .shiny-plot-output.recalculating * {
      opacity: 1 !important;
      transition: none !important;
      animation: none !important;
    }
    .shiny-plot-output.recalculating::after {
      display: none !important;
    }
  '
  
  replacements <- c(
    "__BG_PAGE__"      = pal$bg_page,
    "__BG_CARD__"      = pal$bg_card,
    "__BG_DARK__"      = pal$bg_dark,
    "__INK_PRIMARY__"  = pal$ink_primary,
    "__INK_BODY__"     = pal$ink_body,
    "__INK_MUTED__"    = pal$ink_muted,
    "__BORDER_LIGHT__" = pal$border_light,
    "__ACCENT_BLUE__"  = pal$accent_blue,
    "__ACCENT_GREEN__" = pal$accent_green,
    "__ACCENT_RED__"   = pal$accent_red
  )
  
  for (tok in names(replacements)) {
    css <- gsub(tok, replacements[[tok]], css, fixed = TRUE)
  }
  css
}

theme_entry_app <- function(base_size = 13, dark = FALSE) {
  if (dark) {
    theme_minimal(base_size = base_size) +
      theme(
        panel.background  = element_rect(fill = THEME_PALETTE$bg_dark, color = NA),
        plot.background   = element_rect(fill = THEME_PALETTE$bg_card, color = NA),
        panel.grid.major  = element_line(color = "#1e293b", linewidth = 0.4),
        panel.grid.minor  = element_blank(),
        plot.title        = element_text(face = "bold", size = base_size + 1, color = THEME_PALETTE$ink_primary),
        plot.subtitle     = element_text(size = base_size - 2, color = THEME_PALETTE$ink_muted),
        axis.title        = element_text(face = "bold", size = base_size - 1, color = THEME_PALETTE$ink_body),
        axis.text         = element_text(color = THEME_PALETTE$ink_body),
        legend.position   = "bottom",
        legend.background = element_rect(fill = THEME_PALETTE$bg_card, color = NA),
        plot.margin       = margin(t = 10, r = 16, b = 10, l = 16)
      )
  } else {
    theme_minimal(base_size = base_size) +
      theme(
        panel.background  = element_rect(fill = THEME_PALETTE$bg_card, color = NA),
        plot.background   = element_rect(fill = THEME_PALETTE$bg_card, color = NA),
        panel.grid.major  = element_line(color = "#eef2f6", linewidth = 0.5),
        panel.grid.minor  = element_blank(),
        plot.title        = element_text(face = "bold", size = base_size + 1, color = THEME_PALETTE$ink_primary),
        plot.subtitle     = element_text(size = base_size - 2, color = THEME_PALETTE$ink_muted),
        axis.title        = element_text(face = "bold", size = base_size - 1, color = THEME_PALETTE$ink_body),
        axis.text         = element_text(color = THEME_PALETTE$ink_body),
        legend.position   = "bottom",
        legend.background = element_rect(fill = THEME_PALETTE$bg_card, color = NA),
        plot.margin       = margin(t = 10, r = 16, b = 10, l = 16)
      )
  }
}

# --- Physics Constants & Helper Functions ---
k_sg <- 1.7415e-4          # Sutton-Graves constant for Earth air
sigma_sb <- 5.670374419e-8 # Stefan-Boltzmann constant (W / m^2 K^4)
g0 <- 9.80665              # Standard gravity (m/s^2)

get_air_density <- function(altitude_km, H_scale = 7.2) {
  1.225 * exp(-altitude_km / H_scale)
}

# Local speed of sound (m/s) approximation for 30-90 km
get_sound_speed <- function(altitude_km) {
  T_k <- if (altitude_km <= 51) {
    216.65 + (altitude_km - 20) * 1.75
  } else if (altitude_km <= 85) {
    271.0 - (altitude_km - 51) * 2.5
  } else {
    186.0
  }
  sqrt(1.4 * 287.05 * max(170, T_k))
}

calc_heat_flux <- function(rho, v_ms, R_m) {
  k_sg * sqrt(rho / R_m) * (v_ms^3)
}

calc_wall_temp_c <- function(q_wm2, emissivity = 0.85) {
  q_val <- suppressWarnings(as.numeric(q_wm2))[1L]
  eps_val <- suppressWarnings(as.numeric(emissivity))[1L]
  if (length(q_val) == 0L || length(eps_val) == 0L || is.na(q_val) || is.na(eps_val) || eps_val <= 0) {
    return(NA_real_)
  }
  ((max(0, q_val) / (eps_val * sigma_sb))^(1/4)) - 273.15
}

# Billig stand-off distance using local hypersonic Mach number
calc_standoff <- function(R_m, mach = 12) {
  m_eff <- max(1.5, mach)
  R_m * 0.143 * exp(3.24 / (m_eff^2))
}

# Parametric vehicle profile: smoothly transitions from slender sharp tip (R ~ 0.06 m)
# to blunt Apollo/Orion-style capsule (R ~ 4.69 m)
build_capsule_polygon <- function(R_m) {
  blunt_w <- min(1, max(0, (log10(max(0.02, R_m)) - log10(0.06)) / (log10(4.69) - log10(0.06))))
  
  arc_half_angle <- pi * (0.16 + 0.30 * blunt_w)
  theta <- seq(-arc_half_angle, arc_half_angle, length.out = 100)
  r_curve <- R_m * (0.45 + 0.55 * blunt_w)
  shield_x <- r_curve * (1 - cos(theta))
  shield_y <- r_curve * sin(theta)
  
  y_front    <- max(shield_y)
  x_shoulder <- max(shield_x)
  aft_len    <- R_m * (4.2 * (1 - blunt_w) + 0.95 * blunt_w)
  aft_scale  <- 0.35 * (1 - blunt_w) + 0.78 * blunt_w
  y_rear     <- max(y_front * aft_scale, R_m * 0.04)
  x_rear     <- x_shoulder + aft_len
  
  body_df <- data.frame(
    x = c(shield_x, x_rear, x_rear, rev(shield_x)),
    y = c(shield_y, y_rear, -y_rear, -rev(shield_y))
  )
  
  list(
    body = body_df,
    shield = data.frame(x = shield_x, y = shield_y),
    x_shoulder = x_shoulder,
    x_rear = x_rear,
    y_rear = y_rear,
    y_max = max(y_front, y_rear),
    blunt_w = blunt_w
  )
}

# Fast column quantiles with matrixStats fallback
col_quantiles_fast <- function(mat, probs = c(0.05, 0.50, 0.95)) {
  if (requireNamespace("matrixStats", quietly = TRUE)) {
    matrixStats::colQuantiles(mat, probs = probs, drop = FALSE)
  } else {
    t(apply(mat, 2L, stats::quantile, probs = probs, names = FALSE))
  }
}

simulate_nominal <- function(R_m, v0_kms = 7.8, gamma_deg = 2.0, beta = 1500, emissivity = 0.85,
                             n_steps = 240L, dt = 0.75) {
  R_m        <- suppressWarnings(as.numeric(R_m))[1L]
  v0_kms     <- suppressWarnings(as.numeric(v0_kms))[1L]
  gamma_deg  <- suppressWarnings(as.numeric(gamma_deg))[1L]
  beta       <- suppressWarnings(as.numeric(beta))[1L]
  emissivity <- suppressWarnings(as.numeric(emissivity))[1L]
  n_steps    <- suppressWarnings(as.integer(n_steps))[1L]
  dt         <- suppressWarnings(as.numeric(dt))[1L]
  
  if (length(emissivity) == 0L || is.na(emissivity)) {
    stop("simulate_nominal: emissivity is missing/NA", call. = FALSE)
  }
  
  stopifnot(
    length(R_m) == 1L, !is.na(R_m), R_m > 0,
    length(v0_kms) == 1L, !is.na(v0_kms),
    length(gamma_deg) == 1L, !is.na(gamma_deg),
    length(beta) == 1L, !is.na(beta), beta > 0,
    length(emissivity) == 1L, !is.na(emissivity), emissivity > 0,
    length(n_steps) == 1L, !is.na(n_steps), n_steps >= 2L,
    length(dt) == 1L, !is.na(dt), dt > 0
  )
  
  t <- (seq_len(n_steps) - 1L) * dt
  h <- numeric(n_steps)
  v <- numeric(n_steps)
  q <- numeric(n_steps)
  temp <- numeric(n_steps)
  decel <- numeric(n_steps)
  
  h_curr <- 100.0
  v_curr <- v0_kms * 1000
  gamma_rad <- gamma_deg * pi / 180
  
  for (i in seq_len(n_steps)) {
    rho <- get_air_density(h_curr)
    q_wm2 <- calc_heat_flux(rho, v_curr, R_m)
    a_drag <- 0.5 * rho * (v_curr^2) / beta
    
    h[i] <- h_curr
    v[i] <- v_curr / 1000
    q[i] <- q_wm2 / 1e6
    temp[i] <- calc_wall_temp_c(q_wm2, emissivity)
    decel[i] <- a_drag / g0
    
    v_curr <- max(50, v_curr - a_drag * dt)
    h_curr <- max(15, h_curr - (v_curr * sin(gamma_rad) / 1000) * dt)
  }
  
  data.frame(
    t = t, h_km = h, v_kms = v,
    q_mwm2 = q, temp_c = temp, decel_g = decel,
    stringsAsFactors = FALSE
  )
}

# Self-contained, length-0-guarded PSOCK worker closure
make_mc_worker <- function() {
  function(tk, n_steps = 240L, dt = 0.75) {
    tryCatch({
      k_sg_loc <- 1.7415e-4
      sigma_sb_loc <- 5.670374419e-8
      g0_loc <- 9.80665
      
      n_steps <- suppressWarnings(as.integer(n_steps))[1L]
      dt <- suppressWarnings(as.numeric(dt))[1L]
      if (is.na(n_steps) || n_steps < 2L) stop("invalid n_steps")
      if (is.na(dt) || !is.finite(dt) || dt <= 0) stop("invalid dt")
      
      ids <- tk$ids
      m <- length(ids)
      if (m < 1L) stop("empty chunk ids")
      
      R_m        <- suppressWarnings(as.numeric(tk$R_m))[1L]
      v0_kms     <- suppressWarnings(as.numeric(tk$v0_kms))[1L]
      gamma_deg  <- suppressWarnings(as.numeric(tk$gamma_deg))[1L]
      beta       <- suppressWarnings(as.numeric(tk$beta))[1L]
      emissivity <- suppressWarnings(as.numeric(tk$emissivity))[1L]
      
      if (any(!is.finite(c(R_m, v0_kms, gamma_deg, beta, emissivity)))) {
        stop("non-finite vehicle/entry parameters in worker")
      }
      if (R_m <= 0 || beta <= 0 || emissivity <= 0) {
        stop("non-positive R_m, beta, or emissivity in worker")
      }
      
      gamma_draws <- pmax(0.5, stats::rnorm(m, mean = gamma_deg, sd = 0.35))
      beta_draws  <- pmax(200, stats::rnorm(m, mean = beta, sd = beta * 0.12))
      scale_draws <- pmax(1.0, stats::rnorm(m, mean = 7.2, sd = 0.25))
      
      peak_q    <- numeric(m)
      peak_temp <- numeric(m)
      peak_g    <- numeric(m)
      q_mat     <- matrix(0, nrow = m, ncol = n_steps)
      
      inv_eps_sigma <- 1.0 / (emissivity * sigma_sb_loc)
      inv_R_sqrt    <- 1.0 / sqrt(R_m)
      inv_g0        <- 1.0 / g0_loc
      
      for (k in seq_len(m)) {
        h_curr <- 100.0
        v_curr <- v0_kms * 1000.0
        gamma_sin_dt <- sin(gamma_draws[k] * pi / 180.0) * dt / 1000.0
        H_s <- scale_draws[k]
        inv_beta <- 1.0 / beta_draws[k]
        pk_q <- 0.0
        pk_t <- -273.15
        pk_g <- 0.0
        
        for (i in seq_len(n_steps)) {
          rho <- 1.225 * exp(-h_curr / H_s)
          v2 <- v_curr * v_curr
          q_wm2 <- k_sg_loc * sqrt(rho) * inv_R_sqrt * v2 * v_curr
          a_drag <- 0.5 * rho * v2 * inv_beta
          
          q_mw <- q_wm2 * 1e-6
          q_mat[k, i] <- q_mw
          if (isTRUE(q_mw > pk_q)) pk_q <- q_mw
          
          t_c <- (max(0.0, q_wm2) * inv_eps_sigma)^0.25 - 273.15
          if (isTRUE(t_c > pk_t)) pk_t <- t_c
          
          g_load <- a_drag * inv_g0
          if (isTRUE(g_load > pk_g)) pk_g <- g_load
          
          v_curr <- max(50.0, v_curr - a_drag * dt)
          h_curr <- max(15.0, h_curr - v_curr * gamma_sin_dt)
        }
        
        peak_q[k]    <- pk_q
        peak_temp[k] <- pk_t
        peak_g[k]    <- pk_g
      }
      
      list(
        vehicle = as.character(tk$vehicle)[1L],
        q_mat = q_mat,
        peak_q = peak_q,
        peak_temp = peak_temp,
        peak_g = peak_g
      )
    }, error = function(e) {
      structure(list(error = conditionMessage(e)), class = "mc_worker_err")
    })
  }
}

create_mc_cluster <- function(max_workers = 4L) {
  dc <- suppressWarnings(parallel::detectCores(logical = TRUE))
  n_workers <- if (is.na(dc) || dc < 2L) 1L else min(as.integer(max_workers), dc - 1L)
  if (n_workers <= 1L) {
    return(list(cl = NULL, workers = 1L, backend = "lapply"))
  }
  
  cl <- tryCatch(
    parallel::makeCluster(n_workers, type = "PSOCK"),
    error = function(e) NULL
  )
  if (is.null(cl)) {
    return(list(cl = NULL, workers = 1L, backend = "lapply"))
  }
  
  ping <- tryCatch(parallel::clusterCall(cl, function() TRUE), error = function(e) NULL)
  if (is.null(ping) || !all(vapply(ping, isTRUE, logical(1)))) {
    try(parallel::stopCluster(cl), silent = TRUE)
    return(list(cl = NULL, workers = 1L, backend = "lapply"))
  }
  
  list(cl = cl, workers = n_workers, backend = "PSOCK")
}

# Batched parallel runner using PSOCK cluster + L'Ecuyer-CMRG streams
run_mc_batch <- function(vehicles, v0_kms, gamma_deg, beta, emissivity,
                         n_draws = 192L, n_steps = 240L, dt = 0.75, seed = 42L,
                         pool = NULL) {
  t0 <- proc.time()[["elapsed"]]
  n_draws <- max(1L, as.integer(n_draws))
  n_steps <- max(2L, as.integer(n_steps))
  
  owns_pool <- is.null(pool)
  if (owns_pool) {
    pool <- create_mc_cluster(max_workers = 4L)
    on.exit({
      if (!is.null(pool$cl)) {
        try(parallel::stopCluster(pool$cl), silent = TRUE)
      }
    }, add = TRUE)
  }
  
  worker_fn <- make_mc_worker()
  
  workers_ok <- !is.null(pool$cl) && pool$workers > 1L && {
    ping <- tryCatch(parallel::clusterCall(pool$cl, function() TRUE), error = function(e) NULL)
    !is.null(ping) && all(vapply(ping, isTRUE, logical(1)))
  }
  effective_workers <- if (workers_ok) pool$workers else 1L
  
  n_chunks <- max(1L, min(n_draws, effective_workers * 2L))
  tasks <- list()
  for (v in vehicles) {
    grp <- ((seq_len(n_draws) - 1L) %% n_chunks) + 1L
    chunks <- split(seq_len(n_draws), grp)
    for (ch in chunks) {
      if (length(ch) == 0L) next
      tasks[[length(tasks) + 1L]] <- list(
        vehicle = as.character(v$label)[1L],
        R_m = as.numeric(v$R_m)[1L],
        ids = ch,
        v0_kms = as.numeric(v0_kms)[1L],
        gamma_deg = as.numeric(gamma_deg)[1L],
        beta = as.numeric(beta)[1L],
        emissivity = as.numeric(emissivity)[1L]
      )
    }
  }
  
  res <- if (workers_ok) {
    parallel::clusterSetRNGStream(pool$cl, iseed = as.integer(seed))
    parallel::parLapply(pool$cl, tasks, worker_fn, n_steps = n_steps, dt = dt)
  } else {
    set.seed(as.integer(seed))
    lapply(tasks, worker_fn, n_steps = n_steps, dt = dt)
  }
  
  errs <- vapply(res, inherits, logical(1), "mc_worker_err")
  if (any(errs)) {
    msg <- paste(vapply(res[errs], `[[`, character(1), "error"), collapse = "; ")
    stop("Parallel MC worker failed: ", msg)
  }
  
  t_vec <- (seq_len(n_steps) - 1L) * dt
  out <- list(
    elapsed_s = proc.time()[["elapsed"]] - t0,
    cores_used = effective_workers,
    backend = if (workers_ok) "PSOCK" else "lapply",
    version = "v7",
    t = t_vec
  )
  
  for (v in vehicles) {
    sub <- Filter(function(x) identical(x$vehicle, v$label), res)
    q_all <- do.call(rbind, lapply(sub, `[[`, "q_mat"))
    q_q <- col_quantiles_fast(q_all, probs = c(0.05, 0.50, 0.95))
    
    out[[v$key]] <- list(
      t = t_vec,
      q_p05 = q_q[, 1L],
      q_p50 = q_q[, 2L],
      q_p95 = q_q[, 3L],
      peak_q = unlist(lapply(sub, `[[`, "peak_q"), use.names = FALSE),
      peak_temp = unlist(lapply(sub, `[[`, "peak_temp"), use.names = FALSE),
      peak_g = unlist(lapply(sub, `[[`, "peak_g"), use.names = FALSE)
    )
  }
  
  out
}

# --- UI Definition (United Slate-Navy & Cobalt Theme) ---
ui <- navbarPage(
  title = div(
    style = "display:flex; align-items:center; gap:8px; font-weight:700; letter-spacing:0.2px;",
    span("Blunt-Body Entry Lab"),
    span(style = "font-size:0.72em; font-weight:600; background:#1e293b; color:#93c5fd; padding:2px 8px; border-radius:999px;", "TPS & MC")
  ),
  id = "main_nav",
  collapsible = TRUE,
  
  header = tags$head(
    withMathJax(),
    tags$style(HTML(render_app_css(THEME_PALETTE)))
  ),
  
  # =========================================================================
  # TAB 1: INTERACTIVE EXPLORER
  # =========================================================================
  tabPanel(
    "Explorer",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        div(class = "panel-heading-label", "Entry Parameters"),
        div(
          style = "margin-bottom: 14px; display:flex; gap:6px; flex-wrap:wrap;",
          actionButton("preset_sharp", "Sharp (6 cm)", class = "btn-sm btn-danger"),
          actionButton("preset_blunt", "Capsule (4.69 m)", class = "btn-sm btn-success")
        ),
        sliderInput("R_cm", "Nose Radius, R (cm):", min = 2, max = 500, value = 469, step = 1),
        sliderInput("v_kms", "Entry Velocity, v (km/s):", min = 3, max = 12, value = 7.0, step = 0.1),
        sliderInput("alt_km", "Altitude (km):", min = 30, max = 90, value = 60, step = 1),
        sliderInput("emissivity", "Surface Emissivity (ε):", min = 0.5, max = 1.0, value = 0.85, step = 0.01),
        hr(),
        helpText(
          "Sutton–Graves: q = k · √(ρ / R) · v³", br(),
          "Radiative Eq.: q = ε · σ · T⁴"
        )
      ),
      mainPanel(
        width = 9,
        fluidRow(
          column(4, uiOutput("box_flux")),
          column(4, uiOutput("box_temp")),
          column(4, uiOutput("box_standoff"))
        ),
        tabsetPanel(
          tabPanel(
            "Bow Shock Geometry",
            br(),
            div(class = "content-card", style = "padding: 12px;", plotOutput("shockPlot", height = "460px")),
            uiOutput("shock_explanation")
          ),
          tabPanel(
            "Heat Flux vs. Radius",
            br(),
            div(class = "content-card", style = "padding: 12px;",
                plotOutput("fluxPlot", height = "410px"),
                p(class = "metric-sub", style = "margin-top:8px;", "Blunting the nose from 6 cm to 4.69 m reduces stagnation heating by nearly 9×."))
          ),
          tabPanel(
            "Velocity & Altitude Map",
            br(),
            div(class = "content-card", style = "padding: 12px;",
                plotOutput("contourPlot", height = "410px"),
                p(class = "metric-sub", style = "margin-top:8px;", "Stagnation heat flux (MW/m²) across altitude and velocity. Grid is cached per nose radius."))
          )
        )
      )
    )
  ),
  
  # =========================================================================
  # TAB 2: LIVE REENTRY SIMULATION (PSOCK PARALLEL + WARMUP GATE)
  # =========================================================================
  tabPanel(
    "Live Simulation & Info",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        div(class = "panel-heading-label", "Monte Carlo Dispersion"),
        selectInput("sim_vehicle", "Vehicle Profile:",
                    choices = c("Blunt Capsule (R = 4.69 m)" = "blunt",
                                "Sharp Nose (R = 6 cm)" = "sharp",
                                "Compare Both" = "both"),
                    selected = "both"),
        sliderInput("sim_v0", "Entry Interface Speed (km/s):", min = 6.0, max = 11.2, value = 7.8, step = 0.1),
        sliderInput("sim_gamma", "Entry Flight-Path Angle (°):", min = 1.0, max = 6.0, value = 2.0, step = 0.2),
        sliderInput("sim_beta", "Ballistic Coefficient β (kg/m²):", min = 500, max = 4000, value = 1500, step = 100),
        sliderInput("sim_draws", "MC Draws per Vehicle:", min = 64, max = 384, value = 192, step = 64),
        hr(),
        div(
          class = "sim-controls-row",
          actionButton("sim_play", "Play / Pause", class = "btn-primary entry-btn", icon = icon("play")),
          actionButton("sim_reset", "Reset", class = "btn-default entry-btn", icon = icon("rotate-left"))
        ),
        div(
          class = "sim-status-stack",
          textOutput("sim_time_text"),
          textOutput("sim_worker_info")
        ),
        hr(),
        p(class = "metric-sub", strong("Uncertainty Model:"), " Draws vary flight-path angle (σ = 0.35°), ballistic coefficient (σ = 12%), and atmospheric scale height (σ = 0.25 km). Emissivity ε is shared with Explorer.")
      ),
      mainPanel(
        width = 9,
        fluidRow(
          column(3, uiOutput("sim_kpi_alt")),
          column(3, uiOutput("sim_kpi_flux")),
          column(3, uiOutput("sim_kpi_g")),
          column(3, uiOutput("sim_kpi_exceed"))
        ),
        fluidRow(
          column(6, div(class = "content-card", style = "padding: 10px;", plotOutput("simPlotFlux", height = "320px"))),
          column(6, div(class = "content-card", style = "padding: 10px;", plotOutput("simPlotTraj", height = "320px")))
        ),
        div(class = "content-card", style = "padding: 16px 22px;",
            h4(style = "margin-top:0;", "Why \"The Larger Fire Belongs to the Cooler Ship\""),
            p("When a hypersonic vehicle slams into the upper atmosphere, air cannot get out of the way faster than the speed of sound. It compresses instantaneously across a bow shock wave into a glowing plasma at thousands of degrees."),
            tags$ul(
              style = "margin-bottom:0;",
              tags$li(strong("Sharp Nose (High Heating):"), " Produces an oblique or tightly wrapped shock wave very close to the skin. The thin boundary layer conducts intense convective heat directly into the metal tip."),
              tags$li(strong("Blunt Shield (Low Heating):"), " Pushes a strong, detached bow shock far ahead of the vehicle. Over 90% of the kinetic energy is converted into thermal energy in the shock-heated air and swept harmlessly around the sides into the wake.")
            )
        )
      )
    )
  ),
  
  # =========================================================================
  # TAB 3: HISTORY & MATHEMATICS
  # =========================================================================
  tabPanel(
    "History & Maths",
    fluidPage(
      div(class = "content-card",
          h2(style = "margin-top:0;", "Historical Context: Allen & Eggers (1951–1957)"),
          p("In the early 1950s, ballistic missile engineers assumed that a reentry vehicle should be shaped like a needle to pierce the atmosphere with minimal drag. However, sharp tips melted rapidly during testing."),
          p("At the NACA Ames Aeronautical Laboratory in California, ", strong("H. Julian Allen"), " and ", strong("Alfred J. Eggers Jr."),
            " analyzed the energy budget of atmospheric entry. They proved a counterintuitive result: to minimize the total heat transferred to the vehicle, you should ",
            em("maximize"), " pressure drag using a blunt nose. Their landmark paper (", em("A Study of the Motion and Aerodynamic Heating of Ballistic Missiles Entering the Earth's Atmosphere at High Supersonic Speeds"),
            ") was written in 1953, kept classified for national security until 1957, and immediately revolutionized spacecraft design—forming the basis of Mercury, Gemini, Apollo, Soyuz, Orion, and Crew Dragon heat shields.")
      ),
      div(class = "content-card",
          h2(style = "margin-top:0;", "The Governing Mathematics"),
          
          h4("1. Sutton–Graves Stagnation-Point Heating"),
          p("For convective heating at the stagnation point of a blunt body in hypersonic air flow, the heat flux \\(q\\) scales as:"),
          p("$$q = k \\sqrt{\\frac{\\rho_{\\infty}}{R_n}} \\, V_{\\infty}^3$$"),
          tags$ul(
            tags$li("\\(k = 1.7415 \\times 10^{-4}\\) is the Sutton–Graves gas constant for Earth's atmosphere."),
            tags$li("\\(\\rho_{\\infty}\\) is the freestream air density (kg/m³), modeled via \\(\\rho(h) = \\rho_0 e^{-h/H}\\)."),
            tags$li("\\(R_n\\) is the effective nose radius of curvature (m). Because \\(q \\propto R_n^{-1/2}\\), increasing the radius from 0.06 m to 4.69 m reduces heat flux by \\(\\sqrt{4.69 / 0.06} \\approx 8.84\\)."),
            tags$li("\\(V_{\\infty}\\) is the freestream vehicle velocity (m/s).")
          ),
          
          h4("2. Radiative Equilibrium Wall Temperature"),
          p("Assuming the surface radiates all incoming convective heat away into space:"),
          p("$$q = \\varepsilon \\sigma T_w^4 \\implies T_w = \\left( \\frac{q}{\\varepsilon \\sigma} \\right)^{1/4}$$"),
          
          h4("3. Hypersonic Shock Stand-Off Distance (Billig Correlation)"),
          p("For a sphere of radius \\(R_n\\) at hypersonic Mach number \\(M_{\\infty}\\):"),
          p("$$\\frac{\\delta}{R_n} \\approx 0.143 \\exp\\!\\left(\\frac{3.24}{M_{\\infty}^2}\\right)$$")
      )
    )
  )
)

# --- Server Logic ---
server <- function(input, output, session) {
  
  mc_pool <- create_mc_cluster(max_workers = 4L)
  session$onSessionEnded(function() {
    if (!is.null(mc_pool$cl)) {
      try(parallel::stopCluster(mc_pool$cl), silent = TRUE)
    }
  })
  
  # =========================================================================
  # TAB 1 LOGIC
  # =========================================================================
  observeEvent(input$preset_sharp, {
    updateSliderInput(session, "R_cm", value = 6)
    updateSliderInput(session, "v_kms", value = 7.0)
    updateSliderInput(session, "alt_km", value = 60)
  })
  
  observeEvent(input$preset_blunt, {
    updateSliderInput(session, "R_cm", value = 469)
    updateSliderInput(session, "v_kms", value = 7.0)
    updateSliderInput(session, "alt_km", value = 60)
  })
  
  calc_vals <- reactive({
    R_m <- input$R_cm / 100
    v_ms <- input$v_kms * 1000
    rho <- get_air_density(input$alt_km)
    mach_eff <- v_ms / get_sound_speed(input$alt_km)
    q_wm2 <- calc_heat_flux(rho, v_ms, R_m)
    list(
      R_m = R_m, v_ms = v_ms, rho = rho, mach_eff = mach_eff,
      q_mwm2 = q_wm2 / 1e6,
      temp_c = calc_wall_temp_c(q_wm2, input$emissivity),
      delta_m = calc_standoff(R_m, mach = mach_eff)
    )
  })
  
  output$box_flux <- renderUI({
    vals <- calc_vals()
    cls <- if (vals$q_mwm2 > 2.0) "metric-box alert-hot" else "metric-box alert-cool"
    div(class = cls,
        div(class = "metric-title", "Stagnation Heat Flux (q)"),
        div(class = "metric-value", sprintf("%.2f MW/m²", vals$q_mwm2)),
        div(class = "metric-sub", sprintf("Air density ρ ≈ %.2e kg/m³", vals$rho)))
  })
  
  output$box_temp <- renderUI({
    vals <- calc_vals()
    cls <- if (vals$temp_c > 2000) "metric-box alert-hot" else "metric-box alert-cool"
    div(class = cls,
        div(class = "metric-title", "Radiative Equilibrium Temp"),
        div(class = "metric-value", sprintf("%.0f °C", vals$temp_c)),
        div(class = "metric-sub", sprintf("%.0f °F (ε = %.2f)", vals$temp_c * 9/5 + 32, input$emissivity)))
  })
  
  output$box_standoff <- renderUI({
    vals <- calc_vals()
    div(class = "metric-box",
        div(class = "metric-title", sprintf("Shock Stand-Off (Mach %.1f)", vals$mach_eff)),
        div(class = "metric-value", sprintf("%.2f cm", vals$delta_m * 100)),
        div(class = "metric-sub", sprintf("R = %.2f m", vals$R_m)))
  })
  
  output$shockPlot <- renderPlot({
    vals <- calc_vals()
    R <- vals$R_m
    mach_eff <- vals$mach_eff
    delta <- vals$delta_m
    
    cap <- build_capsule_polygon(R)
    body_df <- cap$body
    shield_df <- cap$shield
    
    mach_angle <- asin(min(1, 1 / max(1.5, mach_eff)))
    sweep_k <- 0.18 + 0.55 * sin(mach_angle)
    y_span <- max(cap$y_max * 1.45, R * (1.35 + 8 / max(5, mach_eff)))
    
    y_shock <- seq(-y_span, y_span, length.out = 260)
    Rc <- R * (1.1 + 0.4 * exp(-mach_eff / 18))
    x_shock <- -delta - sweep_k * R * (sqrt(1 + (y_shock / Rc)^2) - 1)
    shock_df <- data.frame(x = x_shock, y = y_shock)
    
    heat_norm <- min(1, max(0, vals$q_mwm2 / 8))
    wall_norm <- min(1, max(0, (vals$temp_c - 600) / 2400))
    
    shock_col  <- grDevices::colorRampPalette(c(THEME_PALETTE$accent_amber, THEME_PALETTE$shock_mid, THEME_PALETTE$shock_hi))(100)[max(1, round(heat_norm * 99) + 1)]
    core_col   <- grDevices::colorRampPalette(c("#fde68a", "#fb923c", "#ffffff"))(100)[max(1, round(heat_norm * 99) + 1)]
    shield_col <- grDevices::colorRampPalette(c("#334155", "#f97316", THEME_PALETTE$accent_red))(100)[max(1, round(wall_norm * 99) + 1)]
    
    outer_poly <- data.frame(
      x = c(shock_df$x, rev(shield_df$x)),
      y = c(shock_df$y, rev(shield_df$y))
    )
    
    ang <- seq(0, 2 * pi, length.out = 80)
    core_rx <- max(delta * 0.45, R * 0.08)
    core_ry <- max(cap$y_max * 0.45, R * 0.25)
    core_poly <- data.frame(
      x = -delta * 0.55 + core_rx * cos(ang),
      y = core_ry * sin(ang)
    )
    
    wake_len <- max(cap$x_rear - cap$x_shoulder, R * 1.3)
    wake_poly <- data.frame(
      x = c(cap$x_rear, cap$x_rear + wake_len, cap$x_rear + wake_len, cap$x_rear),
      y = c(cap$y_rear, cap$y_rear * 1.28, -cap$y_rear * 1.28, -cap$y_rear)
    )
    
    x_left  <- min(shock_df$x) - max(delta * 4.5, R * 2.2)
    x_right <- cap$x_rear + wake_len * 1.18
    y_lim   <- y_span * 1.32
    
    span_x <- x_right - x_left
    arrow_x0 <- x_left + span_x * 0.04
    arrow_x1 <- min(shock_df$x) - span_x * 0.03
    if (arrow_x1 <= arrow_x0 + span_x * 0.10) {
      arrow_x1 <- arrow_x0 + span_x * 0.18
    }
    arrow_y    <- -y_lim * 0.74
    label_y_lo <- -y_lim * 0.87
    
    label_x <- -delta * 0.5
    label_y <- if (delta < R * 0.25) y_span * 0.58 else R * 0.16
    
    p <- ggplot() +
      theme_entry_app(base_size = 13, dark = TRUE) +
      geom_polygon(data = wake_poly, aes(x = x, y = y), fill = "#64748b", alpha = 0.22) +
      geom_polygon(data = outer_poly, aes(x = x, y = y), fill = shock_col, alpha = 0.28 + 0.25 * heat_norm) +
      geom_polygon(data = core_poly, aes(x = x, y = y), fill = core_col, alpha = 0.22 + 0.35 * heat_norm) +
      geom_path(data = shock_df, aes(x = x, y = y), color = shock_col, linewidth = 2.4) +
      geom_polygon(data = body_df, aes(x = x, y = y), fill = "#1e293b", color = "#94a3b8", linewidth = 0.9) +
      geom_path(data = shield_df, aes(x = x, y = y), color = shield_col, linewidth = 4.2) +
      geom_hline(yintercept = 0, linetype = "dotted", color = "#475569", linewidth = 0.6) +
      annotate("segment", x = -delta, xend = 0, y = 0, yend = 0,
               arrow = arrow(ends = "both", length = unit(0.18, "cm")),
               color = "#f87171", linewidth = 1.1)
    
    if (delta < R * 0.25) {
      p <- p +
        annotate("segment", x = -delta * 0.5, xend = label_x, y = 0, yend = label_y - y_span * 0.08,
                 color = "#fca5a5", linewidth = 0.7, linetype = "dashed")
    }
    
    p +
      annotate("label", x = label_x, y = label_y,
               label = sprintf("Stand-off δ = %.2f cm", delta * 100),
               color = "#fef2f2", fill = "#991b1b", fontface = "bold", size = 3.4, label.padding = unit(0.22, "lines")) +
      annotate("label", x = arrow_x0, y = y_span * 0.86, hjust = 0,
               label = "Orange paraboloid: compressed shock layer",
               color = "#ffedd5", fill = "#9a3412", size = 3.0, label.padding = unit(0.22, "lines")) +
      annotate("segment", x = arrow_x0, xend = arrow_x1, y = arrow_y, yend = arrow_y,
               arrow = arrow(length = unit(0.25, "cm")), color = "#38bdf8", linewidth = 1.3) +
      annotate("label", x = arrow_x0, y = label_y_lo, hjust = 0,
               label = sprintf("Mach %.1f  (%.1f km/s)", mach_eff, input$v_kms),
               color = "#e0f2fe", fill = "#0369a1", fontface = "bold", size = 3.2, label.padding = unit(0.22, "lines")) +
      annotate("text", x = cap$x_rear + wake_len * 0.5, y = 0,
               label = "Recirculation\nWake", color = "#cbd5e1", size = 3.2, fontface = "italic") +
      coord_fixed(xlim = c(x_left, x_right), ylim = c(-y_lim, y_lim), clip = "on") +
      labs(
        title = sprintf("Shock Layer & Capsule Profile  |  Mach %.1f  |  q = %.2f MW/m²", mach_eff, vals$q_mwm2),
        subtitle = sprintf("Nose R = %.2f m   ·   Stand-off δ = %.2f cm   ·   Radiative Wall Temp T_w = %.0f °C (ε = %.2f)",
                           R, delta * 100, vals$temp_c, input$emissivity),
        x = "Axial Distance (m)",
        y = "Radial Distance (m)"
      )
  })
  
  output$shock_explanation <- renderUI({
    vals <- calc_vals()
    ratio_vs_capsule <- sqrt(4.69 / max(0.02, vals$R_m))
    regime <- if (vals$R_m < 0.5) {
      "Slender / Sharp Regime: A narrow shock layer stays tightly coupled to the nose, concentrating convective heating."
    } else {
      "Blunt-Body Regime: A detached bow shock pushes peak thermal compression forward, sweeping most enthalpy around the shield."
    }
    thermal_note <- if (vals$temp_c > 2200) {
      "Above typical reusable ceramic limits (~2200 °C): ablative TPS or higher emissivity/bluntness is required."
    } else {
      "Within manageable radiative-equilibrium territory for high-temperature TPS."
    }
    
    div(
      class = "content-card",
      style = "padding: 16px 22px;",
      h4(style = "margin-top:0;", "What This Diagram Shows"),
      tags$ul(
        style = "margin-bottom: 0;",
        tags$li(strong("Orange Paraboloid (Shock Layer): "),
                "The detached hypersonic bow shock curves back as a paraboloid around the nose. Freestream air decelerates almost instantaneously across it, converting kinetic energy into high-temperature gas and plasma."),
        tags$li(strong("Blue Arrow & Mach Readout: "),
                "Indicates incoming freestream velocity and local Mach number M = v / a(h), which controls shock sweep and stand-off distance δ."),
        tags$li(strong("Regime: "), regime),
        tags$li(strong("Scaling vs. 4.69 m capsule: "),
                sprintf("Current heat flux is %.2f× the reference capsule at the same ρ and v (q ∝ 1/√R).", ratio_vs_capsule)),
        tags$li(strong("Thermal state: "), thermal_note)
      )
    )
  })
  
  output$fluxPlot <- renderPlot({
    vals <- calc_vals()
    r_seq <- seq(0.02, 5.0, length.out = 300)
    df <- data.frame(R = r_seq, q = calc_heat_flux(vals$rho, vals$v_ms, r_seq) / 1e6)
    ref_df <- data.frame(
      label = c("Sharp Nose (6 cm)", "Blunt Capsule (4.69 m)"),
      R = c(0.06, 4.69),
      q = calc_heat_flux(vals$rho, vals$v_ms, c(0.06, 4.69)) / 1e6
    )
    ggplot(df, aes(x = R, y = q)) +
      geom_line(color = THEME_PALETTE$accent_blue, linewidth = 1.4) +
      geom_point(data = ref_df, aes(x = R, y = q, color = label), size = 4) +
      geom_point(aes(x = vals$R_m, y = vals$q_mwm2), color = THEME_PALETTE$ink_primary, size = 5.5, shape = 1, stroke = 2) +
      geom_text(data = ref_df, aes(x = R, y = q, label = sprintf("%s\n%.2f MW/m²", label, q)),
                vjust = -1.1, hjust = c(0, 1), size = 3.8, fontface = "bold") +
      scale_color_manual(values = c("Sharp Nose (6 cm)" = THEME_PALETTE$accent_red,
                                    "Blunt Capsule (4.69 m)" = THEME_PALETTE$accent_green)) +
      labs(title = "Stagnation Heat Flux vs. Nose Radius (q ∝ 1/√R)",
           x = "Nose Radius, R (meters)", y = "Stagnation Heat Flux (MW/m²)", color = "Reference") +
      theme_entry_app(base_size = 13.5)
  })
  
  contour_grid <- reactive({
    R_m <- input$R_cm / 100
    grid <- expand.grid(v_kms = seq(3, 12, length.out = 60), alt_km = seq(30, 90, length.out = 60))
    grid$q_mwm2 <- calc_heat_flux(get_air_density(grid$alt_km), grid$v_kms * 1000, R_m) / 1e6
    grid
  }) |> bindCache(input$R_cm)
  
  output$contourPlot <- renderPlot({
    grid <- contour_grid()
    ggplot(grid, aes(x = v_kms, y = alt_km, z = q_mwm2)) +
      geom_raster(aes(fill = log10(q_mwm2 + 1e-4)), interpolate = TRUE) +
      geom_contour(color = "white", alpha = 0.6, bins = 10) +
      geom_point(aes(x = input$v_kms, y = input$alt_km), color = "white", size = 5) +
      geom_point(aes(x = input$v_kms, y = input$alt_km), color = THEME_PALETTE$ink_primary, size = 5, shape = 1, stroke = 1.5) +
      scale_fill_viridis_c(option = "inferno", name = "log₁₀(q [MW/m²])") +
      labs(title = sprintf("Heat Flux Map for R = %.2f m", input$R_cm / 100),
           x = "Entry Velocity (km/s)", y = "Altitude (km)") +
      theme_entry_app(base_size = 13.5)
  })
  
  # =========================================================================
  # TAB 2 LOGIC (PSOCK PARALLEL + WARMUP GATE + BACKPRESSURED ANIMATION)
  # =========================================================================
  sim_running <- reactiveVal(FALSE)
  sim_step <- reactiveVal(1L)
  sim_ready <- reactiveVal(FALSE)
  sim_warming <- reactiveVal(FALSE)
  sim_tick_gen <- reactiveVal(0L)
  
  mc_batch <- reactive({
    req(
      is.numeric(input$sim_v0), length(input$sim_v0) == 1L, is.finite(input$sim_v0),
      is.numeric(input$sim_gamma), length(input$sim_gamma) == 1L, is.finite(input$sim_gamma),
      is.numeric(input$sim_beta), length(input$sim_beta) == 1L, is.finite(input$sim_beta),
      is.numeric(input$emissivity), length(input$emissivity) == 1L, is.finite(input$emissivity),
      is.numeric(input$sim_draws), length(input$sim_draws) == 1L, is.finite(input$sim_draws)
    )
    vehicles <- list(
      list(key = "blunt", label = "Blunt Capsule (4.69 m)", R_m = 4.69),
      list(key = "sharp", label = "Sharp Nose (6 cm)",      R_m = 0.06)
    )
    run_mc_batch(
      vehicles = vehicles,
      v0_kms = input$sim_v0,
      gamma_deg = input$sim_gamma,
      beta = input$sim_beta,
      emissivity = input$emissivity,
      n_draws = input$sim_draws,
      pool = mc_pool
    )
  }) |> bindCache("v7", input$sim_v0, input$sim_gamma, input$sim_beta, input$emissivity, input$sim_draws)
  
  nom_blunt <- reactive({
    req(
      is.numeric(input$sim_v0), length(input$sim_v0) == 1L, is.finite(input$sim_v0),
      is.numeric(input$sim_gamma), length(input$sim_gamma) == 1L, is.finite(input$sim_gamma),
      is.numeric(input$sim_beta), length(input$sim_beta) == 1L, is.finite(input$sim_beta),
      is.numeric(input$emissivity), length(input$emissivity) == 1L, is.finite(input$emissivity)
    )
    simulate_nominal(4.69, input$sim_v0, input$sim_gamma, input$sim_beta, input$emissivity)
  }) |> bindCache("v7", input$sim_v0, input$sim_gamma, input$sim_beta, input$emissivity)
  
  observeEvent(input$main_nav, {
    if (identical(input$main_nav, "Live Simulation & Info") && !sim_ready() && !sim_warming()) {
      sim_warming(TRUE)
      withProgress(message = "wait for a few secs ...", value = 0.2, {
        incProgress(0.3, detail = "Simulating nominal entry")
        invisible(nom_blunt())
        incProgress(0.5, detail = "Running PSOCK Monte Carlo dispersion")
        invisible(mc_batch())
      })
      sim_ready(TRUE)
      sim_warming(FALSE)
    }
  }, ignoreInit = FALSE)
  
  current_idx <- reactive({
    req(sim_ready())
    df <- nom_blunt()
    n <- nrow(df)
    req(n > 0)
    min(max(1L, as.integer(sim_step())), n)
  })
  
  sim_ribbon_df <- reactive({
    req(sim_ready())
    batch <- mc_batch()
    b <- batch$blunt
    s <- batch$sharp
    n_b <- length(b$t)
    n_s <- length(s$t)
    req(n_b > 0, n_s > 0,
        length(b$q_p05) == n_b, length(b$q_p50) == n_b, length(b$q_p95) == n_b,
        length(s$q_p05) == n_s, length(s$q_p50) == n_s, length(s$q_p95) == n_s)
    rbind(
      data.frame(t = b$t, p05 = b$q_p05, p50 = b$q_p50, p95 = b$q_p95,
                 Vehicle = "Blunt Capsule (4.69 m)", stringsAsFactors = FALSE),
      data.frame(t = s$t, p05 = s$q_p05, p50 = s$q_p50, p95 = s$q_p95,
                 Vehicle = "Sharp Nose (6 cm)", stringsAsFactors = FALSE)
    )
  })
  
  schedule_next_tick <- function() {
    gen <- isolate(sim_tick_gen()) + 1L
    sim_tick_gen(gen)
    session$onFlushed(function() {
      if (!isolate(sim_running()) || !isolate(sim_ready())) return()
      if (isolate(sim_tick_gen()) != gen) return()
      later::later(function() {
        if (!isolate(sim_running()) || !isolate(sim_ready())) return()
        if (isolate(sim_tick_gen()) != gen) return()
        n_max <- nrow(isolate(nom_blunt()))
        nxt <- isolate(sim_step()) + 6L
        if (nxt >= n_max) {
          sim_step(n_max)
          sim_running(FALSE)
        } else {
          sim_step(nxt)
          schedule_next_tick()
        }
      }, delay = 0.45)
    }, once = TRUE)
  }
  
  observeEvent(input$sim_play, {
    req(sim_ready())
    next_state <- !sim_running()
    sim_running(next_state)
    if (next_state) {
      if (sim_step() >= nrow(nom_blunt())) sim_step(1L)
      schedule_next_tick()
    } else {
      sim_tick_gen(sim_tick_gen() + 1L)
    }
  })
  
  observeEvent(input$sim_reset, {
    sim_running(FALSE)
    sim_tick_gen(sim_tick_gen() + 1L)
    sim_step(1L)
  })
  
  output$sim_time_text <- renderText({
    req(sim_ready())
    idx <- current_idx()
    t_vec <- nom_blunt()$t
    sprintf("Flight Time: %5.1f s / %5.1f s", t_vec[idx], max(t_vec))
  })
  
  output$sim_worker_info <- renderText({
    req(sim_ready())
    batch <- mc_batch()
    if (identical(batch$backend, "PSOCK") && batch$cores_used > 1L) {
      sprintf("parallel PSOCK (%d workers, %.2f s) [%s]", batch$cores_used, batch$elapsed_s, batch$version)
    } else {
      sprintf("lapply fallback (%.2f s) [%s]", batch$elapsed_s, batch$version)
    }
  })
  
  output$sim_kpi_alt <- renderUI({
    req(sim_ready())
    idx <- current_idx()
    row <- nom_blunt()[idx, , drop = FALSE]
    div(class = "metric-box",
        div(class = "metric-title", "Altitude & Speed"),
        div(class = "metric-value", sprintf("%.1f km", row$h_km)),
        div(class = "metric-sub", sprintf("v = %.2f km/s", row$v_kms)))
  })
  
  output$sim_kpi_flux <- renderUI({
    req(sim_ready())
    idx <- current_idx()
    batch <- mc_batch()
    if (input$sim_vehicle == "sharp") {
      s <- batch$sharp
      i <- min(idx, length(s$q_p50))
      div(class = "metric-box alert-hot",
          div(class = "metric-title", "Sharp Median q"),
          div(class = "metric-value", sprintf("%.2f MW/m²", s$q_p50[i])),
          div(class = "metric-sub", sprintf("p05–p95: %.2f–%.2f", s$q_p05[i], s$q_p95[i])))
    } else {
      b <- batch$blunt
      i <- min(idx, length(b$q_p50))
      div(class = "metric-box alert-cool",
          div(class = "metric-title", "Capsule Median q"),
          div(class = "metric-value", sprintf("%.2f MW/m²", b$q_p50[i])),
          div(class = "metric-sub", sprintf("p05–p95: %.2f–%.2f", b$q_p05[i], b$q_p95[i])))
    }
  })
  
  output$sim_kpi_g <- renderUI({
    req(sim_ready())
    idx <- current_idx()
    batch <- mc_batch()
    target <- if (input$sim_vehicle == "sharp") batch$sharp else batch$blunt
    row <- nom_blunt()[idx, , drop = FALSE]
    div(class = "metric-box",
        div(class = "metric-title", "Deceleration Load"),
        div(class = "metric-value", sprintf("%.1f g", row$decel_g)),
        div(class = "metric-sub", sprintf("MC peak med: %.1f g", stats::median(target$peak_g))))
  })
  
  output$sim_kpi_exceed <- renderUI({
    req(sim_ready())
    batch <- mc_batch()
    target <- if (input$sim_vehicle == "sharp") batch$sharp else batch$blunt
    prob_exceed <- mean(target$peak_temp > 2200) * 100
    cls <- if (prob_exceed > 10) "metric-box alert-hot" else "metric-box alert-cool"
    div(class = cls,
        div(class = "metric-title", "P(T_peak > 2200 °C)"),
        div(class = "metric-value", sprintf("%.1f%%", prob_exceed)),
        div(class = "metric-sub", sprintf("Peak med: %.0f °C", stats::median(target$peak_temp))))
  })
  
  output$simPlotFlux <- renderPlot({
    req(sim_ready())
    idx <- current_idx()
    rib <- sim_ribbon_df()
    df_all <- switch(input$sim_vehicle,
                     "blunt" = rib[rib$Vehicle == "Blunt Capsule (4.69 m)", , drop = FALSE],
                     "sharp" = rib[rib$Vehicle == "Sharp Nose (6 cm)", , drop = FALSE],
                     "both"  = rib)
    
    t_vec <- nom_blunt()$t
    t_now <- t_vec[min(idx, length(t_vec))]
    df_pt <- df_all[abs(df_all$t - t_now) < 1e-9, , drop = FALSE]
    
    ggplot(df_all, aes(x = t, y = p50, color = Vehicle, fill = Vehicle)) +
      geom_ribbon(aes(ymin = p05, ymax = p95), alpha = 0.20, color = NA) +
      geom_line(linewidth = 1.25) +
      geom_vline(xintercept = t_now, linetype = "dashed", color = THEME_PALETTE$ink_muted, alpha = 0.8) +
      geom_point(data = df_pt, size = 4) +
      scale_color_manual(values = c("Blunt Capsule (4.69 m)" = THEME_PALETTE$accent_green,
                                    "Sharp Nose (6 cm)" = THEME_PALETTE$accent_red)) +
      scale_fill_manual(values = c("Blunt Capsule (4.69 m)" = THEME_PALETTE$accent_green,
                                   "Sharp Nose (6 cm)" = THEME_PALETTE$accent_red)) +
      labs(title = "Heat Flux p05 / p50 / p95 Envelope", x = "Time (s)", y = "Heat Flux (MW/m²)") +
      theme_entry_app(base_size = 12.5)
  })
  
  output$simPlotTraj <- renderPlot({
    req(sim_ready())
    idx <- current_idx()
    df <- nom_blunt()
    df_curr <- df[seq_len(idx), , drop = FALSE]
    pt_now <- df[idx, , drop = FALSE]
    q_rng <- range(df$q_mwm2, na.rm = TRUE)
    
    ggplot(df, aes(x = v_kms, y = h_km)) +
      geom_path(color = "#cbd5e1", linewidth = 1, linetype = "dashed") +
      geom_path(data = df_curr, color = THEME_PALETTE$accent_blue, linewidth = 1.65) +
      geom_point(data = pt_now, aes(fill = q_mwm2), shape = 21, color = THEME_PALETTE$ink_primary, stroke = 1.2, size = 5.5) +
      scale_fill_viridis_c(
        option = "inferno",
        name = "q (MW/m²)",
        limits = q_rng,
        breaks = pretty(q_rng, n = 4),
        labels = function(x) sprintf("%.2f", x)
      ) +
      labs(title = "Altitude vs. Velocity Profile", x = "Velocity (km/s)", y = "Altitude (km)") +
      theme_entry_app(base_size = 12.5)
  })
  
  outputOptions(output, "simPlotFlux", suspendWhenHidden = FALSE)
  outputOptions(output, "simPlotTraj", suspendWhenHidden = FALSE)
}

shinyApp(ui = ui, server = server)