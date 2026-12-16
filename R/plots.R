# R/plots.R
# Shared plotting functions for TrailPulse.
# All dygraph functions return dygraphs objects.
# All ggplot functions return ggplot objects.
#
# Depends on: setup.R

# ── Color for mud level name ─────────────────────────────────────────────────
.mud_color <- function(level_name) {
  MUD_COLORS[level_name] %||% "#888"
}

# ── Shared dygraph styling helper ────────────────────────────────────────────
.dy_style <- function(dg, title = NULL, range_selector = TRUE) {
  x_lbl <- paste0(
    "function(d,gran){",
    "var m=['Jan','Feb','Mar','Apr','May','Jun','Jul','Aug','Sep','Oct','Nov','Dec'];",
    "return m[d.getMonth()]+' '+d.getDate();}"
  )
  dg <- dg |>
    dyOptions(
      drawGrid        = TRUE,
      gridLineColor   = "#e0e0e0",
      axisLineColor   = "#999",
      axisLabelColor  = "#555",
      fillAlpha       = 0.15,
      strokeWidth     = 2
    ) |>
    dyAxis("x", axisLabelFormatter = x_lbl) |>
    dyCSS(textConnection("
      .dygraph-legend { font-size: 12px; }
    "))

  if (range_selector) dg <- dg |> dyRangeSelector(height = 24, strokeColor = "")
  if (!is.null(title)) dg <- dyOptions(dg, title = title)
  dg
}

# ── 31-day centred rolling mean — used by climatology ribbons everywhere ────
.rollm <- function(x) zoo::rollapply(x, width = 45L, FUN = mean, na.rm = TRUE,
                                     partial = TRUE, align = "center")

# ── Primary y in cm with secondary inches (÷ 2.54) ───────────────────────────
.scale_y_cm_inches <- function(name_cm, name_in = "inches", ...) {
  scale_y_continuous(
    name = name_cm,
    sec.axis = sec_axis(~ . / CM_PER_INCH, name = name_in),
    ...
  )
}

# Human-readable ski-depth threshold, e.g. "10 cm / 4 in"
.threshold_cm_in_label <- function(threshold_cm = NORDIC_SKI_THRESHOLD_CM) {
  glue("{threshold_cm} cm / {round(threshold_cm / CM_PER_INCH)} in")
}

# ────────────────────────────────────────────────────────────────────────────
# 1.  Current conditions + forecast — 4 compact shared-axis panels
#     (a) Temperature   (b) Precipitation   (c) Soil Moisture (3 depths)
#     (d) Streamflow (optional)
#     All panels use a fractional-day numeric x axis so hourly and daily data
#     align perfectly.  X-axis labels on bottom panel only.
# ────────────────────────────────────────────────────────────────────────────
plot_current_conditions <- function(weather_mud_df, stream_df = NULL,
                                    stream_uv_df = NULL, weather_hourly_df = NULL,
                                    evi_df = NULL) {
  today        <- Sys.Date()
  window_start <- today - 14L
  window_end   <- today + FORECAST_DAYS
  today_year   <- year(today)
  use_hourly   <- !is.null(weather_hourly_df) && nrow(weather_hourly_df) > 0

  wx      <- weather_mud_df |> filter(date >= window_start, date <= window_end)
  hist_wx <- weather_mud_df |> filter(source %in% c("history", "era5"), year(date) < today_year)

  all_dates <- seq(window_start, window_end, by = "day")
  win_dates <- tibble(date = all_dates, doy = yday(all_dates))

  .map_clim <- function(doy_df) {
    win_dates |> left_join(doy_df, by = "doy") |> arrange(date)
  }

  # Fractional-day numeric (days since 1970-01-01) — aligns daily & hourly on same axis
  .hrx <- function(dt) {
    as.numeric(as.Date(dt, tz = PARK_TZ)) +
      (lubridate::hour(dt) + lubridate::minute(dt) / 60) / 24
  }
  .dx <- function(d) as.numeric(d)

  # ── Shared x scale and annotation layers ─────────────────────────────────
  today_n  <- as.numeric(today)
  day_lbl  <- function(d) { lbl <- weekdays(d, abbreviate = TRUE); lbl[d == today] <- "Today"; lbl }
  breaks_x <- all_dates   # tick + label every day

  x_sc <- scale_x_continuous(
    labels       = function(x) day_lbl(as.Date(round(x), origin = "1970-01-01")),
    breaks       = as.numeric(breaks_x),
    minor_breaks = NULL,
    expand       = expansion(add = 0.5)
  )
  fc_shade <- annotate("rect",
                       xmin = today_n, xmax = as.numeric(window_end + 1L),
                       ymin = -Inf, ymax = Inf, fill = "#f0f0f0", alpha = 0.55)
  today_vl <- geom_vline(xintercept = today_n,
                         color = "#888888", linewidth = 0.4, linetype = "dashed")
  fc_label <- annotate("text",
                       x = today_n + 0.25, y = Inf,
                       label = "Forecast \u2192",
                       hjust = 0, vjust = 1, size = 2.8, color = "#aaaaaa")

  th_upper <- theme(
    axis.title.x       = element_blank(),
    axis.text.x        = element_blank(),
    axis.ticks.x       = element_blank(),
    panel.grid.minor.x = element_blank(),
    axis.text.y        = element_text(size = 10),
    plot.margin        = margin(2, 16, 0, 10)   # left/right room for axis titles
  )
  th_bottom <- th_upper + theme(
    axis.text.x  = element_text(size = 10, angle = 45, hjust = 1),
    axis.ticks.x = element_line(),
    plot.margin  = margin(0, 16, 2, 10)
  )

  # ── (a) Temperature ────────────────────────────────────────────────────────
  c2f <- function(c) c * 9 / 5 + 32

  temp_clim <- hist_wx |>
    filter(!is.na(temp_max), !is.na(temp_min)) |>
    mutate(doy = yday(date)) |>
    group_by(doy) |>
    summarise(clim_lo = quantile(temp_min, 0.10, na.rm = TRUE),
              clim_hi = quantile(temp_max, 0.90, na.rm = TRUE), .groups = "drop") |>
    arrange(doy) |> mutate(across(starts_with("clim"), .rollm)) |> .map_clim() |>
    mutate(across(c(clim_lo, clim_hi), c2f), plot_x = .dx(date))

  if (use_hourly) {
    temp_obs <- weather_hourly_df |>
      filter(datetime >= as.POSIXct(window_start, tz = PARK_TZ),
             datetime <  as.POSIXct(window_end + 1L, tz = PARK_TZ),
             !is.na(temperature_2m)) |>
      mutate(temp_f = c2f(temperature_2m), plot_x = .hrx(datetime))
    t_lw <- 0.7
  } else {
    temp_obs <- wx |>
      filter(!is.na(temp_max) | !is.na(temp_min)) |>
      mutate(temp_f = c2f((coalesce(temp_min, temp_max) + coalesce(temp_max, temp_min)) / 2),
             plot_x = .dx(date))
    t_lw <- 1.2
  }

  t_lo <- floor(min(temp_clim$clim_lo,  temp_obs$temp_f, na.rm = TRUE)) - 3
  t_hi <- ceiling(max(temp_clim$clim_hi, temp_obs$temp_f, na.rm = TRUE)) + 3
  if (!is.finite(t_lo)) t_lo <- 14
  if (!is.finite(t_hi)) t_hi <- 95

  p_temp <- ggplot() +
    fc_shade + today_vl + fc_label +
    geom_ribbon(data = temp_clim,
                aes(plot_x, ymin = clim_lo, ymax = clim_hi),
                fill = "#e07030", alpha = 0.20) +
    geom_line(data = temp_obs, aes(plot_x, temp_f),
              color = "#c04010", linewidth = t_lw) +
    scale_y_continuous(name = "Temperature (\u00b0F)", limits = c(t_lo, t_hi)) +
    x_sc + th_upper +
    theme(axis.title.y.left = element_text(size = 10, face = "bold", color = "#c04010",
                                            margin = margin(r = 4)))

  # ── (b) Precipitation + 24h rolling sum ──────────────────────────────────
  if (use_hourly) {
    precip_obs <- weather_hourly_df |>
      filter(datetime >= as.POSIXct(window_start, tz = PARK_TZ),
             datetime <  as.POSIXct(window_end + 1L, tz = PARK_TZ),
             !is.na(precipitation)) |>
      arrange(datetime) |>
      mutate(
        precip_mm = precipitation,
        roll24    = zoo::rollapply(precipitation, width = 24L, FUN = sum,
                                   na.rm = TRUE, fill = NA, align = "right"),
        plot_x    = .hrx(datetime)
      )
    pr_width <- 1 / 24
  } else {
    precip_obs <- wx |>
      filter(!is.na(precip)) |>
      mutate(precip_mm = precip, roll24 = NA_real_, plot_x = .dx(date))
    pr_width <- 0.85
  }

  has_roll24  <- use_hourly && any(!is.na(precip_obs$roll24))
  hr_top      <- max(max(precip_obs$precip_mm, na.rm = TRUE), 0.1)
  roll_top    <- if (has_roll24) max(max(precip_obs$roll24, na.rm = TRUE), 0.1) else 1
  # Secondary axis transforms: plot roll24 in left-axis units
  r2l <- function(r) r * hr_top / roll_top
  l2r <- function(l) l * roll_top / hr_top

  p_precip <- ggplot() +
    fc_shade + today_vl + fc_label +
    geom_col(data = precip_obs, aes(plot_x, precip_mm),
             fill = "#1565C0", alpha = 0.65, width = pr_width) +
    {if (has_roll24)
        geom_line(data = precip_obs |> filter(!is.na(roll24)),
                  aes(plot_x, r2l(roll24)),
                  color = "#0d3d8a", linewidth = 0.9)} +
    scale_y_continuous(
      name     = "Precip (mm/hr)",
      expand   = expansion(mult = c(0, 0.20)),
      sec.axis = if (has_roll24) sec_axis(l2r, name = "24h Sum (mm)") else waiver()
    ) +
    x_sc + th_upper +
    theme(
      axis.title.y.left  = element_text(size = 10, face = "bold", color = "#1565C0",
                                         margin = margin(r = 4)),
      axis.title.y.right = element_text(size = 10, face = "bold", color = "#0d3d8a",
                                         margin = margin(l = 4))
    )

  # ── (c) Soil Moisture — 3 depths ──────────────────────────────────────────
  .sm9 <- function(df) df |>
    mutate(sm9 = 0.50 * coalesce(soil_moisture_0_1, NA_real_) +
                 0.35 * coalesce(soil_moisture_1_3, soil_moisture_0_1) +
                 0.15 * coalesce(soil_moisture_3_9, soil_moisture_0_1))

  sm_clim <- .sm9(hist_wx) |>
    filter(!is.na(sm9)) |>
    mutate(doy = yday(date)) |>
    group_by(doy) |>
    summarise(clim_lo = quantile(sm9, 0.10, na.rm = TRUE),
              clim_hi = quantile(sm9, 0.90, na.rm = TRUE), .groups = "drop") |>
    arrange(doy) |> mutate(across(starts_with("clim"), .rollm)) |> .map_clim() |>
    mutate(plot_x = .dx(date))

  sm_depth_cols  <- c("0\u20131 cm" = "soil_moisture_0_1",
                      "1\u20133 cm" = "soil_moisture_1_3",
                      "3\u20139 cm" = "soil_moisture_3_9")
  sm_colors      <- c("0\u20131 cm" = "#6B3B18", "1\u20133 cm" = "#9B6040",
                      "3\u20139 cm" = "#C49A6C")

  .sm_long <- function(df) {
    df |>
      tidyr::pivot_longer(
        cols      = any_of(unname(sm_depth_cols)),
        names_to  = "depth_key",
        values_to = "sm"
      ) |>
      mutate(depth = factor(names(sm_depth_cols)[match(depth_key, sm_depth_cols)],
                            levels = names(sm_colors))) |>
      filter(!is.na(sm))
  }

  if (use_hourly) {
    sm_hrly_raw <- weather_hourly_df |>
      filter(datetime >= as.POSIXct(window_start, tz = PARK_TZ),
             datetime <  as.POSIXct(window_end + 1L, tz = PARK_TZ))

    # Open-Meteo forecast API only provides soil moisture for recent days;
    # stitch daily wx data for any earlier gap in the 14-day window.
    first_sm_vals <- sm_hrly_raw |>
      filter(!is.na(soil_moisture_0_1)) |>
      pull(datetime)

    if (length(first_sm_vals) > 0) {
      first_sm_date <- as.Date(min(first_sm_vals), tz = PARK_TZ)
      sm_daily_gap <- wx |>
        filter(date >= window_start, date < first_sm_date) |>
        mutate(plot_x = .dx(date) + 0.5) |>   # +0.5 = midday
        .sm_long()
      sm_hrly_part <- sm_hrly_raw |>
        filter(datetime >= as.POSIXct(first_sm_date, tz = PARK_TZ)) |>
        mutate(plot_x = .hrx(datetime)) |>
        .sm_long()
      sm_obs <- bind_rows(sm_daily_gap, sm_hrly_part)
    } else {
      # No hourly sm available at all — fall back to full daily window
      sm_obs <- wx |> mutate(plot_x = .dx(date) + 0.5) |> .sm_long()
    }
    sm_lw <- 0.7
  } else {
    sm_obs <- wx |>
      mutate(plot_x = .dx(date)) |>
      .sm_long()
    sm_lw <- 1.0
  }

  sm_top <- max(sm_clim$clim_hi, sm_obs$sm, na.rm = TRUE) * 1.15
  sm_top <- if (is.finite(sm_top) && sm_top > 0) sm_top else 0.5

  p_sm <- ggplot() +
    fc_shade + today_vl + fc_label +
    geom_ribbon(data = sm_clim |> filter(!is.na(clim_lo)),
                aes(plot_x, ymin = clim_lo, ymax = clim_hi),
                fill = "#c8a47a", alpha = 0.35) +
    geom_line(data = sm_obs, aes(plot_x, sm, color = depth),
              linewidth = sm_lw) +
    scale_color_manual(values = sm_colors, name = NULL) +
    scale_y_continuous(name = "Soil Moisture (m\u00b3/m\u00b3)",
                       limits = c(0, sm_top),
                       expand = expansion(mult = c(0, 0.05))) +
    x_sc + th_upper +
    theme(
      axis.title.y.left  = element_text(size = 10, face = "bold", color = "#6B3B18",
                                        margin = margin(r = 4)),
      legend.position    = c(0.01, 0.99),
      legend.justification = c(0, 1),
      legend.text        = element_text(size = 8),
      legend.key.size    = unit(0.5, "lines"),
      legend.background  = element_rect(fill = alpha("white", 0.7), color = NA)
    )

  # ── (d) TrailPulse Score 1–10 ──────────────────────────────────────────────
  # condition_score = 1 (impassable) → 10 (ideal / bone dry); already in wx/hist_wx
  cond_clim <- hist_wx |>
    filter(!is.na(condition_score)) |>
    mutate(doy = yday(date)) |>
    group_by(doy) |>
    summarise(
      clim_lo = quantile(condition_score, 0.10, na.rm = TRUE),
      clim_hi = quantile(condition_score, 0.90, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(doy) |> mutate(across(starts_with("clim"), .rollm)) |> .map_clim() |>
    mutate(plot_x = .dx(date))

  cond_obs <- wx |>
    filter(!is.na(condition_score)) |>
    mutate(
      plot_x   = .dx(date),
      pt_color = dplyr::case_when(
        condition_score >= 8 ~ CONDITION_COLORS_5["Great"],
        condition_score >= 6 ~ CONDITION_COLORS_5["Good"],
        condition_score >= 2 ~ CONDITION_COLORS_5["Poor"],
        TRUE                 ~ CONDITION_COLORS_5["Avoid"]
      ),
      is_fc = source == "forecast"
    )

  # Colored segments for the TrailPulse Score line.
  # Use hourly condition scores when available — gives ~24x more points so the
  # color changes exactly when the score crosses a band boundary.
  .cond_color <- function(score) dplyr::case_when(
    score >= 8 ~ CONDITION_COLORS_5["Great"],
    score >= 6 ~ CONDITION_COLORS_5["Good"],
    score >= 2 ~ CONDITION_COLORS_5["Poor"],
    TRUE       ~ CONDITION_COLORS_5["Avoid"]
  )

  if (use_hourly) {
    cond_hr <- compute_mud_hourly(weather_hourly_df, wx) |>
      filter(datetime >= as.POSIXct(window_start, tz = PARK_TZ),
             datetime <= as.POSIXct(window_end + 1L, tz = PARK_TZ),
             !is.na(condition_score)) |>
      mutate(plot_x = .hrx(datetime), pt_color = .cond_color(condition_score))
    cond_segs <- cond_hr |>
      arrange(plot_x) |>
      mutate(xend = lead(plot_x), yend = lead(condition_score)) |>
      filter(!is.na(xend))
  } else {
    cond_segs <- cond_obs |>
      arrange(plot_x) |>
      mutate(xend = lead(plot_x), yend = lead(condition_score),
             pt_color = .cond_color(condition_score)) |>
      filter(!is.na(xend))
  }

  # Dual-axis x scale for the top panel (labels on top + bottom)
  x_sc_top <- scale_x_continuous(
    labels       = function(x) day_lbl(as.Date(round(x), origin = "1970-01-01")),
    breaks       = as.numeric(breaks_x),
    minor_breaks = NULL,
    expand       = expansion(add = 0.5),
    sec.axis     = dup_axis(name = NULL)
  )

  p_cond <- ggplot() +
    # Background condition bands
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = 1, ymax = 2,
             fill = CONDITION_COLORS_5["Avoid"], alpha = 0.12) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = 2, ymax = 6,
             fill = CONDITION_COLORS_5["Poor"],  alpha = 0.10) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = 6, ymax = 8,
             fill = CONDITION_COLORS_5["Good"],  alpha = 0.10) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = 8, ymax = 10,
             fill = CONDITION_COLORS_5["Great"], alpha = 0.10) +
    fc_shade + today_vl + fc_label +
    # Go / no-go threshold
    geom_hline(yintercept = 6, linetype = "dashed", color = "#555555", linewidth = 0.5) +
    annotate("text", x = -Inf, y = 6.18, label = "Go \u2191",
             hjust = -0.15, vjust = 0, size = 2.8, color = "#555555") +
    {if (nrow(cond_clim) > 0 && any(!is.na(cond_clim$clim_lo)))
        geom_ribbon(data = cond_clim |> filter(!is.na(clim_lo)),
                    aes(plot_x, ymin = clim_lo, ymax = clim_hi),
                    fill = "#888888", alpha = 0.20)} +
    geom_segment(data = cond_segs,
                 aes(x = plot_x, y = condition_score, xend = xend, yend = yend),
                 color = cond_segs$pt_color, linewidth = 1.8, lineend = "round") +
    geom_point(data = cond_obs,
               aes(plot_x, condition_score, shape = is_fc),
               color = cond_obs$pt_color, size = 2.5, stroke = 0) +
    scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 21), guide = "none") +
    scale_y_continuous(name = "TrailPulse Score (1\u201310)",
                       limits = c(1, 10),
                       breaks = c(2, 4, 6, 8, 10),
                       expand = expansion(mult = c(0, 0.05))) +
    x_sc_top + th_upper +
    theme(
      axis.title.y.left  = element_text(size = 10, face = "bold", color = "#555555",
                                         margin = margin(r = 4)),
      axis.text.x.top    = element_text(size = 9, angle = 45, hjust = 0),
      axis.ticks.x.top   = element_line()
    )

  panels <- list(p_cond, p_temp, p_precip, p_sm)

  # ── (d) EVI — satellite vegetation index, sparse obs, no forecast ─────────
  if (!is.null(evi_df) && nrow(evi_df) > 0) {
    evi_nd <- evi_df |>
      mutate(
        cal_year = year(date),
        doy      = yday(date),
        plot_x   = .dx(date)
      )

    evi_clim <- evi_nd |>
      filter(cal_year < today_year) |>
      group_by(doy) |>
      summarise(
        p25 = quantile(evi, 0.25, na.rm = TRUE),
        p50 = quantile(evi, 0.50, na.rm = TRUE),
        p75 = quantile(evi, 0.75, na.rm = TRUE),
        .groups = "drop"
      ) |>
      arrange(doy) |>
      mutate(across(c(p25, p50, p75), .rollm)) |>
      right_join(
        tibble(doy = yday(all_dates), date = all_dates),
        by = "doy"
      ) |>
      arrange(date) |>
      mutate(plot_x = .dx(date))

    evi_win <- evi_nd |>
      filter(date >= window_start, date <= window_end)

    p_evi <- ggplot() +
      fc_shade + today_vl + fc_label +
      geom_ribbon(data = evi_clim |> filter(!is.na(p25)),
                  aes(plot_x, ymin = p25, ymax = p75),
                  fill = "#84cc16", alpha = 0.25) +
      geom_line(data = evi_clim |> filter(!is.na(p50)),
                aes(plot_x, p50),
                color = "#4a7c00", linewidth = 0.6, linetype = "dashed") +
      {if (nrow(evi_win) > 0)
          list(
            geom_line(data = evi_win, aes(plot_x, evi),
                      color = "#22c55e", linewidth = 1.1),
            geom_point(data = evi_win, aes(plot_x, evi),
                       color = "#22c55e", size = 2.0)
          )} +
      x_sc + th_upper +
      scale_y_continuous(
        name   = "EVI",
        limits = c(0, 1),
        breaks = c(0, 0.25, 0.5, 0.75, 1.0)
      ) +
      theme(axis.title.y.left = element_text(size = 10, face = "bold",
                                              color = "#22c55e",
                                              margin = margin(r = 4)))

    panels <- c(panels, list(p_evi))
  }

  # ── (e) Streamflow — 15-min UV preferred, daily fallback (optional) ────────
  has_daily <- !is.null(stream_df)    && nrow(stream_df)    > 0
  has_uv    <- !is.null(stream_uv_df) && nrow(stream_uv_df) > 0

  if (has_daily || has_uv) {
    sf_hist <- if (has_daily) {
      stream_df |>
        filter(year(date) < today_year, !is.na(discharge_cfs), discharge_cfs > 0)
    } else tibble(date = as.Date(character()), doy = integer(), discharge_cfs = numeric())

    sf_clim <- if (nrow(sf_hist) > 0) {
      sf_hist |>
        mutate(doy = yday(date)) |>
        group_by(doy) |>
        summarise(clim_lo = quantile(discharge_cfs, 0.10, na.rm = TRUE),
                  clim_hi = quantile(discharge_cfs, 0.90, na.rm = TRUE), .groups = "drop") |>
        arrange(doy) |> mutate(across(starts_with("clim"), .rollm)) |> .map_clim() |>
        mutate(plot_x = .dx(date))
    } else NULL

    if (has_uv) {
      sf_win <- stream_uv_df |>
        filter(datetime >= as.POSIXct(window_start, tz = PARK_TZ),
               datetime <= as.POSIXct(window_end + 1L, tz = PARK_TZ),
               discharge_cfs > 0) |>
        mutate(plot_x = .hrx(datetime))
    } else {
      sf_win <- stream_df |>
        filter(date >= window_start, date <= window_end,
               !is.na(discharge_cfs), discharge_cfs > 0) |>
        mutate(plot_x = .dx(date))
    }

    p_sf <- ggplot() +
      fc_shade + today_vl + fc_label +
      {if (!is.null(sf_clim))
          geom_ribbon(data = sf_clim |> filter(!is.na(clim_lo), clim_lo > 0),
                      aes(plot_x, ymin = clim_lo, ymax = clim_hi),
                      fill = "#90c4e4", alpha = 0.40)} +
      geom_line(data = sf_win, aes(plot_x, discharge_cfs),
                color = "#1565C0", linewidth = 1.0) +
      x_sc + th_upper +
      scale_y_log10(name = "Streamflow (cfs)", labels = scales::label_comma()) +
      theme(axis.title.y.left = element_text(size = 10, face = "bold", color = "#1565C0",
                                              margin = margin(r = 4)))

    panels <- c(panels, list(p_sf))
  }

  # Apply x-axis labels only to the bottom panel
  n           <- length(panels)
  panels[[n]] <- panels[[n]] + th_bottom

  # patchwork handles mixed secondary-axis panels correctly — unit.pmax breaks
  # when panels have different numbers of gtable width columns (e.g. precip has
  # a secondary right axis; others don't), causing R to silently recycle the
  # shorter width vector and misalign everything.
  patchwork::wrap_plots(panels, ncol = 1)
}

# ────────────────────────────────────────────────────────────────────────────
# 2. Snow forecast: 14-day history + 7-day forecast (ggplot2)
#    Bars = daily snowfall; line = snow depth
# ────────────────────────────────────────────────────────────────────────────
plot_snow_forecast <- function(weather_df, history_days = HISTORY_DAYS) {
  today  <- Sys.Date()
  window <- weather_df |>
    filter(date >= today - history_days, date <= today + FORECAST_DAYS) |>
    mutate(bar_alpha = if_else(source == "forecast", 0.5, 0.85))

  # Dual-axis: snowfall (bars, left) and snow depth (line, right)
  depth_scale <- max(window$snow_depth, na.rm = TRUE)
  depth_scale <- if (is.finite(depth_scale) && depth_scale > 0) depth_scale else 30
  snow_scale  <- max(window$snowfall, na.rm = TRUE)
  snow_scale  <- if (is.finite(snow_scale) && snow_scale > 0) snow_scale else 5

  ggplot(window, aes(x = date)) +
    geom_col(aes(y = snowfall, alpha = bar_alpha),
             fill = "#64b5f6", width = 0.8, color = NA) +
    geom_line(aes(y = snow_depth * snow_scale / depth_scale),
              color = "#1e88e5", linewidth = 1.2, na.rm = TRUE) +
    geom_point(aes(y = snow_depth * snow_scale / depth_scale),
               color = "#1e88e5", size = 1.5, na.rm = TRUE) +
    geom_vline(xintercept = as.numeric(today) - 0.5, linetype = "dashed",
               color = "#555", linewidth = 0.7) +
    annotate("text", x = today - 0.4, y = snow_scale * 0.95, label = "Today",
             hjust = 1, size = 3, color = "#555") +
    scale_alpha_identity() +
    scale_y_continuous(
      name     = "Snowfall (cm)",
      # Secondary shows snow depth in inches (same dual-metric layout, imperial)
      sec.axis = sec_axis(
        ~ . * depth_scale / snow_scale / CM_PER_INCH,
        name = "Snow Depth (inches)"
      )
    ) +
    scale_x_date(date_breaks = "2 days", date_labels = "%b %d") +
    labs(
      x = NULL,
      caption = "Bars = daily snowfall in cm (light = forecast). Line = snow depth (inches on right)."
    ) +
    theme_trailpulse() +
    theme(
      axis.text.x        = element_text(angle = 30, hjust = 1, size = 8),
      panel.grid.major.x = element_blank()
    )
}

# ────────────────────────────────────────────────────────────────────────────
# 3. Cumulative precip YTD — all years spaghetti + quantile ribbons (ggplot2)
# ────────────────────────────────────────────────────────────────────────────
plot_cumulative_precip_ytd <- function(weather_df) {
  today_year <- year(Sys.Date())

  cumprec <- weather_df |>
    filter(!is.na(precip), source %in% c("history", "era5") | date <= Sys.Date()) |>
    mutate(cal_year = year(date), doy = yday(date)) |>
    group_by(cal_year) |>
    arrange(date) |>
    mutate(cum_precip = cumsum(coalesce(precip, 0))) |>
    ungroup() |>
    mutate(plot_date = as.Date(paste0("2000-", doy), format = "%Y-%j"))

  hist_quants <- cumprec |>
    filter(cal_year < today_year) |>
    group_by(doy, plot_date) |>
    summarise(
      p05 = quantile(cum_precip, 0.05, na.rm = TRUE),
      p25 = quantile(cum_precip, 0.25, na.rm = TRUE),
      p50 = quantile(cum_precip, 0.50, na.rm = TRUE),
      p75 = quantile(cum_precip, 0.75, na.rm = TRUE),
      p95 = quantile(cum_precip, 0.95, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(doy) |>
    mutate(across(c(p05, p25, p50, p75, p95), .rollm))

  hist_lines <- cumprec |> filter(cal_year < today_year)
  cur_line   <- cumprec |> filter(cal_year == today_year)

  ggplot(hist_quants, aes(x = plot_date)) +
    geom_ribbon(aes(ymin = p05, ymax = p95), fill = "#ddd0ce", alpha = 0.50) +
    geom_ribbon(aes(ymin = p25, ymax = p75), fill = "#c09898", alpha = 0.60) +
    geom_line(data = hist_lines,
              aes(y = cum_precip, group = cal_year),
              color = "#c8c8c8", linewidth = 0.2, alpha = 0.5) +
    geom_line(aes(y = p50), color = "#555555", linewidth = 0.9) +
    geom_line(data = cur_line, aes(y = cum_precip),
              color = "#d44000", linewidth = 1.2) +
    scale_x_date(date_labels = "%b", date_breaks = "1 month") +
    labs(x = NULL, y = "Cumulative Precipitation (mm)",
         caption = glue("Bold Line: {today_year} \u2022 Line: Long-term Median \u2022 Bands: Long-term 5\u201395th & 25\u201375th Percentile.\nYear-to-date precip uses the same day of year; the 30-day callout uses the same 30-day window ending today, vs years since {year(WEATHER_START)}.\nData for {PARK_NAME} from OpenMeteo, USGS, and NWS collated by TrailPulse")) +
    theme_trailpulse() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8),
          plot.caption = element_text(size = 7, color = "grey50", hjust = 0))
}

# ────────────────────────────────────────────────────────────────────────────
# 4. Soil wetness history — all years spaghetti + quantile ribbons (ggplot2)
# ────────────────────────────────────────────────────────────────────────────
plot_soil_moisture_history <- function(weather_df) {
  today_year <- year(Sys.Date())

  sm <- weather_df |>
    filter(!is.na(soil_moisture_0_1), source %in% c("history", "era5") | date <= Sys.Date()) |>
    mutate(
      soil_wetness = 0.50 * soil_moisture_0_1 +
                     0.35 * coalesce(soil_moisture_1_3, soil_moisture_0_1) +
                     0.15 * coalesce(soil_moisture_3_9, soil_moisture_0_1),
      cal_year  = year(date),
      doy       = yday(date),
      plot_date = as.Date(paste0("2000-", doy), format = "%Y-%j")
    )

  hist_quants <- sm |>
    filter(cal_year < today_year) |>
    group_by(doy, plot_date) |>
    summarise(
      p05 = quantile(soil_wetness, 0.05, na.rm = TRUE),
      p25 = quantile(soil_wetness, 0.25, na.rm = TRUE),
      p50 = quantile(soil_wetness, 0.50, na.rm = TRUE),
      p75 = quantile(soil_wetness, 0.75, na.rm = TRUE),
      p95 = quantile(soil_wetness, 0.95, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(doy) |>
    mutate(across(c(p05, p25, p50, p75, p95), .rollm))

  hist_lines <- sm |> filter(cal_year < today_year)
  cur_line   <- sm |> filter(cal_year == today_year)

  ggplot(hist_quants, aes(x = plot_date)) +
    geom_ribbon(aes(ymin = p05, ymax = p95), fill = "#ddd0ce", alpha = 0.50) +
    geom_ribbon(aes(ymin = p25, ymax = p75), fill = "#c09898", alpha = 0.60) +
    geom_line(data = hist_lines,
              aes(y = soil_wetness, group = cal_year),
              color = "#c8c8c8", linewidth = 0.3, alpha = 0.5) +
    geom_line(aes(y = p50), color = "#555555", linewidth = 0.9) +
    geom_line(data = cur_line, aes(y = soil_wetness),
              color = "#d44000", linewidth = 1.2) +
    scale_x_date(date_labels = "%b", date_breaks = "1 month") +
    scale_y_continuous(limits = c(0, NA)) +
    labs(x = NULL, y = "Soil Wetness (m\u00b3/m\u00b3)",
         caption = glue("Bold Line: {today_year} \u2022 Line: Long-term Median \u2022 Bands: Long-term 5\u201395th & 25\u201375th Percentile.\n30-day soil callout: mean depth-weighted wetness vs the same window ending on this date in prior years since {year(WEATHER_START)}.\nData for {PARK_NAME} from OpenMeteo, USGS, and NWS collated by TrailPulse")) +
    theme_trailpulse() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8),
          plot.caption = element_text(size = 7, color = "grey50", hjust = 0))
}

# ────────────────────────────────────────────────────────────────────────────
# 5. Daily high temperature — all years spaghetti + quantile ribbons (ggplot2)
# ────────────────────────────────────────────────────────────────────────────
plot_temperature_history <- function(weather_df) {
  today_year <- year(Sys.Date())
  c2f <- function(c) c * 9/5 + 32

  tmp <- weather_df |>
    filter(!is.na(temp_max), source %in% c("history", "era5") | date <= Sys.Date()) |>
    mutate(cal_year   = year(date),
           doy        = yday(date),
           plot_date  = as.Date(paste0("2000-", doy), format = "%Y-%j"),
           temp_max_f = c2f(temp_max))

  hist_quants <- tmp |>
    filter(cal_year < today_year) |>
    group_by(doy, plot_date) |>
    summarise(
      p05 = quantile(temp_max_f, 0.05, na.rm = TRUE),
      p25 = quantile(temp_max_f, 0.25, na.rm = TRUE),
      p50 = quantile(temp_max_f, 0.50, na.rm = TRUE),
      p75 = quantile(temp_max_f, 0.75, na.rm = TRUE),
      p95 = quantile(temp_max_f, 0.95, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(doy) |>
    mutate(across(c(p05, p25, p50, p75, p95), .rollm))

  hist_lines <- tmp |> filter(cal_year < today_year)
  cur_line   <- tmp |> filter(cal_year == today_year)

  ggplot(hist_quants, aes(x = plot_date)) +
    geom_ribbon(aes(ymin = p05, ymax = p95), fill = "#ddd0ce", alpha = 0.50) +
    geom_ribbon(aes(ymin = p25, ymax = p75), fill = "#c09898", alpha = 0.60) +
    geom_line(data = hist_lines,
              aes(y = temp_max_f, group = cal_year),
              color = "#c8c8c8", linewidth = 0.3, alpha = 0.5) +
    geom_line(aes(y = p50), color = "#555555", linewidth = 0.9) +
    geom_line(data = cur_line, aes(y = temp_max_f),
              color = "#d44000", linewidth = 1.2) +
    scale_x_date(date_labels = "%b", date_breaks = "1 month") +
    labs(x = NULL, y = "Daily Max Temperature (\u00b0F)",
         caption = glue("Bold Line: {today_year} \u2022 Line: Long-term Median \u2022 Bands: Long-term 5\u201395th & 25\u201375th Percentile.\nData for {PARK_NAME} from OpenMeteo, USGS, and NWS collated by TrailPulse")) +
    theme_trailpulse() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8),
          plot.caption = element_text(size = 7, color = "grey50", hjust = 0))
}

# ────────────────────────────────────────────────────────────────────────────
# 6. TrailPulse Score history — all years spaghetti + quantile ribbons
# ────────────────────────────────────────────────────────────────────────────
plot_trail_condition_history <- function(weather_df) {
  today_year <- year(Sys.Date())

  # Exclude frozen rows — condition_score is 5.0 (Fair) for frozen by design,
  # which shows as distracting flat lines across winter in the spaghetti.
  tc <- weather_df |>
    filter(source %in% c("history", "era5") | date <= Sys.Date()) |>
    filter(!is.na(condition_score), !frozen) |>
    mutate(
      cal_year  = year(date),
      doy       = yday(date),
      plot_date = as.Date(paste0("2000-", doy), format = "%Y-%j")
    )

  hist_quants <- tc |>
    filter(cal_year < today_year) |>
    group_by(doy, plot_date) |>
    summarise(
      p05 = quantile(condition_score, 0.05, na.rm = TRUE),
      p25 = quantile(condition_score, 0.25, na.rm = TRUE),
      p50 = quantile(condition_score, 0.50, na.rm = TRUE),
      p75 = quantile(condition_score, 0.75, na.rm = TRUE),
      p95 = quantile(condition_score, 0.95, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(doy) |>
    mutate(across(c(p05, p25, p50, p75, p95), .rollm))

  hist_lines <- tc |> filter(cal_year < today_year)
  cur_line   <- tc |> filter(cal_year == today_year)

  ggplot(hist_quants, aes(x = plot_date)) +
    # Background condition bands
    annotate("rect", xmin = as.Date("1999-12-31"), xmax = as.Date("2001-01-01"),
             ymin = 1, ymax = 2,  fill = CONDITION_COLORS_5["Avoid"], alpha = 0.12) +
    annotate("rect", xmin = as.Date("1999-12-31"), xmax = as.Date("2001-01-01"),
             ymin = 2, ymax = 6,  fill = CONDITION_COLORS_5["Poor"],  alpha = 0.10) +
    annotate("rect", xmin = as.Date("1999-12-31"), xmax = as.Date("2001-01-01"),
             ymin = 6, ymax = 8,  fill = CONDITION_COLORS_5["Good"],  alpha = 0.10) +
    annotate("rect", xmin = as.Date("1999-12-31"), xmax = as.Date("2001-01-01"),
             ymin = 8, ymax = 10, fill = CONDITION_COLORS_5["Great"], alpha = 0.10) +
    geom_ribbon(aes(ymin = p05, ymax = p95), fill = "#cccccc", alpha = 0.50) +
    geom_ribbon(aes(ymin = p25, ymax = p75), fill = "#aaaaaa", alpha = 0.60) +
    geom_line(data = hist_lines,
              aes(y = condition_score, group = cal_year),
              color = "#c8c8c8", linewidth = 0.3, alpha = 0.5) +
    geom_line(aes(y = p50), color = "#555555", linewidth = 0.9) +
    geom_line(data = cur_line, aes(y = condition_score),
              color = "#d44000", linewidth = 1.2) +
    geom_hline(yintercept = 6, linetype = "dashed", color = "#555555", linewidth = 0.5) +
    annotate("text", x = as.Date("2000-01-05"), y = 6.2,
             label = "Go / No-Go", hjust = 0, vjust = 0, size = 2.5, color = "#555555") +
    scale_x_date(date_labels = "%b", date_breaks = "1 month") +
    scale_y_continuous(limits = c(1, 10), breaks = c(2, 4, 6, 8, 10),
                       expand = expansion(mult = c(0, 0.05))) +
    labs(x = NULL, y = "TrailPulse Score (1\u201310)",
         caption = glue("Bold Line: {today_year} \u2022 Line: Long-term Median \u2022 Bands: Long-term 5\u201395th & 25\u201375th Percentile.\nAvoid/Poor days are TrailPulse scores below {CONDITION_BREAKS[2]}; the 30-day callout compares that count with the same window in prior years since {year(WEATHER_START)}.\nData for {PARK_NAME} from OpenMeteo collated by TrailPulse")) +
    theme_trailpulse() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8),
          plot.caption = element_text(size = 7, color = "grey50", hjust = 0))
}

# ────────────────────────────────────────────────────────────────────────────
# 6b. Cumulative Good + Great days YTD — all years spaghetti + quantile ribbons
#     Counts calendar-year days with condition_score >= CONDITION_BREAKS[2]
#     (Good or Great bands). Excludes forecast and future dates so the current
#     partial year ends at today without extrapolation.
# ────────────────────────────────────────────────────────────────────────────
compute_cumulative_good_great_days <- function(weather_df,
                                               threshold = CONDITION_BREAKS[2]) {
  weather_df |>
    filter(date <= Sys.Date(), is.na(source) | source != "forecast") |>
    filter(!is.na(condition_score)) |>
    mutate(
      cal_year = year(date),
      doy      = yday(date)
    ) |>
    group_by(cal_year) |>
    arrange(date, .by_group = TRUE) |>
    mutate(cum_good_great_days = cumsum(condition_score >= threshold)) |>
    ungroup() |>
    select(cal_year, doy, date, cum_good_great_days)
}

plot_cumulative_good_great_days <- function(weather_df,
                                            threshold = CONDITION_BREAKS[2]) {
  if (is.null(weather_df) || nrow(weather_df) == 0L) return(invisible(NULL))

  today_year <- year(Sys.Date())
  cum_gg <- compute_cumulative_good_great_days(weather_df, threshold = threshold) |>
    mutate(plot_date = as.Date(paste0("2000-", doy), format = "%Y-%j"))

  if (nrow(cum_gg) == 0L) return(invisible(NULL))

  hist_lines <- cum_gg |> filter(cal_year < today_year)
  cur_line   <- cum_gg |> filter(cal_year == today_year)

  # Exclude leap-only DOY 366 from quantile ribbons so the Dec 31 tail does not
  # jump from switching to the small subset of leap years.
  hist_quants <- hist_lines |>
    filter(doy <= 365L) |>
    group_by(doy, plot_date) |>
    summarise(
      p05 = quantile(cum_good_great_days, 0.05, na.rm = TRUE),
      p25 = quantile(cum_good_great_days, 0.25, na.rm = TRUE),
      p50 = quantile(cum_good_great_days, 0.50, na.rm = TRUE),
      p75 = quantile(cum_good_great_days, 0.75, na.rm = TRUE),
      p95 = quantile(cum_good_great_days, 0.95, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(doy)

  y_lab <- glue("Cumulative Good + Great Days (score \u2265 {threshold})")

  if (nrow(hist_quants) == 0L) {
    return(
      ggplot(cum_gg, aes(x = plot_date, y = cum_good_great_days, group = cal_year)) +
        geom_line(color = "#c8c8c8", linewidth = 0.3, alpha = 0.5) +
        {if (nrow(cur_line) > 1L)
            geom_line(data = cur_line, aes(group = NULL),
                      color = "#d44000", linewidth = 1.2)} +
        {if (nrow(cur_line) == 1L)
            geom_point(data = cur_line, aes(group = NULL),
                       color = "#d44000", size = 2.0)} +
        scale_x_date(date_labels = "%b", date_breaks = "1 month") +
        scale_y_continuous(limits = c(0, NA)) +
        labs(
          x = NULL,
          y = y_lab,
          caption = glue(
            "Days with TrailPulse score \u2265 {threshold} (Good or Great). ",
            "Callouts compare this year's count on the same day of year with prior years since {year(WEATHER_START)}. ",
            "Data for {PARK_NAME} from OpenMeteo collated by TrailPulse"
          )
        ) +
        theme_trailpulse() +
        theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8),
              plot.caption = element_text(size = 7, color = "grey50", hjust = 0))
    )
  }

  ggplot(hist_quants, aes(x = plot_date)) +
    geom_ribbon(aes(ymin = p05, ymax = p95), fill = "#ddd0ce", alpha = 0.50) +
    geom_ribbon(aes(ymin = p25, ymax = p75), fill = "#c09898", alpha = 0.60) +
    geom_line(data = hist_lines,
              aes(y = cum_good_great_days, group = cal_year),
              color = "#c8c8c8", linewidth = 0.3, alpha = 0.5) +
    geom_line(aes(y = p50), color = "#555555", linewidth = 0.9) +
    {if (nrow(cur_line) > 1L)
        geom_line(data = cur_line, aes(y = cum_good_great_days),
                  color = "#d44000", linewidth = 1.2)} +
    {if (nrow(cur_line) == 1L)
        geom_point(data = cur_line, aes(y = cum_good_great_days),
                   color = "#d44000", size = 2.0)} +
    scale_x_date(date_labels = "%b", date_breaks = "1 month") +
    scale_y_continuous(limits = c(0, NA)) +
    labs(
      x = NULL,
      y = y_lab,
      caption = glue(
        "Bold Line: {today_year} \u2022 Line: Long-term Median \u2022 ",
        "Bands: Long-term 5\u201395th & 25\u201375th Percentile.\n",
        "Days with TrailPulse score \u2265 {threshold} (Good or Great). ",
        "Callouts compare this year's count on the same day of year with prior years since {year(WEATHER_START)}. ",
        "Data for {PARK_NAME} from OpenMeteo collated by TrailPulse"
      )
    ) +
    theme_trailpulse() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8),
          plot.caption = element_text(size = 7, color = "grey50", hjust = 0))
}

# ────────────────────────────────────────────────────────────────────────────
# 7. Combined historical conditions — 5-panel patchwork
#    (TrailPulse Score / soil wetness / cumulative precip / temperature / streamflow)
# ────────────────────────────────────────────────────────────────────────────
plot_historical_conditions <- function(weather_df, stream_df) {
  panels <- list(
    plot_trail_condition_history(weather_df),
    plot_soil_moisture_history(weather_df),
    plot_cumulative_precip_ytd(weather_df),
    plot_temperature_history(weather_df)
  )
  p_stream <- plot_streamflow(stream_df)
  if (!is.null(p_stream)) panels <- c(panels, list(p_stream))

  patchwork::wrap_plots(panels, ncol = 1, heights = rep(1, length(panels)))
}

# ────────────────────────────────────────────────────────────────────────────
# 7. Streamflow — all water years spaghetti + quantile ribbons (ggplot2)
# ────────────────────────────────────────────────────────────────────────────
plot_streamflow <- function(stream_df) {
  if (is.null(stream_df) || nrow(stream_df) == 0L) return(invisible(NULL))

  today_cy <- year(Sys.Date())

  sf <- stream_df |>
    filter(!is.na(roll7_cfs)) |>
    mutate(cal_year  = year(date),
           doy       = yday(date),
           plot_date = as.Date(paste0("2000-", doy), format = "%Y-%j"))

  if (nrow(sf) == 0L) return(invisible(NULL))

  hist_quants <- sf |>
    filter(cal_year < today_cy) |>
    group_by(doy, plot_date) |>
    summarise(
      p05 = quantile(roll7_cfs, 0.05, na.rm = TRUE),
      p25 = quantile(roll7_cfs, 0.25, na.rm = TRUE),
      p50 = quantile(roll7_cfs, 0.50, na.rm = TRUE),
      p75 = quantile(roll7_cfs, 0.75, na.rm = TRUE),
      p95 = quantile(roll7_cfs, 0.95, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(doy) |>
    mutate(across(c(p05, p25, p50, p75, p95), .rollm))

  hist_lines <- sf |> filter(cal_year < today_cy)
  cur_line   <- sf |> filter(cal_year == today_cy)

  ggplot(hist_quants, aes(x = plot_date)) +
    geom_ribbon(aes(ymin = p05, ymax = p95), fill = "#ddd0ce", alpha = 0.50) +
    geom_ribbon(aes(ymin = p25, ymax = p75), fill = "#c09898", alpha = 0.60) +
    geom_line(data = hist_lines,
              aes(y = roll7_cfs, group = cal_year),
              color = "#c8c8c8", linewidth = 0.3, alpha = 0.5) +
    geom_line(aes(y = p50), color = "#555555", linewidth = 0.9) +
    geom_line(data = cur_line, aes(y = roll7_cfs),
              color = "#d44000", linewidth = 1.2) +
    scale_x_date(date_labels = "%b", date_breaks = "1 month") +
    scale_y_log10(labels = scales::comma) +
    labs(x = NULL, y = "Streamflow Discharge (cfs, log scale)",
         caption = glue("Bold Line: {today_cy} \u2022 Line: Long-term Median \u2022 Bands: Long-term 5\u201395th & 25\u201375th Percentile.\nData for {PARK_NAME} from OpenMeteo, USGS, and NWS collated by TrailPulse")) +
    theme_trailpulse() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8),
          plot.caption = element_text(size = 7, color = "grey50", hjust = 0))
}

# ────────────────────────────────────────────────────────────────────────────
# 8. EVI (HLS Sentinel-2) — all years spaghetti + quantile ribbons (historical means)
# ────────────────────────────────────────────────────────────────────────────
plot_evi_annual <- function(evi_df) {
  if (is.null(evi_df) || nrow(evi_df) == 0) return(invisible(NULL))

  today_year <- year(Sys.Date())

  nd <- evi_df |>
    mutate(
      cal_year  = year(date),
      doy       = yday(date),
      plot_date = as.Date(paste0("2000-", doy), format = "%Y-%j")
    )

  hist_lines <- nd |> filter(cal_year < today_year)
  cur_line   <- nd |> filter(cal_year == today_year)

  hist_quants <- hist_lines |>
    group_by(doy, plot_date) |>
    summarise(
      p05 = quantile(evi, 0.05, na.rm = TRUE),
      p25 = quantile(evi, 0.25, na.rm = TRUE),
      p50 = quantile(evi, 0.50, na.rm = TRUE),
      p75 = quantile(evi, 0.75, na.rm = TRUE),
      p95 = quantile(evi, 0.95, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(doy)

  if (nrow(hist_quants) > 0) {
    hist_quants <- hist_quants |>
      mutate(across(c(p05, p25, p50, p75, p95), .rollm))
  }

  # Prefer climatology ribbons when history exists; otherwise plot available years
  base <- if (nrow(hist_quants) > 0) {
    ggplot(hist_quants, aes(x = plot_date)) +
      geom_ribbon(aes(ymin = p05, ymax = p95), fill = "#ddd0ce", alpha = 0.50) +
      geom_ribbon(aes(ymin = p25, ymax = p75), fill = "#c09898", alpha = 0.60) +
      geom_line(
        data  = hist_lines,
        aes(y = evi, group = cal_year),
        color = "#c8c8c8", linewidth = 0.3, alpha = 0.5
      ) +
      geom_line(aes(y = p50), color = "#555555", linewidth = 0.9)
  } else {
    ggplot(nd, aes(x = plot_date)) +
      geom_line(aes(y = evi, group = cal_year),
                color = "#c8c8c8", linewidth = 0.3, alpha = 0.5)
  }

  base +
    {if (nrow(cur_line) > 0)
        geom_line(data = cur_line, aes(y = evi),
                  color = "#d44000", linewidth = 1.2)} +
    scale_x_date(date_labels = "%b", date_breaks = "1 month") +
    scale_y_continuous(limits = c(-0.1, 1.0)) +
    labs(
      x       = NULL,
      y       = "EVI (Enhanced Vegetation Index)",
      caption = glue(
        "Bold Line: {today_year} \u2022 Line: Long-term Median \u2022 ",
        "Bands: Long-term 5\u201395th & 25\u201375th Percentile.\n",
        "HLS Sentinel-2 EVI (NASA AppEEARS) for {PARK_NAME} \u2014 TrailPulse"
      )
    ) +
    theme_trailpulse() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8),
          plot.caption = element_text(size = 7, color = "grey50", hjust = 0))
}

# ────────────────────────────────────────────────────────────────────────────
# 6. Cumulative snowfall — all seasons spaghetti + quantile ribbons (ggplot2)
# ────────────────────────────────────────────────────────────────────────────
plot_cumulative_snowfall <- function(weather_df) {
  today_sy <- current_snow_year()
  origin   <- make_date(2000L, SNOW_START_MONTH, SNOW_START_DAY)

  cum_sf <- compute_cumulative_snowfall(weather_df) |>
    mutate(plot_date = origin + doss - 1L)

  hist_quants <- cum_sf |>
    filter(snow_year < today_sy) |>
    group_by(doss, plot_date) |>
    summarise(
      p05 = quantile(cum_snowfall_cm, 0.05, na.rm = TRUE),
      p25 = quantile(cum_snowfall_cm, 0.25, na.rm = TRUE),
      p50 = quantile(cum_snowfall_cm, 0.50, na.rm = TRUE),
      p75 = quantile(cum_snowfall_cm, 0.75, na.rm = TRUE),
      p95 = quantile(cum_snowfall_cm, 0.95, na.rm = TRUE),
      .groups = "drop"
    )

  hist_lines <- cum_sf |> filter(snow_year < today_sy)
  cur_line   <- cum_sf |> filter(snow_year == today_sy)

  if (nrow(hist_quants) == 0) {
    return(
      ggplot(cum_sf, aes(x = plot_date, y = cum_snowfall_cm, group = snow_year)) +
        geom_line(color = "#c8c8c8", linewidth = 0.3, alpha = 0.5) +
        {if (nrow(cur_line) > 0)
            geom_line(data = cur_line, aes(group = NULL),
                      color = "#d44000", linewidth = 1.2)} +
        scale_x_date(date_labels = "%b", date_breaks = "1 month") +
        .scale_y_cm_inches("Cumulative Snowfall (cm)") +
        labs(x = NULL,
             caption = glue("Winter season {SNOW_SEASON_LABEL}. Data for {PARK_NAME} \u2014 TrailPulse")) +
        theme_trailpulse()
    )
  }

  ggplot(hist_quants, aes(x = plot_date)) +
    geom_ribbon(aes(ymin = p05, ymax = p95), fill = "#ddd0ce", alpha = 0.50) +
    geom_ribbon(aes(ymin = p25, ymax = p75), fill = "#c09898", alpha = 0.60) +
    geom_line(data = hist_lines,
              aes(y = cum_snowfall_cm, group = snow_year),
              color = "#c8c8c8", linewidth = 0.3, alpha = 0.5) +
    geom_line(aes(y = p50), color = "#555555", linewidth = 0.9) +
    geom_line(data = cur_line, aes(y = cum_snowfall_cm),
              color = "#d44000", linewidth = 1.2) +
    scale_x_date(date_labels = "%b", date_breaks = "1 month") +
    .scale_y_cm_inches("Cumulative Snowfall (cm)") +
    labs(x = NULL,
         caption = glue("Bold Line: {today_sy}\u2013{today_sy + 1} ({SNOW_SEASON_LABEL}) \u2022 Line: Long-term Median \u2022 Bands: Long-term 5\u201395th & 25\u201375th Percentile.\nData for {PARK_NAME} from OpenMeteo, USGS, and NWS collated by TrailPulse")) +
    theme_trailpulse() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8),
          plot.caption = element_text(size = 7, color = "grey50", hjust = 0))
}

# ────────────────────────────────────────────────────────────────────────────
# 7. Peak snow depth per winter – bar chart (ggplot2)
# ────────────────────────────────────────────────────────────────────────────
plot_snow_depth_history <- function(weather_df) {
  today_sy <- current_snow_year()
  peak     <- compute_peak_snow_depth(weather_df) |>
    filter(snow_year >= year(WEATHER_START))

  ggplot(peak, aes(x = snow_year, y = peak_depth_cm)) +
    geom_col(
      aes(fill = snow_year == today_sy),
      width = 0.7,
      show.legend = FALSE
    ) +
    scale_fill_manual(values = c("FALSE" = "#b0d4ec", "TRUE" = "#1e88e5")) +
    geom_text(
      data = filter(peak, snow_year == today_sy),
      aes(label = glue("{round(peak_depth_cm)} cm")),
      vjust = -0.5, size = 3.5, color = "#1e88e5", fontface = "bold"
    ) +
    .scale_y_cm_inches("Peak Snow Depth (cm)") +
    labs(
      x = glue("Snow Season (year starting {month.abb[SNOW_START_MONTH]})"),
      title = "Peak Snow Depth by Winter"
    ) +
    theme_trailpulse() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8))
}

# ────────────────────────────────────────────────────────────────────────────
# 7b. Cumulative ski days by winter (snow_depth >= park threshold)
# ────────────────────────────────────────────────────────────────────────────
plot_nordic_ski_index <- function(weather_df,
                                  threshold_cm = NORDIC_SKI_THRESHOLD_CM) {
  today_sy <- current_snow_year()
  thr_lab  <- .threshold_cm_in_label(threshold_cm)
  idx <- compute_nordic_ski_index(weather_df, threshold_cm = threshold_cm) |>
    filter(snow_year >= year(WEATHER_START))

  if (nrow(idx) == 0) return(invisible(NULL))

  ggplot(idx, aes(x = snow_year, y = skiable_days)) +
    geom_col(
      aes(fill = snow_year == today_sy),
      width = 0.7,
      show.legend = FALSE
    ) +
    scale_fill_manual(values = c("FALSE" = "#b0d4ec", "TRUE" = "#1e88e5")) +
    geom_text(
      data = filter(idx, snow_year == today_sy),
      aes(label = skiable_days),
      vjust = -0.5, size = 3.5, color = "#1e88e5", fontface = "bold"
    ) +
    labs(
      x = glue("Snow Season (year starting {month.abb[SNOW_START_MONTH]})"),
      y = glue("Cumulative ski days (\u2265{thr_lab})"),
      title = glue("Cumulative Ski Days (\u2265{thr_lab} depth)"),
      caption = glue(
        "Winter season {SNOW_SEASON_LABEL}. ",
        "Count of days with mean snow depth \u2265 {thr_lab}."
      )
    ) +
    theme_trailpulse() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
          plot.caption = element_text(size = 7, color = "grey50", hjust = 0))
}

# ────────────────────────────────────────────────────────────────────────────
# Shared: add Bayesian smooth (brms y ~ s(x)) CrI ribbon to a ggplot.
# Linear regression overlays are intentionally omitted from Historical Trends.
# ────────────────────────────────────────────────────────────────────────────
.add_bayes_trend_bands <- function(p, fit_df, x_col, y_col, seed,
                                   sm_color = "#e65100",
                                   sm_fill = "#ffcc80",
                                   ...) {
  # Ignore legacy lm_* args from older call sites
  if (nrow(fit_df) >= 8L) {
    sband <- bayes_smooth_band(fit_df, x = x_col, y = y_col, seed = seed)
    if (!is.null(sband)) {
      p <- p +
        geom_ribbon(
          data = sband,
          aes(x = x, ymin = .lower, ymax = .upper),
          inherit.aes = FALSE,
          fill = sm_fill, alpha = 0.25
        ) +
        geom_line(
          data = sband,
          aes(x = x, y = .mean),
          inherit.aes = FALSE,
          color = sm_color, linewidth = 0.9
        )
    }
  }
  p
}

# Empty placeholder panel used when a series has no rows
.trend_panel_empty <- function(title) {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = "No data") +
    theme_void() +
    labs(title = title)
}

# ────────────────────────────────────────────────────────────────────────────
# Shared annual trend panel: points/line + brms spline CrI only
# ────────────────────────────────────────────────────────────────────────────
.trend_panel_bayes <- function(df, x_col, y_col, y_lab, title,
                               x_lab = NULL,
                               line_color = "#90caf9",
                               point_color = "#1565c0",
                               sm_color = "#e65100",
                               sm_fill = "#ffcc80",
                               seed = 123L) {
  if (nrow(df) == 0) return(.trend_panel_empty(title))

  fit_df  <- df |> filter(!incomplete)
  cur_df  <- df |> filter(is_current)
  hist_df <- df |> filter(!is_current)

  p <- ggplot(df, aes(x = .data[[x_col]], y = .data[[y_col]])) +
    geom_line(data = fit_df, color = line_color, linewidth = 0.6, na.rm = TRUE) +
    geom_point(data = hist_df, color = point_color, size = 2, na.rm = TRUE)

  p <- .add_bayes_trend_bands(
    p, fit_df, x_col, y_col, seed = seed,
    sm_color = sm_color, sm_fill = sm_fill
  )

  if (nrow(cur_df) > 0) {
    p <- p +
      geom_point(
        data = cur_df, size = 2.8, shape = 21,
        fill = if (any(cur_df$incomplete)) "white" else point_color,
        color = point_color, stroke = 1.2
      )
  }

  p +
    labs(x = x_lab, y = y_lab, title = title) +
    theme_trailpulse() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8))
}

# Annotate a snow-year series with current / incomplete flags
.snow_year_flags <- function(df, today_sy, in_season_now) {
  df |>
    mutate(
      is_current = snow_year == today_sy,
      incomplete = is_current & in_season_now
    )
}

# Month labels for day-of-snow-season axis (synthetic season calendar)
.doss_month_breaks_labels <- function() {
  origin <- make_date(2000L, SNOW_START_MONTH, SNOW_START_DAY)
  # Label at the 1st of each month that falls in the snow season window
  candidates <- seq(origin, origin + 300L, by = "1 month")
  in_win <- is_snow_season(candidates)
  doss <- as.integer(candidates[in_win] - origin) + 1L
  list(breaks = doss, labels = month.abb[month(candidates[in_win])])
}

# ────────────────────────────────────────────────────────────────────────────
# 7b2. Snow Historical Trends — season totals → depth means → timing
# Bayesian smooth only (brms y ~ s(year), 95% CrI). Incomplete season excluded.
# ────────────────────────────────────────────────────────────────────────────
plot_historical_ski_trends <- function(weather_df,
                                       threshold_cm = NORDIC_SKI_THRESHOLD_CM,
                                       cover_threshold_cm = 10) {
  today_sy <- current_snow_year()
  thr_lab  <- .threshold_cm_in_label(threshold_cm)
  cover_lab <- .threshold_cm_in_label(cover_threshold_cm)
  in_season_now <- isTRUE(is_snow_season(Sys.Date())[[1]])
  start_yr <- year(WEATHER_START)

  total_sf <- compute_season_total_snowfall(weather_df) |>
    .snow_year_flags(today_sy, in_season_now)

  days_snow <- compute_days_with_snow(weather_df) |>
    .snow_year_flags(today_sy, in_season_now)

  ski <- compute_nordic_ski_index(weather_df, threshold_cm = threshold_cm) |>
    filter(snow_year >= start_yr) |>
    .snow_year_flags(today_sy, in_season_now)

  peak <- compute_peak_snow_depth(weather_df) |>
    filter(snow_year >= start_yr) |>
    .snow_year_flags(today_sy, in_season_now)

  djfm <- compute_mean_depth_djfm(weather_df) |>
    .snow_year_flags(today_sy, in_season_now)

  white <- compute_white_holidays_depth(weather_df) |>
    .snow_year_flags(today_sy, in_season_now)

  cover <- compute_snow_cover_bounds(weather_df, threshold_cm = cover_threshold_cm) |>
    .snow_year_flags(today_sy, in_season_now)

  if (nrow(total_sf) == 0 && nrow(peak) == 0 && nrow(ski) == 0) {
    return(invisible(NULL))
  }

  season_lab <- glue(
    "Snow season starting {month.abb[SNOW_START_MONTH]} ({SNOW_SEASON_LABEL})"
  )
  ci_note <- paste(
    "Band + line: Bayesian smooth (brms, y ~ s(year)) posterior mean with 95% CrI.",
    "Incomplete current season excluded from smooths."
  )

  # ── Season totals ──────────────────────────────────────────────────────────
  p_total <- .trend_panel_bayes(
    total_sf, "snow_year", "total_snowfall_cm",
    y_lab = "Total snowfall (cm)",
    title = "Total Seasonal Snowfall",
    x_lab = NULL,
    seed = 201L
  ) + .scale_y_cm_inches("Total snowfall (cm)")

  p_days <- .trend_panel_bayes(
    days_snow, "snow_year", "days_with_snow",
    y_lab = "Days with snow (depth > 0)",
    title = "Days with Snow on the Ground",
    x_lab = NULL,
    seed = 202L
  )

  p_ski <- .trend_panel_bayes(
    ski, "snow_year", "skiable_days",
    y_lab = glue("Cumulative ski days (\u2265{thr_lab})"),
    title = glue("Cumulative Ski Days (\u2265{thr_lab})"),
    x_lab = NULL,
    seed = 203L
  )

  # ── Depth means ────────────────────────────────────────────────────────────
  p_peak <- .trend_panel_bayes(
    peak, "snow_year", "peak_depth_cm",
    y_lab = "Peak snow depth (cm)",
    title = "Peak Snow Depth",
    x_lab = NULL,
    seed = 204L
  ) + .scale_y_cm_inches("Peak snow depth (cm)")

  p_djfm <- .trend_panel_bayes(
    djfm, "snow_year", "mean_djfm_depth_cm",
    y_lab = "Mean depth (cm)",
    title = "Mean Snow Depth DJFM (Dec\u2013Mar)",
    x_lab = NULL,
    seed = 205L
  ) + .scale_y_cm_inches("Mean DJFM depth (cm)")

  p_white <- .trend_panel_bayes(
    white, "snow_year", "mean_white_holidays_cm",
    y_lab = "Mean depth (cm)",
    title = "White Holidays (Dec 25\u2013Jan 2)",
    x_lab = NULL,
    seed = 206L
  ) + .scale_y_cm_inches("Mean White Holidays depth (cm)")

  # ── Timing: first / last day with depth > 10 cm (ribbon) ───────────────────
  p_cover <- {
    if (nrow(cover) == 0 || all(is.na(cover$first_doss) & is.na(cover$last_doss))) {
      .trend_panel_empty(glue("First / last day with snow > {cover_lab}"))
    } else {
      ribbon_df <- cover |>
        filter(!is.na(first_doss), !is.na(last_doss))
      fit_rib <- ribbon_df |> filter(!incomplete)
      cur_rib <- ribbon_df |> filter(is_current)
      hist_rib <- ribbon_df |> filter(!is_current)

      long <- cover |>
        tidyr::pivot_longer(
          c(first_doss, last_doss),
          names_to = "which", values_to = "doss"
        ) |>
        filter(!is.na(doss)) |>
        mutate(
          which = dplyr::recode(which, first_doss = "First", last_doss = "Last"),
          which = factor(which, levels = c("First", "Last"))
        )
      fit_long <- long |> filter(!incomplete)
      cur_long <- long |> filter(is_current)
      hist_long <- long |> filter(!is_current)

      doss_ax <- .doss_month_breaks_labels()

      p <- ggplot(ribbon_df, aes(x = snow_year)) +
        geom_ribbon(
          data = fit_rib,
          aes(ymin = first_doss, ymax = last_doss),
          fill = "#90caf9", alpha = 0.35
        ) +
        {if (nrow(cur_rib) > 0)
            geom_ribbon(
              data = cur_rib,
              aes(ymin = first_doss, ymax = last_doss),
              fill = "#90caf9", alpha = 0.15
            )} +
        geom_line(
          data = fit_long,
          aes(y = doss, color = which),
          linewidth = 0.7, na.rm = TRUE
        ) +
        geom_point(
          data = hist_long,
          aes(y = doss, color = which),
          size = 2, na.rm = TRUE
        ) +
        scale_color_manual(
          values = c(First = "#1565c0", Last = "#e65100"),
          name = NULL
        ) +
        scale_y_continuous(
          breaks = doss_ax$breaks,
          labels = doss_ax$labels
        )

      for (w in c("First", "Last")) {
        sub <- fit_long |> filter(which == w)
        line_col <- if (w == "First") "#1565c0" else "#e65100"
        sm_fill  <- if (w == "First") "#bbdefb" else "#ffe0b2"
        p <- .add_bayes_trend_bands(
          p, sub, "snow_year", "doss",
          seed = if (w == "First") 207L else 208L,
          sm_color = line_col, sm_fill = sm_fill
        )
      }

      if (nrow(cur_long) > 0) {
        p <- p +
          geom_point(
            data = cur_long, aes(y = doss, color = which),
            size = 2.8, shape = 21, fill = "white", stroke = 1.1
          )
      }

      p +
        labs(
          x = season_lab,
          y = "Day of snow season",
          title = glue("Season with snow > {cover_lab} (first\u2013last)")
        ) +
        theme_trailpulse() +
        theme(
          axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
          legend.position = "bottom"
        )
    }
  }

  # Put x-axis label only on the bottom panel
  panels <- list(p_total, p_days, p_ski, p_peak, p_djfm, p_white, p_cover)
  n <- length(panels)
  for (i in seq_len(n - 1L)) {
    panels[[i]] <- panels[[i]] + labs(x = NULL)
  }
  panels[[n]] <- panels[[n]] + labs(x = season_lab)

  patchwork::wrap_plots(panels, ncol = 1) +
    plot_annotation(
      caption = glue(
        "{ci_note}\n",
        "Winter season {SNOW_SEASON_LABEL}. ",
        "Days with snow = mean depth > 0 cm (not ski days). ",
        "Ski day = mean depth \u2265 {thr_lab}. ",
        "DJFM = Dec\u2013Mar mean depth. White Holidays = Dec 25\u2013Jan 2 mean depth. ",
        "Cover season = first/last day with depth > {cover_lab} (ribbon = span). ",
        "Open point = incomplete current season."
      ),
      theme = theme(
        plot.caption = element_text(size = 7, color = "grey50", hjust = 0)
      )
    )
}

# ────────────────────────────────────────────────────────────────────────────
# 7b3. Trail Historical Trends — Good/Great days, JJA soil moisture, streak DOY
# Calendar-year season. Bayesian smooth only; Good/Great + first/last use ribbons.
# ────────────────────────────────────────────────────────────────────────────
plot_historical_trail_trends <- function(weather_df) {
  today_yr <- year(Sys.Date())
  # Calendar-year series incomplete until year end; JJA complete after August.
  year_incomplete <- TRUE
  jja_incomplete  <- month(Sys.Date()) < 9L

  gg <- compute_annual_good_great_days(weather_df) |>
    mutate(
      is_current = cal_year == today_yr,
      incomplete = is_current & year_incomplete
    )
  sm <- compute_jja_soil_moisture(weather_df) |>
    mutate(
      is_current = cal_year == today_yr,
      incomplete = is_current & jja_incomplete
    )
  streak <- compute_score_streak_bounds(weather_df) |>
    mutate(
      is_current = cal_year == today_yr,
      incomplete = is_current & year_incomplete
    )

  if (nrow(gg) == 0 && nrow(sm) == 0 && nrow(streak) == 0) {
    return(invisible(NULL))
  }

  x_lab <- "Calendar year"
  ci_note <- paste(
    "Band + line: Bayesian smooth (brms, y ~ s(year)) posterior mean with 95% CrI.",
    "Good = score [6, 8); Great = score \u2265 8 (CONDITION_BREAKS).",
    "Streak: score > 6 for \u2265 7 consecutive days; first = start of first run, last = end of last run.",
    "Ribbons encode the range between Good\u2013Great day counts and first\u2013last streak DOY."
  )

  # Panel 1: Good / Great with ribbon spanning the two counts
  p_gg <- {
    if (nrow(gg) == 0) {
      .trend_panel_empty("Days at Good / Great")
    } else {
      ribbon_df <- gg |>
        mutate(
          lo = pmin(good_days, great_days),
          hi = pmax(good_days, great_days)
        )
      fit_rib <- ribbon_df |> filter(!incomplete)
      cur_rib <- ribbon_df |> filter(is_current)

      gg_long <- gg |>
        tidyr::pivot_longer(
          c(good_days, great_days),
          names_to = "band", values_to = "n_days"
        ) |>
        mutate(
          band = dplyr::recode(band, good_days = "Good", great_days = "Great"),
          band = factor(band, levels = c("Good", "Great"))
        )
      fit_long <- gg_long |> filter(!incomplete)
      cur_long <- gg_long |> filter(is_current)
      hist_long <- gg_long |> filter(!is_current)

      p <- ggplot(ribbon_df, aes(x = cal_year)) +
        geom_ribbon(
          data = fit_rib,
          aes(ymin = lo, ymax = hi),
          fill = "#d9f99d", alpha = 0.40
        ) +
        {if (nrow(cur_rib) > 0)
            geom_ribbon(
              data = cur_rib,
              aes(ymin = lo, ymax = hi),
              fill = "#d9f99d", alpha = 0.18
            )} +
        geom_line(
          data = fit_long,
          aes(y = n_days, color = band),
          linewidth = 0.7, na.rm = TRUE
        ) +
        geom_point(
          data = hist_long,
          aes(y = n_days, color = band),
          size = 2, na.rm = TRUE
        ) +
        scale_color_manual(
          values = c(
            Good = unname(CONDITION_COLORS_5["Good"]),
            Great = unname(CONDITION_COLORS_5["Great"])
          ),
          name = NULL
        )

      for (b in c("Good", "Great")) {
        sub <- fit_long |> filter(band == b)
        line_col <- unname(CONDITION_COLORS_5[b])
        sm_fill  <- if (b == "Good") "#ecfccb" else "#bbf7d0"
        p <- .add_bayes_trend_bands(
          p, sub, "cal_year", "n_days",
          seed = if (b == "Good") 301L else 302L,
          sm_color = line_col, sm_fill = sm_fill
        )
      }

      if (nrow(cur_long) > 0) {
        p <- p +
          geom_point(
            data = cur_long, aes(y = n_days, color = band),
            size = 2.8, shape = 21, fill = "white", stroke = 1.1
          )
      }

      p +
        labs(
          x = x_lab, y = "Days",
          title = "Days at Good / Great trail scores"
        ) +
        theme_trailpulse() +
        theme(
          axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
          legend.position = "bottom"
        )
    }
  }

  p_sm <- .trend_panel_bayes(
    sm, "cal_year", "mean_jja_sm",
    y_lab = expression("Mean JJA soil wetness (m"^3 * "/m"^3 * ")"),
    title = "Mean summer (JJA) soil moisture",
    x_lab = x_lab,
    seed = 303L
  )

  # Panel 3: first→last streak DOY ribbon
  p_streak <- {
    if (nrow(streak) == 0 || all(is.na(streak$first_doy) & is.na(streak$last_doy))) {
      .trend_panel_empty("First / last score > 6 for 7+ days")
    } else {
      ribbon_df <- streak |>
        filter(!is.na(first_doy), !is.na(last_doy))
      fit_rib <- ribbon_df |> filter(!incomplete)
      cur_rib <- ribbon_df |> filter(is_current)

      long <- streak |>
        tidyr::pivot_longer(
          c(first_doy, last_doy),
          names_to = "which", values_to = "doy"
        ) |>
        filter(!is.na(doy)) |>
        mutate(
          which = dplyr::recode(which, first_doy = "First", last_doy = "Last"),
          which = factor(which, levels = c("First", "Last"))
        )
      fit_long <- long |> filter(!incomplete)
      cur_long <- long |> filter(is_current)
      hist_long <- long |> filter(!is_current)

      p <- ggplot(ribbon_df, aes(x = cal_year)) +
        geom_ribbon(
          data = fit_rib,
          aes(ymin = first_doy, ymax = last_doy),
          fill = "#bfdbfe", alpha = 0.40
        ) +
        {if (nrow(cur_rib) > 0)
            geom_ribbon(
              data = cur_rib,
              aes(ymin = first_doy, ymax = last_doy),
              fill = "#bfdbfe", alpha = 0.18
            )} +
        geom_line(
          data = fit_long,
          aes(y = doy, color = which),
          linewidth = 0.7, na.rm = TRUE
        ) +
        geom_point(
          data = hist_long,
          aes(y = doy, color = which),
          size = 2, na.rm = TRUE
        ) +
        scale_color_manual(
          values = c(First = "#2563eb", Last = "#b45309"),
          name = NULL
        ) +
        scale_y_continuous(
          breaks = c(1, 32, 60, 91, 121, 152, 182, 213, 244, 274, 305, 335),
          labels = month.abb
        )

      for (w in c("First", "Last")) {
        sub <- fit_long |> filter(which == w)
        line_col <- if (w == "First") "#2563eb" else "#b45309"
        sm_fill  <- if (w == "First") "#dbeafe" else "#fde68a"
        p <- .add_bayes_trend_bands(
          p, sub, "cal_year", "doy",
          seed = if (w == "First") 304L else 305L,
          sm_color = line_col, sm_fill = sm_fill
        )
      }

      if (nrow(cur_long) > 0) {
        p <- p +
          geom_point(
            data = cur_long, aes(y = doy, color = which),
            size = 2.8, shape = 21, fill = "white", stroke = 1.1
          )
      }

      p +
        labs(
          x = x_lab, y = "Day of year",
          title = "First / last date with score > 6 for 7+ days"
        ) +
        theme_trailpulse() +
        theme(
          axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
          legend.position = "bottom"
        )
    }
  }

  (p_gg / p_sm / p_streak) +
    plot_annotation(
      caption = glue(
        "{ci_note}\n",
        "Aggregates use calendar year. Open points = incomplete current year."
      ),
      theme = theme(
        plot.caption = element_text(size = 7, color = "grey50", hjust = 0)
      )
    )
}

# ────────────────────────────────────────────────────────────────────────────
# 7c. Mean 7-day snow depth — all seasons spaghetti + quantile ribbons
# ────────────────────────────────────────────────────────────────────────────
plot_mean_7day_snow_depth <- function(weather_df) {
  today_sy <- current_snow_year()
  origin   <- make_date(2000L, SNOW_START_MONTH, SNOW_START_DAY)

  depth7 <- compute_mean_7day_snow_depth(weather_df) |>
    mutate(plot_date = origin + doss - 1L)

  hist_quants <- depth7 |>
    filter(snow_year < today_sy) |>
    group_by(doss, plot_date) |>
    summarise(
      p05 = quantile(mean_7d_depth_cm, 0.05, na.rm = TRUE),
      p25 = quantile(mean_7d_depth_cm, 0.25, na.rm = TRUE),
      p50 = quantile(mean_7d_depth_cm, 0.50, na.rm = TRUE),
      p75 = quantile(mean_7d_depth_cm, 0.75, na.rm = TRUE),
      p95 = quantile(mean_7d_depth_cm, 0.95, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(doss) |>
    mutate(across(c(p05, p25, p50, p75, p95), .rollm))

  hist_lines <- depth7 |> filter(snow_year < today_sy)
  cur_line   <- depth7 |> filter(snow_year == today_sy)

  if (nrow(hist_quants) == 0) {
    return(
      ggplot(depth7, aes(x = plot_date, y = mean_7d_depth_cm, group = snow_year)) +
        geom_line(color = "#c8c8c8", linewidth = 0.3, alpha = 0.5) +
        {if (nrow(cur_line) > 0)
            geom_line(data = cur_line, aes(group = NULL),
                      color = "#d44000", linewidth = 1.2)} +
        scale_x_date(date_labels = "%b", date_breaks = "1 month") +
        .scale_y_cm_inches("Mean 7-day snow depth (cm)", limits = c(0, NA)) +
        labs(x = NULL,
             caption = glue("Winter season {SNOW_SEASON_LABEL}. Data for {PARK_NAME} \u2014 TrailPulse")) +
        theme_trailpulse()
    )
  }

  ggplot(hist_quants, aes(x = plot_date)) +
    geom_ribbon(aes(ymin = p05, ymax = p95), fill = "#ddd0ce", alpha = 0.50) +
    geom_ribbon(aes(ymin = p25, ymax = p75), fill = "#c09898", alpha = 0.60) +
    geom_line(data = hist_lines,
              aes(y = mean_7d_depth_cm, group = snow_year),
              color = "#c8c8c8", linewidth = 0.3, alpha = 0.5) +
    geom_line(aes(y = p50), color = "#555555", linewidth = 0.9) +
    geom_line(data = cur_line, aes(y = mean_7d_depth_cm),
              color = "#d44000", linewidth = 1.2) +
    scale_x_date(date_labels = "%b", date_breaks = "1 month") +
    .scale_y_cm_inches("Mean 7-day snow depth (cm)", limits = c(0, NA)) +
    labs(
      x = NULL,
      caption = glue(
        "Bold Line: {today_sy}\u2013{today_sy + 1} ({SNOW_SEASON_LABEL}) \u2022 ",
        "Line: Long-term Median \u2022 Bands: Long-term 5\u201395th & 25\u201375th Percentile.\n",
        "Rolling 7-day mean of daily snow depth. ",
        "The depth callout compares today's snow depth with the same calendar date in prior years since {year(WEATHER_START)}. ",
        "Data for {PARK_NAME} from OpenMeteo collated by TrailPulse"
      )
    ) +
    theme_trailpulse() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8),
          plot.caption = element_text(size = 7, color = "grey50", hjust = 0))
}

# ────────────────────────────────────────────────────────────────────────────
# 7c2. Mean 7-day snowfall — all seasons spaghetti + quantile ribbons
# ────────────────────────────────────────────────────────────────────────────
plot_mean_7day_snowfall <- function(weather_df) {
  today_sy <- current_snow_year()
  origin   <- make_date(2000L, SNOW_START_MONTH, SNOW_START_DAY)

  snow7 <- compute_mean_7day_snowfall(weather_df) |>
    mutate(plot_date = origin + doss - 1L)

  hist_quants <- snow7 |>
    filter(snow_year < today_sy) |>
    group_by(doss, plot_date) |>
    summarise(
      p05 = quantile(mean_7d_snowfall_cm, 0.05, na.rm = TRUE),
      p25 = quantile(mean_7d_snowfall_cm, 0.25, na.rm = TRUE),
      p50 = quantile(mean_7d_snowfall_cm, 0.50, na.rm = TRUE),
      p75 = quantile(mean_7d_snowfall_cm, 0.75, na.rm = TRUE),
      p95 = quantile(mean_7d_snowfall_cm, 0.95, na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(doss) |>
    mutate(across(c(p05, p25, p50, p75, p95), .rollm))

  hist_lines <- snow7 |> filter(snow_year < today_sy)
  cur_line   <- snow7 |> filter(snow_year == today_sy)

  if (nrow(hist_quants) == 0) {
    return(
      ggplot(snow7, aes(x = plot_date, y = mean_7d_snowfall_cm, group = snow_year)) +
        geom_line(color = "#c8c8c8", linewidth = 0.3, alpha = 0.5) +
        {if (nrow(cur_line) > 0)
            geom_line(data = cur_line, aes(group = NULL),
                      color = "#d44000", linewidth = 1.2)} +
        scale_x_date(date_labels = "%b", date_breaks = "1 month") +
        .scale_y_cm_inches("Mean 7-day snowfall (cm)", limits = c(0, NA)) +
        labs(x = NULL,
             caption = glue("Winter season {SNOW_SEASON_LABEL}. Data for {PARK_NAME} \u2014 TrailPulse")) +
        theme_trailpulse()
    )
  }

  ggplot(hist_quants, aes(x = plot_date)) +
    geom_ribbon(aes(ymin = p05, ymax = p95), fill = "#ddd0ce", alpha = 0.50) +
    geom_ribbon(aes(ymin = p25, ymax = p75), fill = "#c09898", alpha = 0.60) +
    geom_line(data = hist_lines,
              aes(y = mean_7d_snowfall_cm, group = snow_year),
              color = "#c8c8c8", linewidth = 0.3, alpha = 0.5) +
    geom_line(aes(y = p50), color = "#555555", linewidth = 0.9) +
    geom_line(data = cur_line, aes(y = mean_7d_snowfall_cm),
              color = "#d44000", linewidth = 1.2) +
    scale_x_date(date_labels = "%b", date_breaks = "1 month") +
    .scale_y_cm_inches("Mean 7-day snowfall (cm)", limits = c(0, NA)) +
    labs(
      x = NULL,
      caption = glue(
        "Bold Line: {today_sy}\u2013{today_sy + 1} ({SNOW_SEASON_LABEL}) \u2022 ",
        "Line: Long-term Median \u2022 Bands: Long-term 5\u201395th & 25\u201375th Percentile.\n",
        "Rolling 7-day mean of daily snowfall (not cumulative). ",
        "The snowfall callout compares the last 7 days with the same window ending on this date in prior years since {year(WEATHER_START)}. ",
        "Data for {PARK_NAME} from OpenMeteo collated by TrailPulse"
      )
    ) +
    theme_trailpulse() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8),
          plot.caption = element_text(size = 7, color = "grey50", hjust = 0))
}

# ────────────────────────────────────────────────────────────────────────────
# 7c3. Cumulative ski days — all seasons spaghetti + quantile ribbons
# ────────────────────────────────────────────────────────────────────────────
plot_cumulative_ski_days <- function(weather_df,
                                     threshold_cm = NORDIC_SKI_THRESHOLD_CM) {
  today_sy <- current_snow_year()
  origin   <- make_date(2000L, SNOW_START_MONTH, SNOW_START_DAY)
  thr_lab  <- .threshold_cm_in_label(threshold_cm)

  cum_ski <- compute_cumulative_ski_days(weather_df, threshold_cm = threshold_cm) |>
    mutate(plot_date = origin + doss - 1L)

  hist_quants <- cum_ski |>
    filter(snow_year < today_sy) |>
    group_by(doss, plot_date) |>
    summarise(
      p05 = quantile(cum_ski_days, 0.05, na.rm = TRUE),
      p25 = quantile(cum_ski_days, 0.25, na.rm = TRUE),
      p50 = quantile(cum_ski_days, 0.50, na.rm = TRUE),
      p75 = quantile(cum_ski_days, 0.75, na.rm = TRUE),
      p95 = quantile(cum_ski_days, 0.95, na.rm = TRUE),
      .groups = "drop"
    )

  hist_lines <- cum_ski |> filter(snow_year < today_sy)
  cur_line   <- cum_ski |> filter(snow_year == today_sy)

  if (nrow(hist_quants) == 0) {
    return(
      ggplot(cum_ski, aes(x = plot_date, y = cum_ski_days, group = snow_year)) +
        geom_line(color = "#c8c8c8", linewidth = 0.3, alpha = 0.5) +
        {if (nrow(cur_line) > 0)
            geom_line(data = cur_line, aes(group = NULL),
                      color = "#d44000", linewidth = 1.2)} +
        scale_x_date(date_labels = "%b", date_breaks = "1 month") +
        scale_y_continuous(limits = c(0, NA)) +
        labs(
          x = NULL,
          y = glue("Cumulative ski days (\u2265{thr_lab})"),
          caption = glue("Winter season {SNOW_SEASON_LABEL}. Data for {PARK_NAME} \u2014 TrailPulse")
        ) +
        theme_trailpulse()
    )
  }

  ggplot(hist_quants, aes(x = plot_date)) +
    geom_ribbon(aes(ymin = p05, ymax = p95), fill = "#ddd0ce", alpha = 0.50) +
    geom_ribbon(aes(ymin = p25, ymax = p75), fill = "#c09898", alpha = 0.60) +
    geom_line(data = hist_lines,
              aes(y = cum_ski_days, group = snow_year),
              color = "#c8c8c8", linewidth = 0.3, alpha = 0.5) +
    geom_line(aes(y = p50), color = "#555555", linewidth = 0.9) +
    geom_line(data = cur_line, aes(y = cum_ski_days),
              color = "#d44000", linewidth = 1.2) +
    scale_x_date(date_labels = "%b", date_breaks = "1 month") +
    scale_y_continuous(limits = c(0, NA)) +
    labs(
      x = NULL,
      y = glue("Cumulative ski days (\u2265{thr_lab})"),
      caption = glue(
        "Bold Line: {today_sy}\u2013{today_sy + 1} ({SNOW_SEASON_LABEL}) \u2022 ",
        "Line: Long-term Median \u2022 Bands: Long-term 5\u201395th & 25\u201375th Percentile.\n",
        "Days with mean snow depth \u2265 {thr_lab}. ",
        "Season-to-date ski days are compared with the same day of season in prior winters since {year(WEATHER_START)}. ",
        "Data for {PARK_NAME} from OpenMeteo collated by TrailPulse"
      )
    ) +
    theme_trailpulse() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8),
          plot.caption = element_text(size = 7, color = "grey50", hjust = 0))
}

# ────────────────────────────────────────────────────────────────────────────
# 7d. Year-by-year snow facets (hunters_creek pattern)
#     Grey depth area + red daily snowfall + blue dots at y=-10 for ski days.
#     Synthetic sdate on a fixed season window; TrailPulse Sep–May prefs +
#     Open-Meteo depth/snowfall (not GHCND). Threshold = park nordic setting.
# ────────────────────────────────────────────────────────────────────────────
plot_snow_season_facets <- function(weather_df,
                                    threshold_cm = NORDIC_SKI_THRESHOLD_CM,
                                    ncol = 3L) {
  # Anchor calendar like hunters_creek (2020–21); only month/day matter
  season_start <- make_date(2020L, SNOW_START_MONTH, SNOW_START_DAY)
  season_stop  <- make_date(2021L, SNOW_END_MONTH, SNOW_END_DAY)
  thr_lab      <- .threshold_cm_in_label(threshold_cm)

  daily <- weather_df |>
    filter(is.na(source) | source != "forecast") |>
    filter(is_snow_season(date)) |>
    filter(snow_year >= year(WEATHER_START)) |>
    mutate(
      snowfall   = coalesce(snowfall, 0),
      snow_depth = coalesce(snow_depth, 0),
      winter     = snow_year,
      # hunters_creek: sdate = ymd(paste(ifelse(month<6,2021,2020), month, day))
      # Sep–May: months after calendar year-cross (Jun–Dec) → 2020; Jan–May → 2021
      sdate = {
        y_syn <- if_else(month(date) <= SNOW_END_MONTH, 2021L, 2020L)
        # Avoid Feb-29 → non-leap overflow by building from month start + offset
        make_date(y_syn, month(date), 1L) + (day(date) - 1L)
      },
      above_thresh = snow_depth >= threshold_cm
    )

  if (nrow(daily) == 0) return(invisible(NULL))

  # Per-winter cumulative ski days (park threshold), label like "N snow days"
  snow_days <- daily |>
    group_by(winter) |>
    summarise(n_ski = sum(above_thresh, na.rm = TRUE), .groups = "drop") |>
    mutate(
      sdate = as.Date("2020-12-01"),
      label = paste(n_ski, "ski days")
    )

  # Reference annotates near y=100; raise if a winter tops that
  y_label <- max(100, ceiling(max(daily$snow_depth, na.rm = TRUE)))

  ggplot(daily, aes(x = sdate)) +
    facet_wrap(~winter, ncol = ncol) +
    xlim(season_start, season_stop) +
    geom_area(aes(y = snow_depth), fill = grey(0.6), color = NA) +
    geom_line(aes(y = snowfall), color = "red", linewidth = 0.3, na.rm = TRUE) +
    # Blue marks along the baseline for days meeting the ski-depth threshold
    geom_point(
      aes(y = -10, color = above_thresh),
      size = 0.1,
      show.legend = FALSE
    ) +
    scale_color_manual(values = c("FALSE" = "transparent", "TRUE" = "darkblue")) +
    geom_text(
      data = snow_days,
      aes(x = sdate, y = y_label, label = label),
      size = 2
    ) +
    .scale_y_cm_inches(
      "Snowfall (red) & Snow Depth (grey) (cm)",
      name_in = "Snowfall / Depth (inches)"
    ) +
    # Free aspect so panels grow with Quarto fig-height (coord_fixed left a tall empty frame).
    labs(
      x = "Date",
      title = glue(
        "Snowfall and Snow Depth ({year(WEATHER_START)}\u2013present, {PARK_NAME})"
      ),
      subtitle = glue(
        "Red = daily snowfall, grey = snow depth. ",
        "Blue dots = days with depth \u2265 {thr_lab} (cumulative ski days). ",
        "Winter season {SNOW_SEASON_LABEL}."
      )
    ) +
    theme_trailpulse(base_size = 10) +
    theme(
      axis.text.x  = element_text(size = 7),
      strip.text   = element_text(face = "bold", size = 8),
      panel.spacing = unit(0.35, "lines"),
      plot.subtitle = element_text(size = 8),
      plot.caption  = element_text(size = 7, color = "grey50", hjust = 0)
    )
}

# ────────────────────────────────────────────────────────────────────────────
# 8. Mini mudface strip: 7 small faces for forecast days (htmltools)
# ────────────────────────────────────────────────────────────────────────────
mud_forecast_strip <- function(weather_mud_df) {
  forecast_rows <- weather_mud_df |>
    filter(date >= Sys.Date()) |>
    arrange(date) |>
    slice_head(n = 7)

  if (nrow(forecast_rows) == 0) return(htmltools::HTML(""))

  day_divs <- purrr::pmap(forecast_rows, function(date, condition_score, condition_label, temp_max, ...) {
    face_svg <- make_mudface(condition_score, size = "70px", label = FALSE, temp_c = temp_max)
    htmltools::tags$div(
      class = "tp-forecast-day",
      htmltools::tags$span(class = "day-label", format(date, "%a")),
      face_svg,
      htmltools::tags$span(
        class = "mud-label",
        if (is.na(condition_label)) "?" else condition_label
      )
    )
  })

  htmltools::div(
    class = "tp-hscroll",
    htmltools::div(class = "tp-forecast-strip tp-forecast-strip--scroll", !!!day_divs)
  )
}

# ────────────────────────────────────────────────────────────────────────────
# 9. NWS forecast card strip (htmltools)
# ────────────────────────────────────────────────────────────────────────────
nws_forecast_strip <- function(nws_df) {
  if (nrow(nws_df) == 0) return(htmltools::HTML(""))

  day_rows <- nws_df |> filter(is_daytime) |> slice_head(n = 7)

  cards <- purrr::pmap(day_rows, function(period_name, temp_f, temp_c, precip_pct,
                                          wind_speed, short_forecast, icon_url, ...) {
    htmltools::tags$div(
      class = "nws-forecast-card",
      htmltools::tags$div(class = "nws-period-name", period_name),
      if (!is.na(icon_url))
        htmltools::tags$img(src = icon_url, width = "48px", height = "48px",
                            alt = short_forecast,
                            onerror = "this.style.display='none'"),
      htmltools::tags$div(
        class = "nws-temp",
        glue("{temp_f}\u00b0F"), htmltools::tags$br(),
        glue("{round(temp_c)}\u00b0C")
      ),
      if (!is.na(precip_pct) && precip_pct > 0)
        htmltools::tags$div(class = "nws-precip", glue("\U0001f4a7 {round(precip_pct)}%")),
      htmltools::tags$div(class = "nws-wind", wind_speed),
      htmltools::tags$div(class = "nws-desc", short_forecast)
    )
  })

  htmltools::div(
    class = "tp-hscroll",
    do.call(
      htmltools::div,
      c(list(class = "tp-forecast-strip tp-forecast-strip--scroll"),
        Filter(Negate(is.null), cards))
    )
  )
}
