# R/year_compare.R
# Same-window comparisons against prior years since WEATHER_START.
# Trail and snow "Compared to…" callouts reuse weather already fetched for the page.
# Depends on: setup.R, parks_config.R, condition.R, snow_model.R

# ── Small helpers ────────────────────────────────────────────────────────────

.yc_obs <- function(df) {
  if (is.null(df) || nrow(df) == 0L) return(df)
  df |>
    dplyr::filter(date <= Sys.Date()) |>
    dplyr::filter(is.na(source) | source != "forecast")
}

.yc_hist_years <- function(today = Sys.Date()) {
  start_y <- lubridate::year(WEATHER_START)
  end_y <- lubridate::year(today) - 1L
  if (end_y < start_y) return(integer())
  seq.int(start_y, end_y)
}

# Same month-day in `year`. Feb 29 falls back to Feb 28 in non-leap years.
.yc_same_md <- function(year, ref = Sys.Date()) {
  m <- lubridate::month(ref)
  d <- lubridate::day(ref)
  out <- tryCatch(
    lubridate::make_date(as.integer(year), m, d),
    error = function(e) as.Date(NA)
  )
  if (is.na(out) && m == 2L && d == 29L) {
    out <- lubridate::make_date(as.integer(year), 2L, 28L)
  }
  out
}

.yc_finite <- function(x) {
  x[is.finite(x)]
}

.yc_pct_below <- function(hist, current) {
  hist <- .yc_finite(hist)
  if (!length(hist) || !is.finite(current)) return(NA_real_)
  round(100 * mean(hist < current))
}

.yc_pct_above <- function(hist, current) {
  hist <- .yc_finite(hist)
  if (!length(hist) || !is.finite(current)) return(NA_real_)
  round(100 * mean(hist > current))
}

# At or beyond the historical 10th or 90th percentile.
.yc_extreme <- function(hist, current) {
  hist <- .yc_finite(hist)
  if (length(hist) < 5L || !is.finite(current)) return(FALSE)
  qs <- stats::quantile(hist, c(0.10, 0.90), names = FALSE, na.rm = TRUE, type = 7)
  isTRUE(current <= qs[[1]] || current >= qs[[2]])
}

.yc_phrase <- function(text, extreme) {
  if (isTRUE(extreme)) paste0("<strong>", text, "</strong>") else text
}

.yc_callout <- function(html) {
  if (is.null(html) || length(html) == 0L || !nzchar(html)) return(NULL)
  glue::glue(
    '<div class="tp-percentile" style="display:block;margin-bottom:0.65rem;">{html}</div>'
  )
}

.yc_num <- function(x, digits = 0L) {
  if (!is.finite(x)) return(NA_character_)
  if (abs(x - round(x)) < 1e-9) {
    format(round(x), scientific = FALSE, trim = TRUE)
  } else if (digits <= 0L) {
    format(round(x, 1), nsmall = 1, scientific = FALSE, trim = TRUE)
  } else {
    format(round(x, digits), nsmall = digits, scientific = FALSE, trim = TRUE)
  }
}

# Percent on the far side of the current value.
# "more/wetter/deeper than X%" uses the share of prior years strictly below.
# "less/fewer/drier/shallower than X%" uses the share strictly above.
.yc_side_pct <- function(hist, current, side = c("below", "above")) {
  side <- match.arg(side)
  if (identical(side, "below")) .yc_pct_below(hist, current) else .yc_pct_above(hist, current)
}

.yc_median <- function(hist) {
  hist <- .yc_finite(hist)
  if (!length(hist)) return(NA_real_)
  stats::median(hist)
}

# Aggregate one window. Returns NA when too few finite values are present.
.yc_window_value <- function(df, end_date, days, col, fun, min_n = NULL) {
  if (is.null(df) || is.na(end_date) || !col %in% names(df)) return(NA_real_)
  start_date <- end_date - as.integer(days) + 1L
  rows <- df |> dplyr::filter(date >= start_date, date <= end_date)
  if (!nrow(rows)) return(NA_real_)
  vals <- rows[[col]]
  vals <- vals[is.finite(vals)]
  need <- min_n %||% if (days >= 30L) 24L else max(5L, as.integer(days) - 2L)
  if (length(vals) < need) return(NA_real_)
  fun(vals)
}

.yc_hist_window_values <- function(df, days, col, fun, min_n = NULL,
                                   today = Sys.Date()) {
  years <- .yc_hist_years(today)
  if (!length(years)) return(numeric())
  vapply(years, function(yr) {
    end_date <- .yc_same_md(yr, today)
    .yc_window_value(df, end_date, days, col, fun, min_n = min_n)
  }, numeric(1))
}

# ── Trail callouts ───────────────────────────────────────────────────────────

callout_good_great_ytd <- function(weather_df,
                                  threshold = CONDITION_BREAKS[2]) {
  obs <- .yc_obs(weather_df)
  if (is.null(obs) || !nrow(obs) || !"condition_score" %in% names(obs)) return(NULL)

  today <- Sys.Date()
  doy_now <- lubridate::yday(today)
  this_year <- lubridate::year(today)

  day_counts <- obs |>
    dplyr::filter(!is.na(condition_score)) |>
    dplyr::mutate(
      cal_year = lubridate::year(date),
      doy = lubridate::yday(date),
      is_gg = condition_score >= threshold
    )

  cur <- day_counts |>
    dplyr::filter(cal_year == this_year, doy <= doy_now)
  if (nrow(cur) < max(1L, floor(0.8 * doy_now))) return(NULL)
  n_now <- sum(cur$is_gg, na.rm = TRUE)

  hist <- vapply(.yc_hist_years(today), function(yr) {
    rows <- day_counts |> dplyr::filter(cal_year == yr, doy <= doy_now)
    expect <- if (doy_now == 366L && !lubridate::leap_year(yr)) 365L else doy_now
    if (nrow(rows) < max(1L, floor(0.8 * expect))) return(NA_real_)
    sum(rows$is_gg, na.rm = TRUE)
  }, numeric(1))
  hist <- .yc_finite(hist)
  if (length(hist) < 8L) return(NULL)

  med <- .yc_median(hist)
  extreme <- .yc_extreme(hist, n_now)
  if (n_now > med) {
    pct <- .yc_pct_below(hist, n_now)
    phrase <- if (isTRUE(pct >= 100)) {
      .yc_phrase("more than every prior year", extreme)
    } else {
      .yc_phrase(paste0("more than ", pct, "% of years"), extreme)
    }
  } else if (n_now < med) {
    pct <- .yc_pct_above(hist, n_now)
    phrase <- if (isTRUE(pct >= 100)) {
      .yc_phrase("fewer Good+Great days than every prior year", extreme)
    } else {
      .yc_phrase(paste0("fewer Good+Great days than ", pct, "% of years"), extreme)
    }
  } else {
    phrase <- "matching the median"
  }

  .yc_callout(glue::glue(
    "{n_now} Good+Great days so far, {phrase} (median {.yc_num(med)})."
  ))
}

.yc_wet_phrase <- function(hist, current) {
  hist <- .yc_finite(hist)
  if (length(hist) < 8L || !is.finite(current)) return(NULL)
  med <- .yc_median(hist)
  extreme <- .yc_extreme(hist, current)
  if (is.finite(med) && current > med) {
    pct <- .yc_pct_below(hist, current)
    if (!is.finite(pct)) return(NULL)
    .yc_phrase(paste0("wetter than ", pct, "% of years"), extreme)
  } else if (is.finite(med) && current < med) {
    pct <- .yc_pct_above(hist, current)
    if (!is.finite(pct)) return(NULL)
    .yc_phrase(paste0("drier than ", pct, "% of years"), extreme)
  } else {
    "about the same as most years"
  }
}

callout_precip_30d <- function(weather_df) {
  obs <- .yc_obs(weather_df)
  if (is.null(obs) || !nrow(obs) || !"precip" %in% names(obs)) return(NULL)
  current <- .yc_window_value(obs, Sys.Date(), 30L, "precip", sum)
  hist <- .yc_hist_window_values(obs, 30L, "precip", sum)
  phrase <- .yc_wet_phrase(hist, current)
  if (is.null(phrase)) return(NULL)
  .yc_callout(paste0("The last 30 days are ", phrase, "."))
}

callout_soil_30d <- function(weather_df) {
  obs <- .yc_obs(weather_df)
  if (is.null(obs) || !nrow(obs) || !"soil_wetness" %in% names(obs)) return(NULL)
  current <- .yc_window_value(obs, Sys.Date(), 30L, "soil_wetness", mean)
  hist <- .yc_hist_window_values(obs, 30L, "soil_wetness", mean)
  phrase <- .yc_wet_phrase(hist, current)
  if (is.null(phrase)) return(NULL)
  .yc_callout(paste0("Mean soil wetness over the last 30 days is ", phrase, "."))
}

callout_mud_days_30d <- function(weather_df) {
  obs <- .yc_obs(weather_df)
  if (is.null(obs) || !nrow(obs)) return(NULL)

  mud_flag <- function(rows) {
    if ("condition_label" %in% names(rows)) {
      lab <- rows$condition_label
      !is.na(lab) & lab %in% c("Avoid", "Poor")
    } else if ("condition_score" %in% names(rows)) {
      sc <- rows$condition_score
      !is.na(sc) & sc < CONDITION_BREAKS[2]
    } else {
      rep(FALSE, nrow(rows))
    }
  }

  count_window <- function(end_date) {
    if (is.na(end_date)) return(NA_real_)
    start_date <- end_date - 29L
    rows <- obs |> dplyr::filter(date >= start_date, date <= end_date)
    labeled <- if ("condition_label" %in% names(rows)) {
      sum(!is.na(rows$condition_label))
    } else if ("condition_score" %in% names(rows)) {
      sum(!is.na(rows$condition_score))
    } else {
      0L
    }
    if (labeled < 24L) return(NA_real_)
    sum(mud_flag(rows))
  }

  current <- count_window(Sys.Date())
  hist <- vapply(.yc_hist_years(), function(yr) count_window(.yc_same_md(yr)), numeric(1))
  hist <- .yc_finite(hist)
  if (!is.finite(current) || length(hist) < 8L) return(NULL)

  med <- .yc_median(hist)
  extreme <- .yc_extreme(hist, current)
  if (current > med) {
    phrase <- .yc_phrase(paste0("more than the usual ", .yc_num(med)), extreme)
  } else if (current < med) {
    phrase <- .yc_phrase(paste0("fewer than the usual ", .yc_num(med)), extreme)
  } else {
    phrase <- paste0("the same as the usual ", .yc_num(med))
  }
  day_word <- if (current == 1) "day" else "days"
  .yc_callout(glue::glue(
    "{.yc_num(current)} Avoid/Poor {day_word} in the last 30 days, {phrase}."
  ))
}

callout_good_great_streak <- function(weather_df,
                                     threshold = CONDITION_BREAKS[2]) {
  obs <- .yc_obs(weather_df)
  if (is.null(obs) || !nrow(obs) || !"condition_score" %in% names(obs)) return(NULL)

  today <- Sys.Date()
  daily <- obs |>
    dplyr::filter(!is.na(condition_score)) |>
    dplyr::arrange(date) |>
    dplyr::distinct(date, .keep_all = TRUE)
  if (!today %in% daily$date) return(NULL)

  start_date <- min(daily$date)
  all_dates <- seq.Date(start_date, today, by = "day")
  score_by_date <- stats::setNames(daily$condition_score, as.character(daily$date))
  scores <- unname(score_by_date[as.character(all_dates)])
  is_gg <- !is.na(scores) & scores >= threshold

  streak <- 0L
  i <- length(is_gg)
  while (i >= 1L && isTRUE(is_gg[[i]])) {
    streak <- streak + 1L
    i <- i - 1L
  }

  runs <- rle(is_gg)
  ends <- cumsum(runs$lengths)
  long_end <- as.Date(NA)
  if (any(runs$values & runs$lengths > streak)) {
    idx <- which(runs$values & runs$lengths > streak)
    # Ignore the still-open current streak when it is the run under test.
    if (streak > 0L && length(idx) && ends[[idx[[length(idx)]]]] == length(is_gg) &&
        runs$lengths[[idx[[length(idx)]]]] == streak) {
      idx <- idx[-length(idx)]
    }
    # A completed run longer than the current streak.
    idx <- idx[runs$lengths[idx] > streak]
    if (length(idx)) long_end <- all_dates[[ends[[idx[[length(idx)]]]]]]
  }

  if (streak <= 0L) {
    last_gg <- all_dates[is_gg]
    if (!length(last_gg)) {
      return(.yc_callout("No Good/Great streak today."))
    }
    last_txt <- format(last_gg[[length(last_gg)]], "%B %-d, %Y")
    return(.yc_callout(glue::glue(
      "No Good/Great streak today. The last Good/Great day was {last_txt}."
    )))
  }

  base <- glue::glue("{streak}-day Good/Great streak")
  prior_max <- 0L
  if (any(runs$values)) {
    prior_idx <- which(runs$values)
    # Drop the open current streak so "longest" compares with finished runs too,
    # but an equal finished streak is not described as longer.
    if (streak > 0L && length(prior_idx) &&
        ends[[prior_idx[[length(prior_idx)]]]] == length(is_gg)) {
      prior_idx <- prior_idx[-length(prior_idx)]
    }
    if (length(prior_idx)) prior_max <- max(runs$lengths[prior_idx])
  }
  if (!is.na(long_end)) {
    ended <- format(long_end, "%B %-d, %Y")
    .yc_callout(glue::glue("{base}. A longer streak last ended on {ended}."))
  } else if (streak > prior_max) {
    since <- lubridate::year(WEATHER_START)
    .yc_callout(glue::glue("{base}, the longest since {since}."))
  } else {
    .yc_callout(glue::glue("{base}."))
  }
}

trail_year_compare_html <- function(weather_df) {
  lines <- list(
    callout_good_great_ytd(weather_df),
    callout_precip_30d(weather_df),
    callout_soil_30d(weather_df),
    callout_mud_days_30d(weather_df),
    callout_good_great_streak(weather_df)
  )
  lines <- Filter(Negate(is.null), lines)
  if (!length(lines)) return(invisible(NULL))
  cat(paste(unlist(lines), collapse = "\n"), "\n")
  invisible(lines)
}

# ── Snow callouts ────────────────────────────────────────────────────────────

# Season-to-date snowfall vs the same day of season in prior winters.
# snow_pct_rank is the share of winters with less snowfall. A dry season must
# report the share of winters that were snowier, not that low rank.
callout_season_snowfall <- function(weather_df, snow_summary = NULL) {
  obs <- .yc_obs(weather_df)
  if (is.null(obs) || !nrow(obs) || !"snowfall" %in% names(obs)) return(NULL)
  if (!"doss" %in% names(obs) || !"snow_year" %in% names(obs)) {
    obs <- annotate_snow_season(obs)
  }

  sy_now <- current_snow_year()
  cum <- compute_cumulative_snowfall(obs)
  if (!nrow(cum)) return(NULL)

  season_rows <- cum |> dplyr::filter(snow_year == sy_now)
  if (!nrow(season_rows)) return(NULL)
  doss_now <- max(season_rows$doss, na.rm = TRUE)
  cur_at <- season_rows |>
    dplyr::filter(doss <= doss_now) |>
    dplyr::slice_max(doss, n = 1, with_ties = FALSE)
  current <- if (nrow(cur_at)) cur_at$cum_snowfall_cm[[1]] else {
    if (!is.null(snow_summary$cum_snowfall_cm)) snow_summary$cum_snowfall_cm else NA_real_
  }
  if (!is.finite(current)) return(NULL)

  hist <- cum |>
    dplyr::filter(snow_year < sy_now, snow_year >= lubridate::year(WEATHER_START), doss <= doss_now) |>
    dplyr::group_by(snow_year) |>
    dplyr::slice_max(doss, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::pull(cum_snowfall_cm)
  hist <- .yc_finite(hist)
  if (length(hist) < 8L) return(NULL)

  med <- .yc_median(hist)
  since <- lubridate::year(WEATHER_START)
  if (is.finite(med) && current > med) {
    pct <- .yc_side_pct(hist, current, "below")
    phrase <- paste0("snowier than ", pct, "%")
  } else if (is.finite(med) && current < med) {
    pct <- .yc_side_pct(hist, current, "above")
    phrase <- paste0("less snowy than ", pct, "%")
  } else {
    return(.yc_callout(glue::glue(
      "Season-to-date snowfall is about the same as most winters since {since}."
    )))
  }
  if (!is.finite(pct)) return(NULL)
  .yc_callout(glue::glue(
    "Season-to-date snowfall is <strong>{phrase}</strong> of winters since {since}."
  ))
}

callout_ski_days_season <- function(weather_df,
                                   snow_summary = NULL,
                                   threshold_cm = NORDIC_SKI_THRESHOLD_CM) {
  obs <- .yc_obs(weather_df)
  if (is.null(obs) || !nrow(obs) || !"snow_depth" %in% names(obs)) return(NULL)
  if (!"doss" %in% names(obs) || !"snow_year" %in% names(obs)) {
    obs <- annotate_snow_season(obs)
  }

  today <- Sys.Date()
  sy_now <- current_snow_year(today)
  # Compare at the latest in-season day on or before today.
  season_rows <- obs |>
    dplyr::filter(is_snow_season(date), snow_year == sy_now, !is.na(snow_depth))
  if (!nrow(season_rows)) return(NULL)
  doss_now <- max(season_rows$doss, na.rm = TRUE)

  cum <- compute_cumulative_ski_days(obs, threshold_cm = threshold_cm)
  if (!nrow(cum)) return(NULL)

  cur_at <- cum |>
    dplyr::filter(snow_year == sy_now, doss <= doss_now) |>
    dplyr::slice_max(doss, n = 1, with_ties = FALSE)
  n_now <- if (nrow(cur_at)) cur_at$cum_ski_days[[1]] else {
    if (!is.null(snow_summary$skiable_days_so_far)) snow_summary$skiable_days_so_far else NA_real_
  }
  if (!is.finite(n_now)) return(NULL)

  hist_years <- cum |>
    dplyr::filter(snow_year < sy_now, snow_year >= lubridate::year(WEATHER_START)) |>
    dplyr::distinct(snow_year) |>
    dplyr::pull(snow_year)
  hist <- vapply(hist_years, function(sy) {
    rows <- cum |> dplyr::filter(snow_year == sy, doss <= doss_now)
    if (!nrow(rows)) return(NA_real_)
    rows$cum_ski_days[[which.max(rows$doss)]]
  }, numeric(1))
  hist <- .yc_finite(hist)
  if (length(hist) < 8L) return(NULL)

  med <- .yc_median(hist)
  extreme <- .yc_extreme(hist, n_now)
  if (n_now > med) {
    pct <- .yc_pct_below(hist, n_now)
    phrase <- if (isTRUE(pct >= 100)) {
      .yc_phrase("more than every prior season", extreme)
    } else {
      .yc_phrase(paste0("more than ", pct, "% of seasons"), extreme)
    }
  } else if (n_now < med) {
    pct <- .yc_pct_above(hist, n_now)
    phrase <- if (isTRUE(pct >= 100)) {
      .yc_phrase("fewer ski days than every prior season", extreme)
    } else {
      .yc_phrase(paste0("fewer ski days than ", pct, "% of seasons"), extreme)
    }
  } else {
    phrase <- "matching the median"
  }
  thr <- .yc_num(threshold_cm)
  .yc_callout(glue::glue(
    "{.yc_num(n_now)} ski days (\u2265{thr} cm) so far this season, {phrase} (median {.yc_num(med)})."
  ))
}

callout_snow_depth_today <- function(weather_df) {
  obs <- .yc_obs(weather_df)
  if (is.null(obs) || !nrow(obs) || !"snow_depth" %in% names(obs)) return(NULL)
  today <- Sys.Date()
  now_row <- obs |> dplyr::filter(date == today)
  if (!nrow(now_row) || !is.finite(now_row$snow_depth[[1]])) return(NULL)
  depth_now <- now_row$snow_depth[[1]]

  hist <- vapply(.yc_hist_years(today), function(yr) {
    d <- .yc_same_md(yr, today)
    row <- obs |> dplyr::filter(date == d)
    if (!nrow(row) || !is.finite(row$snow_depth[[1]])) return(NA_real_)
    row$snow_depth[[1]]
  }, numeric(1))
  hist <- .yc_finite(hist)
  if (length(hist) < 8L) return(NULL)

  med <- .yc_median(hist)
  extreme <- .yc_extreme(hist, depth_now)
  depth_txt <- if (depth_now < 0.5) {
    "No snow on the ground"
  } else {
    glue::glue("{.yc_num(depth_now, 1)} cm of snow")
  }
  if (depth_now > med) {
    pct <- .yc_pct_below(hist, depth_now)
    phrase <- .yc_phrase(paste0("deeper than ", pct, "% of years"), extreme)
  } else if (depth_now < med) {
    pct <- .yc_pct_above(hist, depth_now)
    phrase <- .yc_phrase(paste0("shallower than ", pct, "% of years"), extreme)
  } else {
    phrase <- "about the same depth as most years"
  }
  .yc_callout(glue::glue("{depth_txt} on this date, {phrase}."))
}

callout_snowfall_7d <- function(weather_df) {
  obs <- .yc_obs(weather_df)
  if (is.null(obs) || !nrow(obs) || !"snowfall" %in% names(obs)) return(NULL)
  current <- .yc_window_value(obs, Sys.Date(), 7L, "snowfall", sum, min_n = 5L)
  hist <- .yc_hist_window_values(obs, 7L, "snowfall", sum, min_n = 5L)
  hist_f <- .yc_finite(hist)
  if (!is.finite(current) || length(hist_f) < 8L) return(NULL)

  med <- .yc_median(hist_f)
  extreme <- .yc_extreme(hist_f, current)
  amt <- .yc_num(current, 1)
  if (current > med) {
    pct <- .yc_pct_below(hist_f, current)
    phrase <- .yc_phrase(paste0("more snowfall than ", pct, "% of years"), extreme)
  } else if (current < med) {
    pct <- .yc_pct_above(hist_f, current)
    phrase <- .yc_phrase(paste0("less snowfall than ", pct, "% of years"), extreme)
  } else {
    phrase <- "about the usual snowfall for this window"
  }
  .yc_callout(glue::glue(
    "The last 7 days had {amt} cm of snowfall, {phrase}."
  ))
}

snow_year_compare_html <- function(weather_df, snow_summary = NULL) {
  thr <- if (!is.null(snow_summary$skiable_threshold_cm)) {
    snow_summary$skiable_threshold_cm
  } else {
    NORDIC_SKI_THRESHOLD_CM
  }
  lines <- list(
    callout_ski_days_season(weather_df, snow_summary, threshold_cm = thr),
    callout_snow_depth_today(weather_df),
    callout_snowfall_7d(weather_df)
  )
  lines <- Filter(Negate(is.null), lines)
  if (!length(lines)) return(invisible(NULL))
  cat(paste(unlist(lines), collapse = "\n"), "\n")
  invisible(lines)
}
