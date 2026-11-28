# Standalone linear trend analysis and diagnostic helpers for climate_annual.rds

map_tr_var <- function(var_label) {
  switch(
    var_label,
    "Mean temperature (°C)" = list(
      noaa_col = "noaa_mean",
      nasa_col = "nasa_mean",
      y_label  = "Mean temperature (°C)"
    ),
    "Max temperature (°C)" = list(
      noaa_col = "noaa_max",
      nasa_col = "nasa_max",
      y_label  = "Max temperature (°C)"
    ),
    "Min temperature (°C)" = list(
      noaa_col = "noaa_min",
      nasa_col = "nasa_min",
      y_label  = "Min temperature (°C)"
    ),
    list(
      noaa_col = "noaa_mean",
      nasa_col = "nasa_mean",
      y_label  = "Mean temperature (°C)"
    )
  )
}

prepare_trends_data <- function(annual,
                                city_id,
                                source_choice,
                                var_label,
                                year_from = 1990,
                                year_to = 2026,
                                min_days = 330L) {
  yr_min <- min(as.integer(year_from), as.integer(year_to), na.rm = TRUE)
  yr_max <- max(as.integer(year_from), as.integer(year_to), na.rm = TRUE)
  
  var_meta <- map_tr_var(var_label)
  use_noaa <- identical(source_choice, "NOAA weather station")
  col_name <- if (use_noaa) var_meta$noaa_col else var_meta$nasa_col
  day_col  <- if (use_noaa) "noaa_days" else "nasa_days"
  
  if (!col_name %in% names(annual)) {
    stop("Column '", col_name, "' not found in climate_annual.")
  }
  
  df <- annual |>
    dplyr::mutate(
      GEOID      = as.character(GEOID),
      year       = as.integer(year),
      city_label = if ("CITY" %in% names(annual) && "STATE" %in% names(annual)) {
        paste0(CITY, ", ", STATE)
      } else if ("city" %in% names(annual) && "state" %in% names(annual)) {
        paste0(city, ", ", state)
      } else {
        as.character(GEOID)
      },
      value = as.numeric(.data[[col_name]])
    ) |>
    dplyr::filter(
      GEOID == as.character(city_id),
      year >= yr_min,
      year <= yr_max,
      !is.na(value)
    )
  
  if (day_col %in% names(df)) {
    df <- df |>
      dplyr::filter(!is.na(.data[[day_col]]), .data[[day_col]] >= min_days)
  }
  
  if (nrow(df) < 3) {
    stop("Need at least 3 complete years (>= ", min_days, " days) to fit a trend.")
  }
  
  df |>
    dplyr::arrange(year) |>
    dplyr::mutate(decade_offset = (year - yr_min) / 10)
}

fit_trends_model <- function(tr_df) {
  fit <- stats::lm(value ~ decade_offset, data = tr_df)
  coef_tbl <- summary(fit)$coefficients
  ci_mat   <- stats::confint(fit, level = 0.95)
  
  slope_dec <- unname(coef_tbl["decade_offset", "Estimate"])
  se_dec    <- unname(coef_tbl["decade_offset", "Std. Error"])
  p_val     <- unname(coef_tbl["decade_offset", "Pr(>|t|)"])
  ci_low    <- unname(ci_mat["decade_offset", 1])
  ci_high   <- unname(ci_mat["decade_offset", 2])
  r2        <- unname(summary(fit)$r.squared)
  
  aug_df <- tr_df |>
    dplyr::mutate(
      fitted    = stats::fitted(fit),
      residuals = stats::residuals(fit)
    )
  
  list(
    model      = fit,
    data       = aug_df,
    city_label = tr_df$city_label[1],
    year_from  = min(tr_df$year),
    year_to    = max(tr_df$year),
    n_years    = nrow(tr_df),
    slope_dec  = slope_dec,
    se_dec     = se_dec,
    ci_low     = ci_low,
    ci_high    = ci_high,
    p_value    = p_val,
    r_squared  = r2
  )
}

plot_trends_fit <- function(tr_res, var_label) {
  var_meta <- map_tr_var(var_label)
  df <- tr_res$data
  
  ggplot2::ggplot(df, ggplot2::aes(x = year, y = value)) +
    ggplot2::geom_point(color = "#1f5a8a", size = 2.2, alpha = 0.85) +
    ggplot2::geom_line(ggplot2::aes(y = fitted), color = "#d95f02", linewidth = 1) +
    ggplot2::labs(
      title    = paste0(tr_res$city_label, " (", tr_res$year_from, "–", tr_res$year_to, ")"),
      subtitle = sprintf("Slope: %+.2f / decade (95%% CI: [%+.2f, %+.2f], R² = %.2f)",
                         tr_res$slope_dec, tr_res$ci_low, tr_res$ci_high, tr_res$r_squared),
      x        = "Year",
      y        = var_meta$y_label
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
}

plot_trends_resid <- function(tr_res) {
  df <- tr_res$data
  
  ggplot2::ggplot(df, ggplot2::aes(x = fitted, y = residuals)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
    ggplot2::geom_point(color = "#1f5a8a", size = 2, alpha = 0.85) +
    ggplot2::labs(
      title = "Residuals vs. Fitted",
      x     = "Fitted value",
      y     = "Residual"
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
}

plot_trends_qq <- function(tr_res) {
  df <- tr_res$data
  
  ggplot2::ggplot(df, ggplot2::aes(sample = residuals)) +
    ggplot2::stat_qq(color = "#1f5a8a", size = 2, alpha = 0.85) +
    ggplot2::stat_qq_line(color = "#d95f02", linewidth = 0.9) +
    ggplot2::labs(
      title = "Normal Q-Q Plot of Residuals",
      x     = "Theoretical quantiles",
      y     = "Sample quantiles"
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
}

describe_trends_result <- function(tr_res, var_label) {
  mag_abs <- abs(tr_res$slope_dec)
  direction_phrase <- if (tr_res$slope_dec > 0.01) {
    paste0("increasing (warming) at about ", sprintf("%.2f", mag_abs), " per decade")
  } else if (tr_res$slope_dec < -0.01) {
    paste0("decreasing (cooling) at about ", sprintf("%.2f", mag_abs), " per decade")
  } else {
    "nearly flat (close to 0.00 per decade)"
  }
  
  sig_phrase <- if (tr_res$p_value < 0.05) {
    "This linear trend is statistically significant (p < 0.05)."
  } else {
    "This linear trend is not statistically significant (p >= 0.05), so year-to-year variation could easily explain it."
  }
  
  paste0(
    "For ", tr_res$city_label, " from ", tr_res$year_from, " to ", tr_res$year_to,
    " (n = ", tr_res$n_years, " years), ", tolower(var_label), " is ",
    direction_phrase, " (95% CI: ",
    sprintf("%+.2f", tr_res$ci_low), " to ", sprintf("%+.2f", tr_res$ci_high),
    " per decade; R² = ", sprintf("%.2f", tr_res$r_squared), "). ", sig_phrase
  )
}