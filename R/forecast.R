forecast_person <- function(person, n_mc = 500, horizons = 1:20) {
  base_mc <- mc_propagate(person, n_mc)
  results <- lapply(horizons, function(h) {
    age_factor <- exp(0.02 * h)
    cvd_h <- 1 - (1 - base_mc$cvd_10yr)^(h / 10 * age_factor)
    dm_h  <- 1 - (1 - base_mc$dm_risk_10yr)^(h / 10 * age_factor)
    data.frame(
      horizon = h,
      cvd_med = median(cvd_h), cvd_lo = quantile(cvd_h, .05), cvd_hi = quantile(cvd_h, .95),
      dm_med  = median(dm_h),  dm_lo  = quantile(dm_h, .05),  dm_hi  = quantile(dm_h, .95)
    )
  })
  do.call(rbind, results)
}
plot_radar <- function(person, cohort, title = "Health profile (NZ cohort percentile)") {
  domains <- c("Adiposity (WHtR)","Glycemic (TyG)","Lipid (TC/HDL)",
               "Renal (low eGFR)","Inflammation (CRP)","CVD 10-yr risk",
               "Diabetes 10-yr risk","Frailty proxy")
  pct <- function(x, ref, higher_worse = TRUE) {
    p <- mean(ref <= x) * 100
    if (higher_worse) p else 100 - p
  }
  vals <- c(
    pct(person$whtr, cohort$whtr),
    pct(person$tyg, cohort$tyg),
    pct(person$tc_hdl_ratio, cohort$tc_hdl_ratio),
    pct(-person$egfr, -cohort$egfr),
    pct(person$crp_mg_l, cohort$crp_mg_l),
    pct(person$cvd_10yr, cohort$cvd_10yr),
    pct(person$dm_risk_10yr, cohort$dm_risk_10yr),
    pct(person$frailty_proxy, cohort$frailty_proxy)
  )
  radar_df <- as.data.frame(rbind(rep(100, length(vals)), rep(0, length(vals)), vals))
  colnames(radar_df) <- domains
  rownames(radar_df) <- c("max","min","person")
  fmsb::radarchart(radar_df, axistype = 1, pcol = "#1f77b4",
                   pfcol = grDevices::adjustcolor("#1f77b4", 0.25), plwd = 2,
                   cglcol = "grey70", cglty = 1, axislabcol = "grey40",
                   caxislabels = seq(0,100,25), vlcex = 0.75, title = title)
}

plot_forecast_heatmap <- function(fc,
                                  title = "Forecast risk trajectory (milestone years)") {
  df <- fc %>%
    filter(horizon %in% c(1, 5, 10, 15, 20)) %>%
    select(horizon, cvd_med, dm_med) %>%
    pivot_longer(-horizon, names_to = "disease", values_to = "prob") %>%
    mutate(
      disease = recode(disease,
                       cvd_med = "Cardiometabolic",
                       dm_med  = "Diabetes"
      ),
      disease = factor(disease, levels = c("Cardiometabolic", "Diabetes"))
    )
  
  ggplot(df, aes(x = factor(horizon), y = disease, fill = prob)) +
    geom_tile(color = "white", linewidth = 1.2) +
    geom_text(
      aes(label = percent(prob, accuracy = 1),
          color = prob < 0.18),
      size = 4.8, fontface = "bold", show.legend = FALSE
    ) +
    scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "black")) +
    scale_fill_viridis(option = "D", labels = percent, name = "Risk") +
    labs(x = "Years ahead", y = NULL, title = title) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid = element_blank(),
      plot.margin = margin(10, 20, 10, 60)   # room for "Cardiometabolic" on left
    )
}

plot_fan_chart <- function(fc, title = "Forecast with 90% uncertainty band") {
  df <- fc %>%
    select(horizon, cvd_med, cvd_lo, cvd_hi, dm_med, dm_lo, dm_hi) %>%
    pivot_longer(-horizon, names_to = c("disease", ".interval"),
                 names_pattern = "(cvd|dm)_(med|lo|hi)") %>%
    pivot_wider(names_from = .interval, values_from = value) %>%
    mutate(disease = recode(disease, cvd = "Cardiometabolic", dm = "Diabetes"))
  
  ggplot(df, aes(x = horizon)) +
    geom_ribbon(aes(ymin = lo, ymax = hi, fill = disease), alpha = 0.22) +
    geom_line(aes(y = med, color = disease, linetype = disease), linewidth = 1.1) +
    scale_fill_viridis_d(option = "C", end = 0.8) +
    scale_color_viridis_d(option = "C", end = 0.8) +
    scale_linetype_manual(values = c("Cardiometabolic" = "solid", "Diabetes" = "dashed")) +
    scale_x_continuous(breaks = c(1, 5, 10, 15, 20)) +
    scale_y_continuous(labels = percent, limits = c(0, 1)) +
    labs(x = "Years ahead", y = "Predicted risk", title = title,
         fill = NULL, color = NULL, linetype = NULL) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom")
}
plot_waffle <- function(prob, label = "10-year cardiometabolic risk") {
  if (prob < 0.01) {
    return(
      ggplot() +
        annotate("text", x = 0.5, y = 0.62,
                 label = sprintf("%.2f%%", prob * 100),
                 size = 14, fontface = "bold", color = "#c0392b") +
        annotate("text", x = 0.5, y = 0.38,
                 label = "Less than 1 in 100\n(too low to show on a 10\u00d710 grid)",
                 size = 4.5, color = "grey30", lineheight = 1.1) +
        labs(title = label) +
        xlim(0, 1) + ylim(0, 1) +
        theme_void(base_size = 11) +
        theme(plot.title = element_text(face = "bold", hjust = 0.5))
    )
  }
  n_filled <- round(prob * 100)
  grid <- expand.grid(x = 1:10, y = 10:1)
  grid$status <- ifelse(seq_len(100) <= n_filled, "risk", "clear")
  ggplot(grid, aes(x, y, fill = status)) +
    geom_tile(color = "white", linewidth = 0.6) +
    annotate("rect", xmin = 0.5, xmax = 10.5, ymin = 0.5, ymax = 10.5,
             fill = NA, color = "grey30", linewidth = 0.8) +
    scale_fill_manual(values = c(risk = "#c0392b", clear = "#c8c8c8")) +
    coord_fixed() +
    labs(title = label,
         subtitle = sprintf("%.1f%% \u2014 %d of 100 people like you",
                            prob * 100, n_filled),
         x = NULL, y = NULL) +
    theme_void(base_size = 11) +
    theme(plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(color = "grey30"),
          legend.position = "none",
          plot.margin = margin(10, 10, 10, 10))
}

plot_population_position <- function(person, cohort, var = "whtr",
                                     label = "Waist-to-height ratio") {
  ggplot(cohort, aes(x = .data[[var]])) +
    geom_histogram(bins = 40, fill = "grey80", color = "white") +
    geom_vline(xintercept = person[[var]], color = "#d62728", linewidth = 1.2) +
    annotate("text", x = person[[var]], y = Inf, vjust = 1.5, hjust = -0.1,
             label = "You", color = "#d62728", fontface = "bold") +
    labs(title = paste0(label, " vs NZ cohort"), x = label, y = "Count") +
    theme_minimal(base_size = 12)
}