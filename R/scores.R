compute_scores <- function(df) {
  out <- df
  out$whtr <- out$waist_cm / out$height_cm
  out$whr  <- out$waist_cm / out$hip_cm
  out$absi <- out$waist_cm / (out$bmi^(2/3) * sqrt(out$height_cm/100))
  out$bri  <- 364.2 - 365.5 * sqrt(pmax(0, 1 - (out$waist_cm/(2*pi))^2 / (0.5*out$height_cm)^2))
  out$tyg  <- log((out$trig * 88.57) * (out$glucose * 18.018) / 2)
  out$tc_hdl_ratio <- out$totchol / out$hdl
  out$non_hdl <- out$totchol - out$hdl
  out$crp_log <- log(out$crp_mg_l)
  out$cvd_10yr <- plogis(
    -8 + 0.06*out$age + 0.015*(out$sbp-120) + 0.30*out$smoker +
      0.40*out$diabetes + 0.70*(out$totchol-5) - 0.50*(out$hdl-1.4) +
      0.30*(out$egfr < 60) + 0.20*(out$bmi-27)
  )
  out$dm_risk_10yr <- plogis(
    -7 + 0.07*out$age + 0.05*(out$bmi-25) + 0.40*(out$waist_cm > 90) +
      0.50*out$smoker + 0.60*(out$hba1c-5.5)
  )
  out$mets_score <- rowMeans(data.frame(
    (out$waist_cm - 90)/15, (out$trig - 1.7)/1, (1.0 - out$hdl)/0.3,
    (out$sbp - 130)/15, (out$glucose - 5.5)/1
  ), na.rm = TRUE)
  out$frailty_proxy <- pmin(1, pmax(0,
                                    (out$age - 65)/30 * 0.5 +
                                      (out$bmi < 20 | out$bmi > 35) * 0.15 +
                                      (out$activity_min_wk < 60) * 0.15 +
                                      (out$sleep_hours < 6 | out$sleep_hours > 9) * 0.10 +
                                      (out$crp_mg_l > 3) * 0.15
  ))
  out
}

mc_propagate <- function(person, n_mc = 500) {
  sds <- c(weight_kg = 0.5, height_cm = 0.5, waist_cm = 1.5, hip_cm = 1.5,
           sbp = 6, dbp = 4, totchol = 0.15, hdl = 0.08, ldl = 0.12,
           trig = 0.15, glucose = 0.25, hba1c = 0.15, egfr = 5, crp_mg_l = 0.3)
  draws <- matrix(NA_real_, n_mc, length(sds), dimnames = list(NULL, names(sds)))
  for (v in names(sds)) draws[, v] <- rnorm(n_mc, person[[v]], sds[[v]])
  
  bmi_mc  <- draws[,"weight_kg"] / (draws[,"height_cm"]/100)^2
  whtr_mc <- draws[,"waist_cm"] / draws[,"height_cm"]
  tyg_mc  <- log((draws[,"trig"]*88.57) * (draws[,"glucose"]*18.018) / 2)
  cvd_mc  <- plogis(-8 + 0.06*person$age + 0.015*(draws[,"sbp"]-120) +
                      0.30*person$smoker + 0.40*person$diabetes +
                      0.70*(draws[,"totchol"]-5) - 0.50*(draws[,"hdl"]-1.4) +
                      0.30*(draws[,"egfr"]<60) + 0.20*(bmi_mc-27))
  dm_mc   <- plogis(-7 + 0.07*person$age + 0.05*(bmi_mc-25) +
                      0.40*(draws[,"waist_cm"]>90) + 0.50*person$smoker +
                      0.60*(draws[,"hba1c"]-5.5))
  data.frame(bmi = bmi_mc, whtr = whtr_mc, tyg = tyg_mc,
             cvd_10yr = cvd_mc, dm_risk_10yr = dm_mc)
}