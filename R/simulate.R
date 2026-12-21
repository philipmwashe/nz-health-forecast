# Simulate a synthetic New Zealand cohort (illustrative, not calibrated)
simulate_nz_cohort <- function(n = 2000) {
  ethnicity <- sample(c("European","Māori","Pasifika","Asian","MELAA","Other"),
                      n, replace = TRUE,
                      prob = c(0.62, 0.17, 0.08, 0.15, 0.01, 0.02))
  nzdep  <- sample(1:5, n, replace = TRUE, prob = c(0.22,0.20,0.20,0.19,0.19))
  region <- sample(c("Northern","Te Manawa Taki","Central","Te Ikaroa","Southern"),
                   n, replace = TRUE, prob = c(0.38,0.22,0.20,0.12,0.08))
  age <- pmin(round(rgamma(n, shape = 3.2, scale = 18)), 95) + 15
  sex <- sample(c("Female","Male"), n, replace = TRUE, prob = c(0.51,0.49))
  
  eth_shift <- c(European=0, Māori=0.10, Pasifika=0.18, Asian=-0.06,
                 MELAA=0.05, Other=0.02)[ethnicity]
  dep_shift <- (nzdep - 3) * 0.035
  
  bmi <- pmin(pmax(round(rnorm(n, 27 + eth_shift*8 + dep_shift*8, 4.5), 1), 16), 55)
  height_cm <- round(rnorm(n, ifelse(sex=="Male",177,164), 7), 1)
  weight_kg <- round(bmi * (height_cm/100)^2, 1)
  waist_cm  <- round(rnorm(n, 88 + eth_shift*25 + dep_shift*20 + (bmi-27)*1.5, 9), 1)
  hip_cm    <- round(rnorm(n, ifelse(sex=="Male",100,105) + (bmi-27)*1.2, 7), 1)
  
  smoker_prob <- plogis(-1.6 + 0.15*(nzdep-3) +
                          c(European=0,Māori=0.7,Pasifika=0.4,Asian=-0.2,
                            MELAA=0.2,Other=0.1)[ethnicity] - 0.02*(age-40)/10)
  smoker <- rbinom(n, 1, smoker_prob)
  activity_min_wk    <- pmax(0, round(rnorm(n, 150 - 25*(nzdep-3), 90)))
  fruit_veg_servings <- pmax(0, round(rnorm(n, 3.5 - 0.3*(nzdep-3), 1.5)))
  alcohol_units_wk   <- pmax(0, round(rgamma(n, 2, 4)))
  sleep_hours        <- round(pmin(pmax(rnorm(n, 7.1, 1.2), 3), 11), 1)
  
  sbp <- round(rnorm(n, 122 + 0.35*(age-50) + 0.8*(bmi-27) + 0.9*(nzdep-3), 14))
  dbp <- round(sbp*0.62 + rnorm(n, 0, 5))
  totchol <- round(rnorm(n, 5.2 + 0.006*(age-50), 0.9), 2)
  hdl     <- round(rnorm(n, 1.4 - 0.01*(bmi-27) + ifelse(sex=="Female",0.25,0), 0.28), 2)
  ldl     <- round(pmax(totchol - hdl - rnorm(n, 0.9, 0.2), 0.6), 2)
  glucose <- round(rnorm(n, 5.2 + 0.002*(age-50) + 0.012*(bmi-27), 0.55), 2)
  hba1c   <- round(rnorm(n, 5.6 + 0.008*(bmi-27) + 0.002*(age-40), 0.5), 1)
  trig    <- round(rgamma(n, 2.5, 0.55), 2)
  egfr    <- round(pmin(pmax(120 - 0.75*(age-30) - 6*(nzdep-3) + rnorm(n,0,8), 8), 130), 1)
  crp_mg_l<- round(pmax(0.1, rgamma(n, 2, 0.9) + 0.1*(bmi-27)), 2)
  
  diabetes <- as.integer(glucose >= 7.0 | hba1c >= 6.5)
  bp_med   <- as.integer(sbp >= 140 & runif(n) < 0.7)
  statin   <- as.integer(ldl >= 3.5 & runif(n) < 0.6)
  
  data.frame(
    nhi = sprintf("NZL%07d", sample(1e6, n)),
    age, sex, ethnicity, nzdep, region,
    height_cm, weight_kg, bmi, waist_cm, hip_cm,
    smoker, activity_min_wk, fruit_veg_servings, alcohol_units_wk, sleep_hours,
    sbp, dbp, totchol, hdl, ldl, trig, glucose, hba1c, egfr, crp_mg_l,
    diabetes, bp_med, statin,
    stringsAsFactors = FALSE
  )
}