library(here)
source(here::here("R", "simulate.R"))
source(here::here("R", "scores.R"))
source(here::here("R", "forecast.R"))

set.seed(2025)
cohort  <- compute_scores(simulate_nz_cohort(2000))
patient <- cohort[42, ]
fc      <- forecast_person(patient, n_mc = 500)

print(patient[, c("nhi","age","sex","ethnicity","nzdep","bmi","whtr","cvd_10yr","dm_risk_10yr")])
print(fc)