# NZ Health Forecast

Modular multi-domain health forecast in R/Quarto on simulated NZ data — not a medical device.

**Live report**: https://philipmwashe.github.io/nz-health-forecast/

## Not a medical device

Demonstration only. All data is synthetic. Not for clinical, diagnostic, or policy use.

## Reproduce

```r
renv::restore()
quarto::quarto_render("report")