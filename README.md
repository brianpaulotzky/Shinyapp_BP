 https://paulotzkybrian.shinyapps.io/Shinyapp_BP/

Australian Wine Forecast Model Lab

## Setup

1. Download `AustralianWines.csv` from the course Canvas page and put it in `data/AustralianWines.csv`.
2. Open `app.R` in RStudio and install packages: `install.packages(c('shiny','fpp3','ggplot2','DT','tidyr','dplyr','readr','rsconnect'))`.
3. Run `shiny::runApp('.')` from this project folder.
4. Select at least two varietals, date range, validation months and horizon; click **Fit / update models**.
5. Deploy to shinyapps.io using RStudio Publish or `rsconnect::deployApp('.')` after configuring your account.
6. Publish code to a public GitHub repository.

## Modeling and evaluation

Monthly tsibble indexed by Month and keyed by Varietal; seasonal trend TSLM, auto ETS, auto ARIMA. Last N months held out for validation. In-sample and out-of-sample RMSE, MAE and MAPE are reported separately. Forecast intervals at 80% and 95%. Future forecasts are refitted on the complete selected range after validation.

## Dataset-specific verification (2026-11-22)
The included course CSV has 180 monthly records (Jan 1980–Dec 1994), six wine varieties, and two `*` cells in Rose. The app converts `*` to missing and linearly interpolates only those interior Rose gaps for modeling. This is disclosed in the About tab. The runtime environment does not contain R, so the Shiny app has not been executed here; test in RStudio before publishing. The PDF submission must include genuine screenshots and live links after deployment.
