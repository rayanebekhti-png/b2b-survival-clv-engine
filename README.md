# B2B Customer Survival & Lifetime Value (CLV) Decision Engine

R pipeline and Shiny app for customer retention and lifetime value in a non-contractual B2B wholesale setting (UCI Online Retail II, GBP).

## What it does
1. **Cleans** the transactions: removes the overlap between the two Excel sheets, cancellations, returns, guest checkouts and non-product codes (postage, fees, adjustments), then aggregates to customer-day level.
2. **Forecasts CLV** with BG/NBD (purchase rate and dropout) and Gamma-Gamma (spend per order) via CLVTools: expected orders, P(Alive) and expected spend over 26 weeks.
3. **Validates the CLV model on a holdout**: the model is fitted before the last 26 weeks and its predictions are compared with actual orders and spend.
4. **Models churn drivers** with Kaplan-Meier curves and a Cox model using a landmark design, so that covariates (order value and frequency in the first 90 days) cannot leak information from the follow-up period.
5. **Serves a dark-mode Shiny app**: filters by region, order frequency and churn risk, CSV export of the at-risk top-value customers, survival curves, hazard ratios and the validation tab.

## Run
```r
# Put online_retail_II.xlsx in data/ (or Sys.setenv(RETAIL_XLSX = "path/to/file.xlsx"))
source("run_all.R")    # installs packages, cleans, fits, validates, saves data/*.rds
shiny::runApp()
```

## Project structure
```
scripts/01_clean.R      cleaning, deduplication, shared parameters
scripts/02_clv.R        BG/NBD + Gamma-Gamma: holdout validation and production fit
scripts/03_survival.R   landmark Cox model and survival data
app.R             Shiny app (reads data/*.rds, no model fitting at startup)
run_all.R         full pipeline
```

## Results (fill in from the console output)
| Check | Value |
|---|---|
| Customers modeled | 5,852 (4,951 in the holdout validation) |
| Churn gap (90th percentile of inter-purchase time) | 148 days |
| Holdout (26 weeks): predicted vs actual orders | 7,606 vs 7,735 (-1.7%) |
| Holdout (26 weeks): predicted vs actual spend | £3.68M vs £4.52M (-18.6%) |
| Holdout: customer-level correlation, orders / spend | 0.85 / 0.82 |
| Top predicted decile: share of actual holdout spend | 61.3% |
| Cox (landmark design, stratified by order-frequency band): hazard ratio per log-unit of average order value | 0.79 (95% CI 0.75-0.83) |
| Cox: international vs UK | HR 1.07, p = 0.36 (no region effect) |
| Cox concordance, within frequency bands | 0.575 (SE 0.008); proportional-hazards test p = 0.60 |
### Validation: predicted vs actual (26-week holdout)
![BG/NBD tracking plot](outputs/tracking_plot.png)

### Decision engine
![Shiny app](outputs/app_screenshot.png)

## Method notes and limitations
- Churn is unobserved in non-contractual data. The gap rule (90th percentile of inter-purchase time) defines the survival event; BG/NBD P(Alive) provides the probabilistic view used for the risk tiers.
- Gamma-Gamma assumes spend per order is independent of frequency; the correlation is reported on the validation tab.
- Order counts are well calibrated on the holdout, but spend is under-predicted (-18.6%), mostly in the top deciles: Gamma-Gamma shrinks very large accounts towards the average, and the holdout window includes the Q4 peak season.
- P(Alive) ranks customers well (share buying in the holdout rises from 21% to 54% across P(Alive) bands) but is not a literal probability, and 87% of customers sit above 0.8. Risk tiers are therefore relative (lowest 20% = High, next 30% = Medium).
- Order frequency in the first 90 days is the strongest churn driver (concordance 0.70 when included as a covariate), but it violated the proportional-hazards assumption (p < 0.001). The final Cox model therefore stratifies by frequency band, which passes the test but lowers the concordance to 0.575 because frequency no longer contributes to the linear predictor.
- Spend is not margin: CLV here is expected revenue, not profit.
- A small number of very large accounts dominate total value, so the app reports the median and the top-10% share next to the mean.
