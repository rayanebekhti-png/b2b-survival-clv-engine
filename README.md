# B2B Customer Survival & Lifetime Value (CLV) Decision Engine

An interactive R Shiny web application and statistical modeling pipeline for customer retention, survival hazard analysis, and probabilistic Customer Lifetime Value (CLV) forecasting in non-contractual B2B wholesale markets.

## Overview
Using the UCI Online Retail II dataset (~1.07M rows across 2009-2011), this engine:
- Defines churn at the 90th percentile of Inter-Purchase Time (147 days).
- Fits Kaplan-Meier survival curves and a Cox Proportional Hazards model (n = 5,879, Concordance = 0.893).
- Forecasts 26-week expected spend, expected future transactions (CET), and active probability (PAlive) using BG/NBD and Gamma-Gamma models (CLVTools).
- Provides live filtering by Region and Minimum Order Frequency in a dark-mode Shiny interface.

## Run Locally
```r
install.packages(c("shiny", "bslib", "dplyr", "ggplot2", "DT", "survival", "survminer", "CLVTools"))
shiny::runApp("app.R")
```
