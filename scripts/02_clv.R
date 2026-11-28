# 02_clv.R -------------------------------------------------------------------
# BG/NBD + Gamma-Gamma CLV.
#   A) Validation: fit on the first part, predict the last 26 weeks, compare to actuals.
#   B) Production: refit on all data and predict the next 26 weeks.
# Output: data/validation.rds, data/clv_predictions.rds
# -----------------------------------------------------------------------------
suppressPackageStartupMessages({
  library(CLVTools)
  library(dplyr)
  library(ggplot2)
})

daily_tx  <- readRDS("data/daily_tx.rds")
cust_meta <- readRDS("data/cust_meta.rds")
params    <- readRDS("data/params.rds")
horizon   <- params$holdout_weeks

make_clv <- function(tx, split = NULL) {
  args <- list(data.transactions = tx, date.format = "ymd", time.unit = "week",
               name.id = "CustomerID", name.date = "Date", name.price = "DailySpend")
  if (!is.null(split)) args$estimation.split <- split
  do.call(clvdata, args)
}

fit_bgnbd <- function(clv) {
  tryCatch(
    bgnbd(clv, start.params.model = c(r = 1, alpha = 3, a = 1, b = 3),
          optimx.args = list(method = "L-BFGS-B", control = list(maxit = 1000))),
    error = function(e) {
      message("L-BFGS-B failed (", e$message, "), retrying with default optimiser")
      bgnbd(clv)
    }
  )
}

# =============================================================================
# A) Holdout validation
# =============================================================================
split_date <- params$study_end - horizon * 7
cat("Estimation window ends:", format(split_date), "| holdout:", horizon, "weeks\n")

# CLVTools needs every customer to have their first purchase inside the estimation
# window. Customers acquired during the holdout are unknown to the model, so they
# are excluded from the validation only (they are kept in the production fit below).
val_ids <- cust_meta$CustomerID[cust_meta$FirstPurchase <= split_date]
tx_val  <- daily_tx %>% filter(CustomerID %in% val_ids)
cat(sprintf("Validation customers: %s (excluded %s acquired during the holdout)\n",
            format(length(val_ids), big.mark = ","),
            format(nrow(cust_meta) - length(val_ids), big.mark = ",")))

clv_val <- make_clv(tx_val, split = split_date)
bg_val  <- fit_bgnbd(clv_val)
gg_val  <- gg(clv_val)
cat("\n--- BG/NBD (estimation window) ---\n"); print(summary(bg_val))
cat("\n--- Gamma-Gamma (estimation window) ---\n"); print(summary(gg_val))

pv <- predict(bg_val, prediction.end = horizon, predict.spending = gg_val) %>%
  as.data.frame() %>%
  mutate(Id = as.character(Id))

# Actual behaviour in the holdout, computed directly from the transactions
# (more robust than relying on the column names returned by predict()).
actual_holdout <- daily_tx %>%
  filter(Date > split_date) %>%
  group_by(CustomerID) %>%
  summarise(actual.x = n(), actual.total.spending = sum(DailySpend), .groups = "drop")

pv <- pv %>%
  select(-any_of(c("actual.x", "actual.total.spending"))) %>%
  left_join(actual_holdout, by = c("Id" = "CustomerID")) %>%
  mutate(actual.x = coalesce(actual.x, 0L),
         actual.total.spending = coalesce(actual.total.spending, 0))

# Gamma-Gamma assumes spend per order is independent of order frequency
est_tx <- daily_tx %>%
  filter(Date <= split_date) %>%
  group_by(CustomerID) %>%
  summarise(n = n(), avg = mean(DailySpend), .groups = "drop") %>%
  filter(n >= 2)
gg_indep_cor <- cor(est_tx$n, est_tx$avg)

ok <- !is.na(pv$predicted.period.spending)
pred_spend   <- sum(pv$predicted.period.spending, na.rm = TRUE)
actual_spend <- sum(pv$actual.total.spending[ok], na.rm = TRUE)

decile_tbl <- pv %>%
  filter(!is.na(predicted.period.spending)) %>%
  mutate(Decile = ntile(-predicted.period.spending, 10)) %>%   # 1 = highest predicted value
  group_by(Decile) %>%
  summarise(Customers = n(),
            PredictedSpend = sum(predicted.period.spending),
            ActualSpend = sum(actual.total.spending),
            .groups = "drop")

calib_tbl <- pv %>%
  mutate(PAliveBand = cut(PAlive, c(0, .2, .4, .6, .8, 1), include.lowest = TRUE)) %>%
  group_by(PAliveBand) %>%
  summarise(Customers = n(),
            MeanPAlive = mean(PAlive),
            PredOrdersPerCust = mean(CET),
            ActualOrdersPerCust = mean(actual.x),
            ShareBoughtInHoldout = mean(actual.x > 0),
            .groups = "drop")

top_decile_capture <- decile_tbl$ActualSpend[decile_tbl$Decile == 1] / sum(decile_tbl$ActualSpend)

val_summary <- data.frame(
  Metric = c("Customers in validation", "Holdout window (weeks)",
             "Orders: predicted vs actual (total)",
             "Orders: correlation (customer level)",
             "Orders: mean absolute error per customer",
             "Spend: predicted vs actual (total)",
             "Spend: total error",
             "Spend: correlation (customer level)",
             "Top predicted decile: share of actual spend",
             "Mean P(Alive) at end of estimation window",
             "Gamma-Gamma check: cor(order count, avg order value)"),
  Value = c(
    format(nrow(pv), big.mark = ","),
    as.character(horizon),
    sprintf("%s vs %s", format(round(sum(pv$CET)), big.mark = ","), format(sum(pv$actual.x), big.mark = ",")),
    sprintf("%.3f", cor(pv$CET, pv$actual.x)),
    sprintf("%.3f", mean(abs(pv$CET - pv$actual.x))),
    sprintf("£%s vs £%s", format(round(pred_spend), big.mark = ","), format(round(actual_spend), big.mark = ",")),
    sprintf("%+.1f%%", 100 * (pred_spend - actual_spend) / actual_spend),
    sprintf("%.3f", cor(pv$predicted.period.spending[ok], pv$actual.total.spending[ok])),
    sprintf("%.1f%%", 100 * top_decile_capture),
    sprintf("%.1f%%", 100 * mean(pv$PAlive)),
    sprintf("%.3f (close to 0 = assumption holds)", gg_indep_cor)
  ),
  stringsAsFactors = FALSE
)

cat("\n=== VALIDATION SUMMARY ===\n"); print(val_summary, row.names = FALSE)
cat("\n=== SPEND BY PREDICTED DECILE ===\n"); print(as.data.frame(decile_tbl), row.names = FALSE)
cat("\n=== P(ALIVE) CALIBRATION ===\n"); print(as.data.frame(calib_tbl), row.names = FALSE)

tracking_plot <- tryCatch(plot(bg_val, prediction.end = horizon), error = function(e) NULL)
if (!is.null(tracking_plot)) {
  ggsave("outputs/tracking_plot.png", tracking_plot, width = 9, height = 5, dpi = 150)
}

saveRDS(list(summary = val_summary, deciles = as.data.frame(decile_tbl),
             calibration = as.data.frame(calib_tbl), tracking_plot = tracking_plot),
        "data/validation.rds")

# =============================================================================
# B) Production fit on all data, predict the next 26 weeks
# =============================================================================
clv_full <- make_clv(daily_tx)
bg_full  <- fit_bgnbd(clv_full)
gg_full  <- gg(clv_full)
cat("\n--- BG/NBD (full data) ---\n"); print(summary(bg_full))

pf <- predict(bg_full, prediction.end = horizon, predict.spending = gg_full) %>%
  as.data.frame() %>%
  mutate(Id = as.character(Id)) %>%
  left_join(cust_meta, by = c("Id" = "CustomerID")) %>%
  mutate(
    # Relative tiers: 87% of customers have P(Alive) > 0.8, so fixed cut-offs would put
    # almost everyone in "Low". P(Alive) ranks customers well, so rank them instead.
    Risk = case_when(percent_rank(PAlive) <= 0.20 ~ "High",
                     percent_rank(PAlive) <= 0.50 ~ "Medium",
                     TRUE ~ "Low"),
    ValueRank = 1 - percent_rank(predicted.period.spending),
    ValueTier = case_when(is.na(ValueRank) ~ NA_character_,
                          ValueRank <= 0.10 ~ "Top 10%",
                          ValueRank <= 0.30 ~ "Next 20%",
                          TRUE ~ "Other")
  ) %>%
  select(-ValueRank)

# Sanity check: P(Alive) must be low for customers who went silent for a long time
cat("\n=== P(ALIVE) vs INACTIVITY (should be clearly lower for silent customers) ===\n")
pf %>%
  group_by(Silent_longer_than_gap = DaysSinceLast > params$gap_days) %>%
  summarise(Customers = n(), MeanPAlive = round(mean(PAlive), 3), .groups = "drop") %>%
  as.data.frame() %>% print(row.names = FALSE)

saveRDS(pf, "data/clv_predictions.rds")
cat("\nSaved data/clv_predictions.rds and data/validation.rds\n")
