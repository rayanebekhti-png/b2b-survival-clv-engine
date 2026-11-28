# 03_survival.R --------------------------------------------------------------
# Survival analysis without leakage (landmark design):
#   - Covariates are measured ONLY in each customer's first `landmark_days` days.
#   - Follow-up starts at the landmark, so frequency/spend cannot "see" the future.
#   - Churn = silent for more than `gap_days`. Active customers are right-censored
#     at the study end (not at their last purchase).
# Output: data/surv_df.rds, data/cox_results.rds
# -----------------------------------------------------------------------------
suppressPackageStartupMessages({
  library(dplyr)
  library(survival)
})

daily_tx  <- readRDS("data/daily_tx.rds")
cust_meta <- readRDS("data/cust_meta.rds")
params    <- readRDS("data/params.rds")

study_end <- params$study_end
gap       <- params$gap_days
lm_days   <- params$landmark_days

# ---- Early behaviour: first `lm_days` days of each customer ----------------
early <- daily_tx %>%
  inner_join(cust_meta %>% select(CustomerID, FirstPurchase), by = "CustomerID") %>%
  filter(Date <= FirstPurchase + lm_days) %>%
  group_by(CustomerID) %>%
  summarise(Freq90 = n_distinct(Date),
            AOV90  = sum(DailySpend) / n_distinct(Date),
            .groups = "drop")

# ---- Survival data set ------------------------------------------------------
surv_df <- cust_meta %>%
  inner_join(early, by = "CustomerID") %>%
  mutate(
    Churned = as.integer(LastPurchase + gap < study_end),
    # churned: time at which the silence exceeded the gap; active: censored at study end
    TimeFromFirst = if_else(Churned == 1,
                            as.numeric(LastPurchase + gap - FirstPurchase),
                            as.numeric(study_end - FirstPurchase)),
    DurationDays = TimeFromFirst - lm_days,
    Region = factor(Region, levels = c("Domestic (UK)", "International"))
  ) %>%
  filter(DurationDays > 0) %>%     # only customers still under observation at the landmark
  mutate(
    LogAOV90  = log(AOV90),
    LogFreq90 = log(Freq90),
    FreqBand  = cut(Freq90, c(0, 1, 2, 4, Inf),
                    labels = c("1 order day", "2 order days", "3-4 order days", "5+ order days")),
    OrderTier = if_else(AOV90 >= median(AOV90), "High Order Value", "Standard Order Value")
  )

cat(sprintf("Survival cohort: %s customers, %s churned (%.1f%%), landmark = day %d, gap = %d days\n",
            format(nrow(surv_df), big.mark = ","),
            format(sum(surv_df$Churned), big.mark = ","),
            100 * mean(surv_df$Churned), lm_days, gap))

# ---- Cox model --------------------------------------------------------------
# Frequency violated the proportional-hazards assumption (cox.zph p < 0.001), so each
# frequency band gets its own baseline hazard (strata) instead of a single coefficient.
cox_model <- coxph(Surv(DurationDays, Churned) ~ LogAOV90 + Region + strata(FreqBand), data = surv_df)
s   <- summary(cox_model)
zph <- cox.zph(cox_model)
ci  <- exp(confint(cox_model))

cox_table <- data.frame(
  Term  = rownames(s$coefficients),
  HR    = unname(s$coefficients[, "exp(coef)"]),
  Lower = unname(ci[, 1]),
  Upper = unname(ci[, 2]),
  p     = unname(s$coefficients[, "Pr(>|z|)"]),
  stringsAsFactors = FALSE
)

cox_meta <- list(
  n           = s$n,
  events      = s$nevent,
  concordance = unname(s$concordance["C"]),
  concordance_se = unname(s$concordance["se(C)"]),
  ph_global_p = unname(zph$table["GLOBAL", "p"])
)

print(s)
cat("\nProportional-hazards test (p < 0.05 = assumption violated):\n"); print(zph)
cat(sprintf("\nConcordance: %.3f (SE %.3f) | events: %d\n",
            cox_meta$concordance, cox_meta$concordance_se, cox_meta$events))

saveRDS(surv_df, "data/surv_df.rds")
saveRDS(list(table = cox_table, meta = cox_meta), "data/cox_results.rds")
cat("Saved data/surv_df.rds and data/cox_results.rds\n")
